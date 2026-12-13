# Tests for R/prune_build_cache.R ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-prune_build_cache.R")'

prune_script <- normalizePath("../../R/prune_build_cache.R")

write_file <- function(path, text = "") {
  fs::dir_create(fs::path_dir(path))
  writeLines(text, path)
}

# Two posts. Post "a" shows map-1.svg; unnamed-chunk-2-1.svg was left behind
# when its chunk got a label. Post "b" links to one of a's old figures.
make_prune_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  writeLines("project: {}", "_quarto.yml")

  write_file("posts/cat/a/index.qmd")
  write_file("posts/cat/b/index.qmd")
  write_file(
    "_freeze/posts/cat/a/index/execute-results/html.json",
    '{"result": {"markdown": "![](index_files/figure-html/map-1.svg)"}}'
  )
  write_file(
    "_freeze/posts/cat/b/index/execute-results/html.json",
    '{"result": {"markdown": "![](/posts/cat/a/index_files/figure-html/linked-1.png)"}}'
  )
  figures <- "_freeze/posts/cat/a/index/figure-html"
  write_file(fs::path(figures, "map-1.svg"), "shown")
  write_file(fs::path(figures, "linked-1.png"), "linked from b")
  write_file(fs::path(figures, "unnamed-chunk-2-1.svg"), "left behind")
  write_file(fs::path(figures, "widgets/widget-1.html"), "widget")

  return(figures)
}

run_prune <- function(...) {
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(shQuote(prune_script), ...),
    stdout = TRUE,
    stderr = TRUE
  ))

  return(list(
    text = paste(out, collapse = "\n"),
    status = attr(out, "status") %||% 0L
  ))
}

test_that("orphaned figures move to the archive, grouped by post", {
  figures <- make_prune_fixture()

  run <- run_prune("--apply", "--archive-to", "refs")

  expect_equal(run$status, 0L)
  expect_equal(readLines("refs/a/unnamed-chunk-2-1.svg"), "left behind")
  expect_false(file.exists(fs::path(figures, "unnamed-chunk-2-1.svg")))
})

test_that("figures shown by their own post or linked from another stay", {
  figures <- make_prune_fixture()

  run_prune("--apply", "--archive-to", "refs")

  expect_true(file.exists(fs::path(figures, "map-1.svg")))
  expect_true(file.exists(fs::path(figures, "linked-1.png")))
  expect_true(file.exists(fs::path(figures, "widgets/widget-1.html")))
})

test_that("a dry run lists orphaned figures and moves nothing", {
  figures <- make_prune_fixture()

  run <- run_prune("--archive-to", "refs")

  expect_match(run$text, "unnamed-chunk-2-1.svg", fixed = TRUE)
  expect_true(file.exists(fs::path(figures, "unnamed-chunk-2-1.svg")))
  expect_false(dir.exists("refs"))
})

test_that("without an archive, orphaned figures are never deleted", {
  figures <- make_prune_fixture()

  run <- run_prune("--apply")

  expect_match(run$text, "--archive-to", fixed = TRUE)
  expect_true(file.exists(fs::path(figures, "unnamed-chunk-2-1.svg")))
})

test_that("an archived figure with the same name is not overwritten", {
  make_prune_fixture()
  write_file("refs/a/unnamed-chunk-2-1.svg", "older reference")

  run_prune("--apply", "--archive-to", "refs")

  archived <- vapply(fs::dir_ls("refs/a"), readLines, character(1))
  expect_setequal(archived, c("older reference", "left behind"))
})

test_that("figures of a renamed post are archived before its freeze goes", {
  make_prune_fixture()
  old <- "_freeze/posts/cat/old-name/index"
  write_file(fs::path(old, "execute-results/html.json"), "{}")
  write_file(fs::path(old, "figure-html/last-1.svg"), "only copy")

  run_prune("--apply", "--archive-to", "refs")

  expect_equal(readLines("refs/old-name/last-1.svg"), "only copy")
  expect_false(dir.exists(old))
})

test_that("without an archive, the freeze of a renamed post keeps its figures", {
  make_prune_fixture()
  figure <- "_freeze/posts/cat/old-name/index/figure-html/last-1.svg"
  write_file(figure, "only copy")

  run_prune("--apply")

  expect_true(file.exists(figure))
})

test_that("no archived figure is lost when the fallback name is also taken", {
  figures <- make_prune_fixture()
  hash <- tools::md5sum(fs::path(figures, "unnamed-chunk-2-1.svg"))
  fallback <- paste0("refs/a/unnamed-chunk-2-1-", substr(hash, 1, 8), ".svg")
  write_file("refs/a/unnamed-chunk-2-1.svg", "first reference")
  write_file(fallback, "second reference")

  run_prune("--apply", "--archive-to", "refs")

  kept <- c(
    vapply(fs::dir_ls("refs/a"), readLines, character(1)),
    if (file.exists(fs::path(figures, "unnamed-chunk-2-1.svg"))) "left behind"
  )
  expect_setequal(kept, c("first reference", "second reference", "left behind"))
})

test_that("a figure linked by a relative path from a sibling post stays", {
  figures <- make_prune_fixture()
  write_file(
    "posts/cat/b/index.qmd",
    "![](../a/index_files/figure-html/unnamed-chunk-2-1.svg)"
  )

  run_prune("--apply", "--archive-to", "refs")

  expect_true(file.exists(fs::path(figures, "unnamed-chunk-2-1.svg")))
})

test_that("a link with an encoded space keeps its figure", {
  figures <- make_prune_fixture()
  write_file(fs::path(figures, "plot 2.png"), "linked")
  write_file(
    "posts/cat/b/index.qmd",
    "![](../a/index_files/figure-html/plot%202.png)"
  )

  run_prune("--apply", "--archive-to", "refs")

  expect_true(file.exists(fs::path(figures, "plot 2.png")))
})

test_that("widgets and PDFs of a renamed post are archived with their folders", {
  make_prune_fixture()
  old <- "_freeze/posts/cat/old-name/index"
  write_file(fs::path(old, "figure-html/widgets/map.html"), "widget")
  write_file(fs::path(old, "figure-html/plot-1.pdf"), "pdf")

  run_prune("--apply")
  expect_true(file.exists(fs::path(old, "figure-html/widgets/map.html")))

  run_prune("--apply", "--archive-to", "refs")
  expect_equal(readLines("refs/old-name/widgets/map.html"), "widget")
  expect_equal(readLines("refs/old-name/plot-1.pdf"), "pdf")
  expect_false(dir.exists(old))
})

test_that("an archive inside the freeze is refused", {
  figures <- make_prune_fixture()

  run <- run_prune("--apply", "--archive-to", "_freeze/posts/refs")

  expect_gt(run$status, 0L)
  expect_true(file.exists(fs::path(figures, "unnamed-chunk-2-1.svg")))
})

test_that("links with lowercase percent escapes keep their figure", {
  figures <- make_prune_fixture()
  write_file(fs::path(figures, "preço-1.png"), "linked")
  write_file(
    "posts/cat/b/index.qmd",
    "![](../a/index_files/figure-html/pre%c3%a7o-1.png)"
  )

  run_prune("--apply", "--archive-to", "refs")

  expect_true(file.exists(fs::path(figures, "preço-1.png")))
})
