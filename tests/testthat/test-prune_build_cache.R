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
