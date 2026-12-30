# Tests for R/optimize_figures.R ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-optimize_figures.R")'

optimize_script <- normalizePath("../../R/optimize_figures.R")
fixture_json <- "_freeze/posts/cat/a/index/execute-results/html.json"
fixture_svg <- "_freeze/posts/cat/a/index/figure-html/map-1.svg"

# Ships with macOS; most frozen figures embed it
icc_profile <- "/System/Library/ColorSync/Profiles/Generic RGB Profile.icc"

write_file <- function(path, text = "") {
  fs::dir_create(fs::path_dir(path))
  writeLines(text, path)
}

# A cairo-style map: XML prolog, viewBox, six-decimal coordinates
make_svg <- function(n = 8000) {
  x <- sprintf("%.6f", 200 + 150 * cos(seq_len(n)) + 1 / 3)
  y <- sprintf("%.6f", 200 + 150 * sin(seq_len(n)) + 1 / 7)

  return(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<svg xmlns="http://www.w3.org/2000/svg" width="400" height="400" viewBox="0 0 400 400">',
    paste0(
      '<path fill="#06436e" d="M ',
      paste(x, y, collapse = " L "),
      ' Z"/>'
    ),
    "</svg>"
  ))
}

make_figure_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  writeLines("project: {}", "_quarto.yml")
  write_file("posts/cat/a/index.qmd", "![](/static/images/maps/used.svg)")
  write_file("static/images/maps/used.svg", make_svg())
  write_file("static/images/maps/unused.svg", make_svg())
  write_file(fixture_svg, make_svg())
  write_file(
    fixture_json,
    paste0(
      '{"hash": "abc", "result": {"markdown": "![](index_files/figure-html/map-1.svg){width=100%}\\n',
      '{\\"lng\\":[-46.55406831565654,-46.5],\\"lat\\":[-23.123456789],\\"value\\":0.123456789}"}}'
    )
  )
  make_png("static/images/posts/a/committed.png")
  git("init", "--quiet")
  git("add", ".")
  git("commit", "--quiet", "--no-verify", "-m", "fixture")
}

git <- function(...) {
  identity <- c("-c", "user.name=test", "-c", "user.email=test@example.com")
  status <- system2("git", c(identity, ...), stdout = FALSE, stderr = FALSE)
  stopifnot(status == 0)
}

# A PNG with a colour profile, stored without compression
make_png <- function(path, color = "steelblue") {
  fs::dir_create(fs::path_dir(path))
  status <- system2(
    "magick",
    c(
      "-size 400x300",
      paste0("xc:", color),
      "-fill white -draw 'rectangle 50,50 200,200'",
      "-profile",
      shQuote(icc_profile),
      "-define png:compression-level=0",
      # Without timestamps, equal arguments give equal files
      "-define png:exclude-chunks=date,time",
      shQuote(path)
    )
  )
  stopifnot(status == 0)
}

png_chunks <- function(path) {
  content <- readBin(path, "raw", fs::file_size(path))
  position <- 9
  chunks <- character(0)
  while (position < length(content)) {
    size <- readBin(content[position + 0:3], "integer", endian = "big")
    chunks <- c(chunks, rawToChar(content[position + 4:7]))
    position <- position + 12 + size
  }

  return(chunks)
}

pixels <- function(path) {
  return(magick::image_data(magick::image_read(path), "rgba"))
}

run_optimize <- function(...) {
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(shQuote(optimize_script), ...),
    stdout = TRUE,
    stderr = TRUE
  ))

  return(list(
    text = paste(out, collapse = "\n"),
    status = attr(out, "status") %||% 0L
  ))
}

skip_without_tools <- function() {
  skip_if(Sys.which("svgo") == "", "svgo is not installed")
  skip_if(Sys.which("rsvg-convert") == "", "rsvg-convert is not installed")
  skip_if(Sys.which("cwebp") == "", "cwebp is not installed")
  skip_if(Sys.which("oxipng") == "", "oxipng is not installed")
  skip_if(Sys.which("magick") == "", "ImageMagick is not installed")
  skip_if(!file.exists(icc_profile), "no colour profile to embed")
}

test_that("published SVGs shrink and keep their viewBox", {
  skip_without_tools()
  make_figure_fixture()
  before <- fs::file_size(c(fixture_svg, "static/images/maps/used.svg"))

  run <- run_optimize("--apply")

  after <- fs::file_size(c(fixture_svg, "static/images/maps/used.svg"))
  expect_equal(run$status, 0L)
  expect_true(all(after < 0.7 * before))
  expect_match(
    paste(readLines(fixture_svg, warn = FALSE), collapse = ""),
    'viewBox="0 0 400 400"',
    fixed = TRUE
  )
})

test_that("SVGs that no post shows are left alone", {
  skip_without_tools()
  make_figure_fixture()
  before <- readLines("static/images/maps/unused.svg")

  run_optimize("--apply")

  expect_identical(readLines("static/images/maps/unused.svg"), before)
})

test_that("only map coordinates lose decimals", {
  skip_without_tools()
  make_figure_fixture()

  run_optimize("--apply")

  frozen <- jsonlite::read_json(fixture_json)
  expect_match(
    frozen$result$markdown,
    '{"lng":[-46.55406,-46.5],"lat":[-23.12345],"value":0.123456789}',
    fixed = TRUE
  )
  expect_identical(frozen$hash, "abc")
})

test_that("a frozen SVG above the limit becomes a WebP that the page shows", {
  skip_without_tools()
  make_figure_fixture()

  run_optimize("--apply", "--webp-above", "0.001")

  webp <- fs::path_ext_set(fixture_svg, "webp")
  expect_identical(rawToChar(readBin(webp, "raw", 12)[9:12]), "WEBP")
  expect_false(file.exists(fixture_svg))
  expect_match(
    jsonlite::read_json(fixture_json)$result$markdown,
    "![](index_files/figure-html/map-1.webp){width=100%}",
    fixed = TRUE
  )
})

test_that("a dry run changes nothing", {
  skip_without_tools()
  make_figure_fixture()
  files <- fs::dir_ls(recurse = TRUE, type = "file")
  before <- tools::md5sum(files)

  run <- run_optimize()

  expect_match(run$text, "map-1.svg", fixed = TRUE)
  expect_identical(tools::md5sum(files), before)
})

test_that("a leftover SVG that the page does not show is skipped", {
  skip_without_tools()
  make_figure_fixture()
  stale <- "_freeze/posts/cat/a/index/figure-html/a-stale-1.svg"
  write_file(stale, make_svg())

  run <- run_optimize("--apply", "--webp-above", "0.001")

  expect_equal(run$status, 0L)
  expect_true(file.exists(stale))
  expect_true(file.exists(fs::path_ext_set(fixture_svg, "webp")))
})

test_that("uncommitted PNGs shrink without a visible change", {
  skip_without_tools()
  make_figure_fixture()
  new <- "_freeze/posts/cat/a/index/figure-html/preço 1.png"
  staged <- "static/images/posts/a/staged.png"
  edited <- "static/images/posts/a/committed.png"
  make_png(new, "orchid")
  make_png(staged, "tomato")
  git("add", staged)
  make_png(edited, "gold")
  figures <- c(new, staged, edited)
  before <- fs::file_size(figures)
  pixels_before <- lapply(figures, pixels)

  run <- run_optimize("--apply")

  expect_equal(run$status, 0L)
  expect_true(all(fs::file_size(figures) < 0.7 * before))
  expect_identical(lapply(figures, pixels), pixels_before)
  for (figure in figures) {
    expect_true("iCCP" %in% png_chunks(figure))
  }
})

test_that("committed PNGs are left alone", {
  skip_without_tools()
  make_figure_fixture()
  committed <- "static/images/posts/a/committed.png"
  before <- tools::md5sum(committed)

  run <- run_optimize("--apply")

  expect_equal(run$status, 0L)
  expect_identical(tools::md5sum(committed), before)
})

test_that("a dry run lists uncommitted PNGs and changes nothing", {
  skip_without_tools()
  make_figure_fixture()
  new <- "static/images/posts/a/new.png"
  make_png(new, "tomato")
  before <- tools::md5sum(new)

  run <- run_optimize()

  expect_match(run$text, "new.png", fixed = TRUE)
  expect_no_match(run$text, "committed.png", fixed = TRUE)
  expect_identical(tools::md5sum(new), before)
})

test_that("moved PNGs are left alone", {
  skip_without_tools()
  make_figure_fixture()
  folder <- "static/images/posts/a"
  make_png(fs::path(folder, "second.png"), "tomato")
  git("add", ".")
  git("commit", "--quiet", "--no-verify", "-m", "second")
  before <- unname(tools::md5sum(fs::path(
    folder,
    c("committed.png", "second.png")
  )))
  moved <- fs::path(folder, c("moved.png", "moved-with-git.png"))
  fs::file_move(fs::path(folder, "committed.png"), moved[[1]])
  git("mv", fs::path(folder, "second.png"), moved[[2]])

  run <- run_optimize("--apply")

  expect_equal(run$status, 0L)
  expect_identical(unname(tools::md5sum(moved)), before)
})

test_that("staged PNGs must be staged again after compression", {
  skip_without_tools()
  make_figure_fixture()
  make_png("static/images/posts/a/staged.png", "tomato")
  git("add", "static/images/posts/a/staged.png")
  make_png("static/images/posts/a/unstaged.png", "gold")

  run <- run_optimize("--apply")

  warning <- sub(".*git add", "", run$text)
  expect_match(warning, "/staged.png", fixed = TRUE)
  expect_no_match(warning, "/unstaged.png", fixed = TRUE)
})

test_that("deleted and ignored PNGs are skipped", {
  skip_without_tools()
  make_figure_fixture()
  ignored <- "static/images/ignored/a.png"
  make_png(ignored, "tomato")
  writeLines("static/images/ignored/", ".gitignore")
  before <- tools::md5sum(ignored)
  fs::file_delete("static/images/posts/a/committed.png")

  run <- run_optimize("--apply")

  expect_equal(run$status, 0L)
  expect_match(run$text, "0 files, 0.\n", fixed = TRUE)
  expect_identical(tools::md5sum(ignored), before)
})
