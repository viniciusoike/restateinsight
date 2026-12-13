# Tests for R/listing_thumbs.R ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-listing_thumbs.R")'

thumbs_script <- normalizePath("../../R/listing_thumbs.R")
thumb_file <- "static/images/listing/covers/a.png.webp"

# A rendered listing with one 1600 px cover, and a post page that shows the
# same image
make_listing_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  writeLines("project: {}", "_quarto.yml")
  fs::dir_create("_site/static/images/covers")
  magick::image_blank(1600, 900, "white") |>
    magick::image_noise("gaussian") |>
    magick::image_write("_site/static/images/covers/a.png")
  writeLines(
    c(
      "<p>Preço</p>",
      '<img loading="lazy" src="./static/images/covers/a.png" class="thumbnail-image card-img" style="height: 230px;">',
      '<img src="./static/images/covers/a.png" class="img-fluid">',
      '<img src="https://example.com/b.png" class="thumbnail-image">'
    ),
    "_site/blog.html"
  )
}

run_thumbs <- function(...) {
  return(suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(shQuote(thumbs_script), ...),
    stdout = TRUE,
    stderr = TRUE
  )))
}

test_that("--build writes an 800 px WebP for each local cover", {
  make_listing_fixture()

  run_thumbs("--build")

  info <- magick::image_info(magick::image_read(thumb_file))
  expect_identical(info$format, "WEBP")
  expect_equal(info$width, 800)
})

test_that("a render shows the thumbnail on the card and nowhere else", {
  make_listing_fixture()
  run_thumbs("--build")

  run_thumbs()

  html <- readLines("_site/blog.html", encoding = "UTF-8")
  expect_identical(html[[1]], "<p>Preço</p>")
  expect_match(html[[2]], paste0('src="./', thumb_file, '"'), fixed = TRUE)
  expect_match(html[[3]], 'src="./static/images/covers/a.png"', fixed = TRUE)
  expect_match(html[[4]], 'src="https://example.com/b.png"', fixed = TRUE)
  expect_true(file.exists(file.path("_site", thumb_file)))
})

test_that("a second render leaves the page as it is", {
  make_listing_fixture()
  run_thumbs("--build")
  run_thumbs()
  once <- readLines("_site/blog.html")

  run_thumbs()

  expect_identical(readLines("_site/blog.html"), once)
})

test_that("a cover without a thumbnail keeps its original image", {
  make_listing_fixture()
  before <- readLines("_site/blog.html")

  run_thumbs()

  expect_identical(readLines("_site/blog.html"), before)
})

test_that("--build refreshes the thumbnail of a cover that changed", {
  make_listing_fixture()
  run_thumbs("--build")
  old <- tools::md5sum(thumb_file)
  Sys.setFileTime(thumb_file, Sys.time() - 60)
  magick::image_blank(1600, 900, "black") |>
    magick::image_write("_site/static/images/covers/a.png")

  run_thumbs("--build")

  expect_false(identical(tools::md5sum(thumb_file), old))
  expect_identical(
    unname(tools::md5sum(file.path("_site", thumb_file))),
    unname(tools::md5sum(thumb_file))
  )
})
