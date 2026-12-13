# Tests for R/lazy-images.lua ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-lazy_images.R")'

lazy_filter <- normalizePath("../../R/lazy-images.lua")

# Converts markdown to HTML with the filter and returns the <img> nodes. The
# folder holds wide.png (600 x 300).
render_images <- function(...) {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  grDevices::png("wide.png", width = 600, height = 300)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  writeLines(c("![](wide.png)", "", ...), "page.md")
  html <- system2(
    "quarto",
    c("pandoc", "page.md", "-t", "html", "-L", shQuote(lazy_filter)),
    stdout = TRUE
  )

  return(xml2::xml_find_all(
    xml2::read_html(paste(html, collapse = "\n")),
    "//img"
  ))
}

test_that("the first image loads at once and later ones wait", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png)")

  expect_identical(xml2::xml_attr(images, "loading"), c(NA, "lazy"))
})

test_that("a percentage width survives and the height is reserved", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png){width=90%}")

  style <- xml2::xml_attr(images[[2]], "style")
  expect_match(style, "width: 90%", fixed = TRUE)
  expect_match(style, "aspect-ratio: auto 600 / 300", fixed = TRUE)
})

test_that("a pixel width survives and the height is reserved", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png){width=300}")

  expect_match(
    xml2::xml_attr(images[[2]], "style"),
    "width: 300px",
    fixed = TRUE
  )
  expect_match(
    xml2::xml_attr(images[[2]], "style"),
    "aspect-ratio: auto 600 / 300",
    fixed = TRUE
  )
})

test_that("an image without a width keeps its natural size", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png)")

  expect_match(
    xml2::xml_attr(images[[2]], "style"),
    "width: 600px",
    fixed = TRUE
  )
})

test_that("a fixed height is already reserved, so sizes stay as written", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png){width=100% height=900px}")

  expect_identical(xml2::xml_attr(images[[2]], "loading"), "lazy")
  expect_identical(xml2::xml_attr(images[[2]], "height"), "900")
  expect_match(xml2::xml_attr(images[[2]], "style"), "width:100", fixed = TRUE)
})

test_that("images whose size is unknown are left alone", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images(
    "![](https://example.com/x.png){width=50%}",
    "",
    "![](missing.png)"
  )

  expect_identical(xml2::xml_attr(images, "loading"), rep(NA_character_, 3))
})

test_that("a percentage height reserves no space, so the image is not lazy", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  images <- render_images("![](wide.png){width=100% height=100%}")

  expect_identical(xml2::xml_attr(images, "loading"), c(NA_character_, NA))
})

# Renders a post in a project that declares the filter as posts/_metadata.yml
# does
test_that("images in a layout panel fill their column", {
  skip_if(Sys.which("quarto") == "", "quarto is not installed")
  metadata <- normalizePath("../../posts/_metadata.yml")
  filters <- yaml::read_yaml(metadata)["filters"]
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("R")
  dir.create("posts")
  file.copy(lazy_filter, "R")
  writeLines("project: {type: website}", "_quarto.yml")
  yaml::write_yaml(
    filters,
    "posts/_metadata.yml",
    indent.mapping.sequence = TRUE
  )
  grDevices::png("posts/wide.png", width = 600, height = 300)
  graphics::plot.new()
  grDevices::dev.off()
  writeLines(
    c(
      "![](wide.png)",
      "",
      "::: {layout-ncol=2}",
      "![](wide.png){width=25%}",
      "",
      "![](wide.png){width=25%}",
      ":::"
    ),
    "posts/page.qmd"
  )
  system2(
    "quarto",
    c("render", "posts/page.qmd"),
    stdout = FALSE,
    stderr = FALSE
  )

  page <- xml2::read_html("_site/posts/page.html")
  in_panel <- xml2::xml_find_all(
    page,
    "//div[contains(@class, 'quarto-layout-panel')]//img"
  )
  expect_length(in_panel, 2)
  expect_identical(xml2::xml_attr(in_panel, "loading"), c("lazy", "lazy"))
  expect_no_match(xml2::xml_attr(in_panel, "style"), "25%", fixed = TRUE)
})
