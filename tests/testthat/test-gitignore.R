# Tests for .gitignore ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-gitignore.R")'

is_ignored <- function(path) {
  status <- system2(
    "git",
    c("-C", shQuote(here::here()), "check-ignore", "-q", "--no-index", path)
  )
  # 0 = ignored, 1 = not ignored, anything else is a git error
  stopifnot(status %in% c(0L, 1L))
  status == 0L
}

test_that("git sees the frozen output of a new post", {
  new_post <- "_freeze/posts/general-posts/new-post/index"

  expect_false(is_ignored(paste0(new_post, "/execute-results/html.json")))
  expect_false(is_ignored(paste0(new_post, "/figure-html/map-1.webp")))
})

test_that("git ignores figures left next to a post, but not their thumbnails", {
  figure <- "posts/general-posts/new-post/index_files/figure-html/map-1.png"

  expect_true(is_ignored(figure))
  expect_false(is_ignored(paste0("static/images/listing/", figure, ".webp")))
})
