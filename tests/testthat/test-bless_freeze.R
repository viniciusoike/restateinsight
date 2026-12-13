# Tests for R/bless_freeze.R ----

bless_script <- normalizePath("../../R/bless_freeze.R")
fixture_source <- "posts/example/index.qmd"
fixture_freeze <- "_freeze/posts/example/index/execute-results/html.json"
fixture_yaml <- c("---", "title: Example", "---")
fixture_body <- c(
  "",
  "[Guide](/old/guide.html) and ![Cover](/old/cover.png)",
  "",
  "```{r}",
  "#| eval: false",
  'data <- read.csv("/old/data.csv")',
  "```"
)

make_freeze_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  dir.create(dirname(fixture_source), recursive = TRUE)
  dir.create(dirname(fixture_freeze), recursive = TRUE)
  writeLines("project: {}", "_quarto.yml")
  writeLines(c(fixture_yaml, fixture_body), fixture_source)
  frozen_body <- c(
    fixture_body[1:3],
    "``` r",
    fixture_body[6:7],
    "",
    "Generated <b>text</b>."
  )
  jsonlite::write_json(
    list(
      hash = unname(tools::md5sum(fixture_source)),
      result = list(
        engine = "knitr",
        markdown = paste0(
          paste(c(fixture_yaml, frozen_body), collapse = "\n"),
          "\n"
        ),
        supporting = list("index_files"),
        includes = list()
      )
    ),
    fixture_freeze,
    auto_unbox = TRUE,
    pretty = TRUE
  )
  freeze <- readLines(fixture_freeze)
  writeLines(gsub("<\\/", "</", freeze, fixed = TRUE), fixture_freeze)
  system2("git", c("init", "--quiet"))
  system2("git", c("add", fixture_source))
  system2(
    "git",
    c(
      "-c",
      "user.name=Fixture",
      "-c",
      "user.email=fixture@example.org",
      "commit",
      "--quiet",
      "-m",
      "Fixture"
    )
  )
  return(invisible())
}

bless_fixture <- function(...) {
  return(system2(
    file.path(R.home("bin"), "Rscript"),
    c(shQuote(bless_script), fixture_source, ...),
    stdout = TRUE,
    stderr = TRUE
  ))
}

test_that("a dry run preserves the freeze and apply splices paths and hash", {
  make_freeze_fixture()
  before <- jsonlite::read_json(fixture_freeze)
  writeLines(
    c(fixture_yaml, gsub("/old/", "/new/", fixture_body, fixed = TRUE)),
    fixture_source
  )

  expect_match(paste(bless_fixture(), collapse = " "), "Dry run.*bless 1 post")
  expect_identical(jsonlite::read_json(fixture_freeze), before)
  expect_match(
    paste(bless_fixture("--apply"), collapse = " "),
    "Blessed 1 post"
  )

  expected <- before
  expected$hash <- unname(tools::md5sum(fixture_source))
  expected$result$markdown <- gsub(
    "/old/",
    "/new/",
    before$result$markdown,
    fixed = TRUE
  )
  expect_identical(jsonlite::read_json(fixture_freeze), expected)
})

test_that("prose changes and code logic changes are refused", {
  make_freeze_fixture()
  before <- readLines(fixture_freeze)
  for (edit in c("Guide", "read.csv")) {
    body <- sub(edit, "changed", fixture_body, fixed = TRUE)
    body <- gsub("/old/", "/new/", body, fixed = TRUE)
    writeLines(c(fixture_yaml, body), fixture_source)
    expect_match(
      paste(bless_fixture("--apply"), collapse = " "),
      "body-changed"
    )
    expect_identical(readLines(fixture_freeze), before)
  }
})

test_that("a freeze stale before the path edit is refused", {
  make_freeze_fixture()
  before <- readLines(fixture_freeze)
  writeLines(
    c(fixture_yaml, sub("/old/", "/interim/", fixture_body)),
    fixture_source
  )
  system2("git", c("add", fixture_source))
  system2(
    "git",
    c(
      "-c",
      "user.name=Fixture",
      "-c",
      "user.email=fixture@example.org",
      "commit",
      "--quiet",
      "-m",
      "Interim"
    )
  )
  writeLines(
    c(fixture_yaml, gsub("/old/", "/new/", fixture_body, fixed = TRUE)),
    fixture_source
  )

  expect_match(paste(bless_fixture("--apply"), collapse = " "), "mismatch")
  expect_identical(readLines(fixture_freeze), before)
})

test_that("a missing or ambiguous frozen source line is refused", {
  make_freeze_fixture()
  frozen <- jsonlite::read_json(fixture_freeze)
  frozen$result$markdown <- sub(
    "/old/cover.png",
    "/different/cover.png",
    frozen$result$markdown,
    fixed = TRUE
  )
  jsonlite::write_json(frozen, fixture_freeze, auto_unbox = TRUE, pretty = TRUE)
  before <- readLines(fixture_freeze)
  writeLines(
    c(fixture_yaml, gsub("/old/", "/new/", fixture_body, fixed = TRUE)),
    fixture_source
  )

  expect_match(paste(bless_fixture("--apply"), collapse = " "), "mismatch")
  expect_identical(readLines(fixture_freeze), before)
})

test_that("a presentation-only front matter edit preserves the frozen body", {
  make_freeze_fixture()
  expected <- jsonlite::read_json(fixture_freeze)
  writeLines(c("---", "title: Revised", "---", fixture_body), fixture_source)
  expect_match(
    paste(bless_fixture("--apply"), collapse = " "),
    "Blessed 1 post"
  )
  expected$hash <- unname(tools::md5sum(fixture_source))
  expected$result$markdown <- sub(
    "title: Example",
    "title: Revised",
    expected$result$markdown
  )
  expect_identical(jsonlite::read_json(fixture_freeze), expected)
})

test_that("a language override reaches the freeze without changing its body", {
  make_freeze_fixture()
  expected <- jsonlite::read_json(fixture_freeze)
  writeLines(
    c("---", "title: Example", "lang: en", "---", fixture_body),
    fixture_source
  )

  expect_match(
    paste(bless_fixture("--apply"), collapse = " "),
    "Blessed 1 post"
  )
  expected$hash <- unname(tools::md5sum(fixture_source))
  expected$result$markdown <- sub(
    "title: Example",
    "title: Example\nlang: en",
    expected$result$markdown,
    fixed = TRUE
  )
  expect_identical(jsonlite::read_json(fixture_freeze), expected)
})

test_that("path edits inside executed chunks are refused", {
  make_freeze_fixture()
  # Re-create the fixture with an executed chunk, then edit its path
  executed <- sub("#| eval: false", "#| echo: true", fixture_body, fixed = TRUE)
  writeLines(c(fixture_yaml, executed), fixture_source)
  freeze <- jsonlite::read_json(fixture_freeze)
  freeze$hash <- unname(tools::md5sum(fixture_source))
  jsonlite::write_json(freeze, fixture_freeze, auto_unbox = TRUE, pretty = TRUE)
  system2("git", c("add", fixture_source))
  system2(
    "git",
    c(
      "-c",
      "user.name=Fixture",
      "-c",
      "user.email=fixture@example.org",
      "commit",
      "--quiet",
      "-m",
      "Executed chunk"
    )
  )
  before <- readLines(fixture_freeze)

  writeLines(
    c(
      fixture_yaml,
      sub("/old/data.csv", "/new/data.csv", executed, fixed = TRUE)
    ),
    fixture_source
  )
  expect_match(paste(bless_fixture("--apply"), collapse = " "), "body-changed")
  expect_identical(readLines(fixture_freeze), before)
})

test_that("dotted identifiers in code are not treated as paths", {
  make_freeze_fixture()
  before <- readLines(fixture_freeze)
  body <- sub(
    'read.csv("/old/data.csv")',
    'read.csv("/old/data.csv")[["Sepal.Width"]]',
    fixture_body,
    fixed = TRUE
  )
  writeLines(c(fixture_yaml, body), fixture_source)
  system2("git", c("add", fixture_source))
  system2(
    "git",
    c(
      "-c",
      "user.name=Fixture",
      "-c",
      "user.email=fixture@example.org",
      "commit",
      "--quiet",
      "-m",
      "Dotted"
    )
  )
  # The freeze no longer matches HEAD, so rebuild it from the new body
  freeze <- jsonlite::read_json(fixture_freeze)
  freeze$hash <- unname(tools::md5sum(fixture_source))
  freeze$result$markdown <- sub(
    'read.csv("/old/data.csv")',
    'read.csv("/old/data.csv")[["Sepal.Width"]]',
    freeze$result$markdown,
    fixed = TRUE
  )
  jsonlite::write_json(freeze, fixture_freeze, auto_unbox = TRUE, pretty = TRUE)
  before <- readLines(fixture_freeze)

  writeLines(
    c(fixture_yaml, sub("Sepal.Width", "Petal.Width", body, fixed = TRUE)),
    fixture_source
  )
  expect_match(paste(bless_fixture("--apply"), collapse = " "), "body-changed")
  expect_identical(readLines(fixture_freeze), before)
})

test_that("eval = FALSE inside a quoted chunk label does not disable execution", {
  make_freeze_fixture()
  executed <- sub(
    "```{r}",
    '```{r, "eval = FALSE"}',
    fixture_body,
    fixed = TRUE
  )
  executed <- sub("#| eval: false", "#| echo: true", executed, fixed = TRUE)
  writeLines(c(fixture_yaml, executed), fixture_source)
  freeze <- jsonlite::read_json(fixture_freeze)
  freeze$hash <- unname(tools::md5sum(fixture_source))
  jsonlite::write_json(freeze, fixture_freeze, auto_unbox = TRUE, pretty = TRUE)
  system2("git", c("add", fixture_source))
  system2(
    "git",
    c(
      "-c",
      "user.name=Fixture",
      "-c",
      "user.email=fixture@example.org",
      "commit",
      "--quiet",
      "-m",
      "Quoted label"
    )
  )
  before <- readLines(fixture_freeze)

  writeLines(
    c(
      fixture_yaml,
      sub("/old/data.csv", "/new/data.csv", executed, fixed = TRUE)
    ),
    fixture_source
  )
  expect_match(paste(bless_fixture("--apply"), collapse = " "), "body-changed")
  expect_identical(readLines(fixture_freeze), before)
})
