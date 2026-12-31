# Tests for R/check_site.R ----
# Run: Rscript -e 'testthat::test_file("tests/testthat/test-check_site.R")'

source(here::here("R/check_site.R"))

write_file <- function(root, rel, text = "") {
  f <- fs::path(root, rel)
  fs::dir_create(fs::path_dir(f))
  writeLines(text, f)
  f
}

make_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  site <- fs::path(root, "_site")
  write_file(
    site,
    "index.html",
    c(
      "<html><head>",
      "<meta property='og:image' content='https://www.restateinsight.com/static/cover.png'>",
      "</head><body>",
      "<a href='posts/ok/'>ok</a>",
      "<a href='/posts/missing/'>missing</a>",
      "<a href='https://example.com/x'>external</a>",
      "<a href='#top'>anchor</a>",
      "<img src='/_site/posts/ok/fig.png'>",
      "<img srcset='static/cover.png 1x, static/gone.png 2x'>",
      "</body></html>"
    )
  )
  write_file(
    site,
    "posts/ok/index.html",
    "<html><body><a href='../../index.html'>home</a></body></html>"
  )
  write_file(site, "static/cover.png", "png")
  write_file(site, "_site/posts/ok/fig.png", "png")
  write_file(
    site,
    "sitemap.xml",
    "<loc>https://www.restateinsight.com/posts/draft/index.html</loc>"
  )
  write_file(site, "posts/draft/index.html", "")
  write_file(site, "posts/draft/slides.pdf", "pdf")

  write_file(root, "posts/ok/index.qmd", c("---", "title: ok", "---"))
  write_file(
    root,
    "posts/draft/index.qmd",
    c("---", "title: d", "draft: true", "---")
  )
  write_file(
    root,
    "posts/draft/slides.qmd",
    c("---", "title: s", "draft: true", "---")
  )
  list(root = root, site = site)
}

test_that("missing internal references are reported, resolvable ones are not", {
  fx <- make_fixture()
  broken <- check_broken_refs(collect_refs(fx$site))
  expect_setequal(broken$url, c("/posts/missing/", "static/gone.png"))
})

test_that("external links, anchors and site-host URLs are handled", {
  fx <- make_fixture()
  refs <- collect_refs(fx$site)
  expect_false("https://example.com/x" %in% refs$url)
  expect_false("#top" %in% refs$url)
  expect_true("https://www.restateinsight.com/static/cover.png" %in% refs$url)
})

test_that("references into build-output folders fail even when the file exists", {
  fx <- make_fixture()
  bad <- check_build_paths(collect_refs(fx$site))
  expect_equal(bad$url, "/_site/posts/ok/fig.png")
})

test_that("nested build folders are reported and their pages are not scanned", {
  fx <- make_fixture()
  write_file(fx$site, "_site/stale.html", "<a href='/nowhere'>x</a>")
  expect_equal(check_nested_build_dirs(fx$site), "_site")
  expect_false(any(grepl("stale", collect_refs(fx$site)$origin)))
})

test_that("drafts listed in indexes and draft artifacts are reported", {
  fx <- make_fixture()
  leaks <- check_draft_leaks(fx$site, fx$root)
  expect_true(any(
    leaks$draft == "posts/draft/index.qmd" & leaks$where == "sitemap.xml"
  ))
  expect_true(any(
    leaks$draft == "posts/draft/slides.qmd" &
      leaks$where == "posts/draft/slides.pdf"
  ))
  expect_false(any(grepl("posts/ok", leaks$draft)))
})

test_that("RSS item bodies are scanned", {
  fx <- make_fixture()
  write_file(
    fx$site,
    "blog.xml",
    c(
      "<rss><channel><item>",
      "<link>https://www.restateinsight.com/posts/ok/</link>",
      "<description>&lt;img src='/static/feed-missing.png'&gt;</description>",
      "</item></channel></rss>"
    )
  )
  broken <- check_broken_refs(collect_refs(fx$site))
  expect_true(any(
    broken$url == "/static/feed-missing.png" & grepl("^blog.xml", broken$origin)
  ))
})

test_that("large referenced assets are flagged", {
  fx <- make_fixture()
  large <- check_large_assets(collect_refs(fx$site), limit = 1)
  expect_true(any(grepl("cover.png$", large$file)))
})

test_that("drafts under _-prefixed source folders are ignored", {
  fx <- make_fixture()
  write_file(fx$root, "_drafts/old/deck.qmd", c("---", "draft: true", "---"))
  expect_false("_drafts/old/deck.qmd" %in% find_drafts(fx$root))
})

test_that("references whose case differs from the file name are broken", {
  fx <- make_fixture()
  write_file(
    fx$site,
    "posts/ok/case.html",
    "<img src='../../static/Cover.PNG'>"
  )
  broken <- check_broken_refs(collect_refs(fx$site))
  expect_true("../../static/Cover.PNG" %in% broken$url)
})

test_that("nested build folders deeper in the tree are reported and skipped", {
  fx <- make_fixture()
  write_file(fx$site, "posts/ok/_site/stale.html", "<a href='/nowhere'>x</a>")
  expect_true("posts/ok/_site" %in% check_nested_build_dirs(fx$site))
  expect_false(any(grepl("stale", collect_refs(fx$site)$origin)))
})

test_that("figure folders published for a draft are reported", {
  fx <- make_fixture()
  write_file(fx$site, "posts/draft/index_files/figure-html/fig-1.png", "png")
  leaks <- check_draft_leaks(fx$site, fx$root)
  expect_true(any(
    leaks$draft == "posts/draft/index.qmd" &
      leaks$where == "posts/draft/index_files"
  ))
  expect_equal(
    draft_output_dirs(fx$site, fx$root),
    "posts/draft/index_files"
  )
})

test_that("CARTO tile layers without a key are reported", {
  fx <- make_fixture()
  write_file(
    fx$site,
    "posts/ok/map.html",
    c(
      "<script type='application/json'>",
      '{"x":{"calls":[{"method":"addProviderTiles","args":["CartoDB.Positron",null,null,{}]}]}}',
      "</script>"
    )
  )
  write_file(
    fx$site,
    "posts/ok/keyed.html",
    c(
      "<script type='application/json'>",
      '{"x":{"calls":[{"method":"addTiles","args":["https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png?key=k",null,null,{}]}]}}',
      "</script>"
    )
  )
  expect_equal(check_unkeyed_carto(fx$site), "posts/ok/map.html")
})

test_that("CARTO keys are read from anywhere in the query string", {
  fx <- make_fixture()
  tile_page <- function(rel, query) {
    write_file(
      fx$site,
      rel,
      c(
        "<script type='application/json'>",
        paste0(
          '{"x":{"calls":[{"method":"addTiles","args":["https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png',
          query,
          '",null,null,{}]}]}}'
        ),
        "</script>"
      )
    )
  }
  tile_page("posts/ok/empty-key.html", "?key=")
  tile_page("posts/ok/later-key.html", "?lang=pt&key=k")
  expect_equal(check_unkeyed_carto(fx$site), "posts/ok/empty-key.html")
})

meta_page <- function(
  description = "Text",
  image = "/static/cover.png",
  twitter = image
) {
  c(
    "<html><head>",
    if (!is.null(description)) {
      paste0("<meta name='description' content='", description, "'>")
    },
    paste0(
      "<meta property='og:image' content='https://restateinsight.com",
      image,
      "'>"
    ),
    paste0(
      "<meta name='twitter:image' content='https://restateinsight.com",
      twitter,
      "'>"
    ),
    "</head><body></body></html>"
  )
}

test_that("pages without a search description are reported, drafts are not", {
  fx <- make_fixture()
  write_file(fx$site, "posts/ok/index.html", meta_page(description = NULL))
  write_file(fx$root, "about.qmd", c("---", "title: about", "---"))
  write_file(fx$site, "about.html", meta_page())
  problems <- check_page_meta(fx$site, fx$root)
  expect_equal(problems$page, "posts/ok/index.html")
  expect_match(problems$problem, "description")
})

test_that("a post whose cover is not its social preview is reported", {
  fx <- make_fixture()
  cover <- function(image) {
    c("---", "title: ok", paste0("image: ", image), "---")
  }
  write_file(
    fx$site,
    "posts/ok/index.html",
    meta_page(image = "/static/profile.jpg")
  )
  write_file(fx$root, "posts/ok/index.qmd", cover("/static/cover.png"))
  expect_match(check_page_meta(fx$site, fx$root)$problem, "cover")

  write_file(fx$site, "posts/ok/index.html", meta_page())
  expect_equal(nrow(check_page_meta(fx$site, fx$root)), 0)
})

test_that("an SVG social preview is reported", {
  fx <- make_fixture()
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c("---", "title: ok", "image: /static/cover.svg", "---")
  )
  write_file(
    fx$site,
    "posts/ok/index.html",
    meta_page(image = "/static/cover.svg")
  )
  expect_match(check_page_meta(fx$site, fx$root)$problem, "SVG")
})

test_that("the cover is compared by its full path, in both preview tags", {
  fx <- make_fixture()
  page <- "posts/ok/index.html"
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c("---", "title: ok", "image: images/cover.png", "---")
  )
  own_cover <- "/posts/ok/images/cover.png"

  write_file(fx$site, page, meta_page(image = own_cover))
  expect_equal(nrow(check_page_meta(fx$site, fx$root)), 0)

  write_file(fx$site, page, meta_page(image = "/static/cover.png"))
  expect_match(check_page_meta(fx$site, fx$root)$problem, "cover")

  write_file(
    fx$site,
    page,
    meta_page(image = own_cover, twitter = "/static/profile.jpg")
  )
  expect_match(check_page_meta(fx$site, fx$root)$problem, "cover")
})

test_that("an SVG preview with a query string is reported", {
  fx <- make_fixture()
  write_file(
    fx$site,
    "posts/ok/index.html",
    meta_page(image = "/static/cover.svg?v=5")
  )
  expect_match(check_page_meta(fx$site, fx$root)$problem, "SVG")
})

text_page <- function(...) {
  c("<html><body><main>", ..., "</main></body></html>")
}

test_that("source text missing from the published page is reported", {
  fx <- make_fixture()
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c(
      "---",
      "title: ok",
      "---",
      "This sentence reached the published page.",
      "",
      "This correction never left the source file."
    )
  )
  write_file(
    fx$site,
    "posts/ok/index.html",
    text_page("<p>This sentence reached the published page.</p>")
  )
  stale <- check_stale_text(fx$site, fx$root)
  expect_equal(stale$page, "posts/ok/index.html")
  expect_equal(stale$text, "This correction never left the source file.")
})

test_that("text that differs only by Markdown syntax is not stale", {
  fx <- make_fixture()
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c(
      "---",
      "title: ok",
      "---",
      "## A heading with *emphasis* in it {#sec-one .unnumbered}",
      "",
      "1.  Preços **\"altos\"** em [São Paulo](https://example.com/a_(b)), veja `filter()`.[^1]",
      "",
      "[^1]: The note cites <https://example.com/note> as its source."
    )
  )
  write_file(
    fx$site,
    "posts/ok/index.html",
    text_page(
      "<h2>A heading with <em>emphasis</em> in it</h2>",
      "<ol><li>Preços <strong>\u201caltos\u201d</strong> em <a href='#'>São Paulo</a>,",
      "veja <code>filter()</code>.",
      "<a href='#fn1' class='footnote-ref'><sup>1</sup></a></li></ol>",
      "<p>The note cites <a href='#'>https://example.com/note</a> as its source.</p>"
    )
  )
  expect_equal(nrow(check_stale_text(fx$site, fx$root)), 0)
})

test_that("code, math, comments and drafts are not compared as text", {
  fx <- make_fixture()
  hidden <- c(
    "```{r}",
    "# a comment inside a chunk that is not echoed",
    "```",
    "",
    "$$",
    "y_{t} = \\beta_{0} + \\beta_{1} x_{t} + u_{t}",
    "$$",
    "",
    "The estimate of $\\beta_{1}$ is `r round(b, 2)` in this sample.",
    "",
    "<!-- a private note that",
    "spans more than one line of the source -->"
  )
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c("---", "title: ok", "---", hidden)
  )
  write_file(fx$site, "posts/ok/index.html", text_page("<p>Other</p>"))
  write_file(
    fx$root,
    "posts/draft/index.qmd",
    c("---", "draft: true", "---", "A sentence that only the draft has so far.")
  )
  expect_equal(nrow(check_stale_text(fx$site, fx$root)), 0)
})

test_that("stale text fails the site check", {
  fx <- make_fixture()
  before <- suppressMessages(check_site(fx$site, fx$root))$n_errors
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c("---", "title: ok", "---", "This correction never left the source file.")
  )
  after <- suppressMessages(check_site(fx$site, fx$root))$n_errors
  expect_equal(after, before + 1)
})

test_that("equations between paragraphs do not hide or create stale text", {
  fx <- make_fixture()
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c(
      "---",
      "title: ok",
      "---",
      "The estimated model has this form: $$",
      "y_{t} = \\phi_{1} y_{t-1}",
      "$$",
      "Note that the standard errors are large.",
      "",
      "\\begin{equation}",
      "\\text{a label that only the equation shows}",
      "\\end{equation}"
    )
  )
  write_file(
    fx$site,
    "posts/ok/index.html",
    text_page(
      "<p>The estimated model has this form: <span>\\[y\\]</span></p>",
      "<p>Note that the standard errors are large.</p>"
    )
  )
  expect_equal(nrow(check_stale_text(fx$site, fx$root)), 0)
})

test_that("stale text with braces is reported as written", {
  fx <- make_fixture()
  write_file(
    fx$root,
    "posts/ok/index.qmd",
    c(
      "---",
      "title: ok",
      "---",
      "The package {shiny} builds the whole app, see $\\phi_{1}$."
    )
  )
  report <- cli::cli_fmt(check_site(fx$site, fx$root))
  expect_match(paste(report, collapse = " "), "{shiny}", fixed = TRUE)
})
