# Site Health Check ----
#
# PURPOSE
#   Scans a rendered site (default `_site/`) for defects users would see:
#   - internal links and asset references that resolve to no file;
#   - references to build-output paths (`/_site/`, `/_site-draft/`);
#   - nested build-output folders inside the site;
#   - draft posts listed in sitemap.xml, search.json, listings.json or the
#     RSS feed, and non-HTML artifacts (PDF, PNG, ...) published next to a
#     draft;
#   - pages without a description, and posts whose cover does not reach their
#     social media preview;
#   - published posts whose prose differs from their _freeze/ entry, so the
#     site shows the text from before the edit;
#   - referenced assets above 5 MB (warning only).
#
#   HTML pages and the RSS feed (blog.xml) item bodies are both scanned.
#   External links are not checked.
#
# USAGE
#   Rscript R/check_site.R                 # checks _site/
#   Rscript R/check_site.R path/to/site    # checks another output dir
#
#   Run from the project root. Exits with status 1 when any error is found.

library(cli)
library(fs)
library(xml2)

# Config ----------------------------------------------------------------------

SITE_HOSTS <- "^https?://(www\\.)?restateinsight\\.com"
# A path component such as _site/ or _site-draft/ below the site root
NESTED_BUILD_PATTERN <- "(^|/)_site[^/]*/"
BUILD_PATH_PATTERN <- "(^|/)_site(-draft)?/"
LARGE_ASSET_BYTES <- 5 * 1024^2
# Inline R code, which knitr replaces with its value
INLINE_CODE <- "`r [^`]+`"
# Chunk option that prints Markdown into the freeze without an output div
ASIS_OUTPUT <- "\\b(results|output)\\s*[:=]\\s*[\"']?asis"
SKIP_SCHEMES <- "^(#|mailto:|tel:|javascript:|data:|about:|//)"

REF_XPATHS <- c(
  href = "//a[@href] | //link[@href] | //area[@href]",
  src = "//img[@src] | //script[@src] | //iframe[@src] | //source[@src] | //video[@src] | //audio[@src] | //embed[@src]",
  srcset = "//img[@srcset] | //source[@srcset]",
  content = "//meta[@property='og:image' or @name='twitter:image'][@content]"
)

# Reference extraction --------------------------------------------------------

#' All link and asset URLs in a parsed HTML document, one per element.
extract_refs <- function(doc) {
  # An empty file parses to a document without a root node
  if (!inherits(doc, "xml_node")) {
    return(character())
  }
  refs <- lapply(names(REF_XPATHS), function(attr) {
    nodes <- xml_find_all(doc, REF_XPATHS[[attr]])
    values <- xml_attr(nodes, attr)
    if (attr == "srcset") {
      values <- unlist(lapply(strsplit(values, ","), function(x) {
        sub("\\s+\\S+$", "", trimws(x))
      }))
    }
    values
  })
  urls <- trimws(unlist(refs))
  urls[!is.na(urls) & nzchar(urls)]
}

#' TRUE for URLs that point inside this site.
is_internal <- function(url) {
  is_site_host <- grepl(SITE_HOSTS, url)
  has_scheme <- grepl("^[a-zA-Z][a-zA-Z0-9+.-]*:", url)
  !grepl(SKIP_SCHEMES, url) & (is_site_host | !has_scheme)
}

#' Map an internal URL found on `page` to a file path inside `site`.
#' Returns the first existing candidate, or the primary candidate if none
#' exists (so the caller can report it).
resolve_ref <- function(url, page, site) {
  path <- sub("[?#].*$", "", sub(SITE_HOSTS, "", url))
  path <- utils::URLdecode(path)
  if (!nzchar(path)) {
    return(page)
  }

  base <- if (startsWith(path, "/")) {
    path(site, sub("^/+", "", path))
  } else {
    path(path_dir(page), path)
  }
  base <- path_norm(base)

  # Netlify serves /foo from foo, foo/index.html or foo.html
  candidates <- c(base, path(base, "index.html"), paste0(base, ".html"))
  hit <- candidates[file_exists_exact(candidates) & !dir_exists(candidates)]
  if (length(hit) > 0) hit[[1]] else base
}

#' Like file_exists(), but case-sensitive on case-insensitive file systems
#' (macOS), so local runs agree with CI and Netlify.
file_exists_exact <- function(files) {
  files <- as.character(files)
  vapply(
    files,
    function(f) {
      file_exists(f) && basename(f) %in% dir(dirname(f), all.files = TRUE)
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

# Page discovery --------------------------------------------------------------

#' HTML pages in the site, skipping nested build-output folders.
list_pages <- function(site) {
  pages <- dir_ls(site, recurse = TRUE, glob = "*.html", type = "file")
  rel <- path_rel(pages, site)
  pages[!grepl(NESTED_BUILD_PATTERN, rel)]
}

#' RSS item bodies as list(page = <file the item maps to>, doc = <html>).
read_feed_items <- function(site) {
  feed <- path(site, "blog.xml")
  if (!file_exists(feed)) {
    return(list())
  }
  items <- xml_find_all(read_xml(feed), "//item")
  lapply(items, function(item) {
    link <- xml_text(xml_find_first(item, "link"))
    body <- xml_text(xml_find_first(item, "description"))
    page <- resolve_ref(link, path(site, "index.html"), site)
    list(page = page, doc = read_html(paste0("<div>", body, "</div>")))
  })
}

# Checks ----------------------------------------------------------------------

#' Data frame of every internal reference with its resolved file.
collect_refs <- function(site) {
  sources <- c(
    lapply(as.character(list_pages(site)), function(p) {
      list(page = p, doc = read_html(p))
    }),
    read_feed_items(site)
  )
  feed_pages <- length(sources) - length(list_pages(site))

  rows <- lapply(seq_along(sources), function(i) {
    src <- sources[[i]]
    urls <- extract_refs(src$doc)
    urls <- unique(urls[is_internal(urls)])
    if (length(urls) == 0) {
      return(NULL)
    }
    origin <- as.character(path_rel(src$page, site))
    if (i > length(sources) - feed_pages) {
      origin <- paste0("blog.xml -> ", origin)
    }
    data.frame(
      origin = origin,
      url = urls,
      file = vapply(urls, resolve_ref, "", page = src$page, site = site),
      row.names = NULL
    )
  })
  refs <- do.call(rbind, rows)
  if (is.null(refs)) {
    refs <- data.frame(
      origin = character(),
      url = character(),
      file = character()
    )
  }
  refs
}

check_broken_refs <- function(refs) {
  refs[!file_exists_exact(refs$file), c("origin", "url")]
}

check_build_paths <- function(refs) {
  path_part <- sub("[?#].*$", "", sub(SITE_HOSTS, "", refs$url))
  refs[grepl(BUILD_PATH_PATTERN, path_part), c("origin", "url")]
}

#' Top-most nested build-output folders at any depth of the site.
check_nested_build_dirs <- function(site) {
  dirs <- as.character(path_rel(
    dir_ls(site, type = "directory", recurse = TRUE),
    site
  ))
  dirs[grepl("(^|/)_site[^/]*$", dirs) & !grepl(NESTED_BUILD_PATTERN, dirs)]
}

check_large_assets <- function(refs, limit = LARGE_ASSET_BYTES) {
  files <- unique(refs$file[file_exists(refs$file)])
  sizes <- file_size(files)
  big <- files[sizes > limit]
  data.frame(
    file = as.character(big),
    mb = round(as.numeric(sizes[sizes > limit]) / 1024^2, 1)
  )
}

#' Source files of the site, skipping `_`-prefixed and tool folders.
list_sources <- function(source_dir) {
  qmds <- dir_ls(source_dir, recurse = TRUE, glob = "*.qmd", type = "file")
  rel <- path_rel(qmds, source_dir)
  qmds[!grepl("(^|/)(_[^/]*|\\.quarto|renv)/", rel)]
}

#' Front matter of a source file as a list, or NULL when it has none.
read_front_matter <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  ends <- which(lines == "---")
  if (length(ends) < 2 || ends[[1]] != 1) {
    return(NULL)
  }
  tryCatch(
    yaml::yaml.load(paste(lines[2:(ends[[2]] - 1)], collapse = "\n")),
    error = function(e) NULL
  )
}

#' Source files whose front matter has `draft: true`.
find_drafts <- function(source_dir) {
  qmds <- list_sources(source_dir)
  is_draft <- vapply(
    qmds,
    function(f) isTRUE(read_front_matter(f)$draft),
    logical(1)
  )
  as.character(path_rel(qmds[is_draft], source_dir))
}

#' Supporting folders (`<stem>_files/`) that the site holds for draft posts.
#' Quarto copies a draft's frozen figures into the output even though the
#' page itself renders as an empty stub.
draft_output_dirs <- function(site, source_dir = ".") {
  dirs <- paste0(path_ext_remove(find_drafts(source_dir)), "_files")
  dirs[dir_exists(path(site, dirs))]
}

#' Draft pages listed in site indexes, non-HTML files published under a
#' draft's output stem (e.g. a PDF rendered from a draft .qmd), and a
#' draft's supporting folder.
check_draft_leaks <- function(site, source_dir) {
  drafts <- find_drafts(source_dir)
  if (length(drafts) == 0) {
    return(data.frame(draft = character(), where = character()))
  }
  index_files <- path(
    site,
    c("sitemap.xml", "search.json", "listings.json", "blog.xml")
  )
  index_files <- index_files[file_exists(index_files)]
  index_text <- vapply(
    index_files,
    function(f) {
      paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    },
    ""
  )

  leaks <- lapply(drafts, function(d) {
    stem <- path_ext_remove(d)
    html <- paste0(stem, ".html")
    # A post's index.qmd is listed by its folder URL as well
    needles <- c(
      html,
      if (path_file(stem) == "index") paste0(path_dir(stem), "/")
    )
    in_index <- vapply(
      index_text,
      function(txt) {
        any(vapply(needles, grepl, logical(1), x = txt, fixed = TRUE))
      },
      logical(1)
    )

    artifacts <- dir_ls(path(site, path_dir(d)), type = "file", fail = FALSE)
    artifacts <- artifacts[
      path_ext_remove(path_file(artifacts)) == path_file(stem) &
        path_ext(artifacts) != "html"
    ]

    support <- paste0(stem, "_files")
    where <- c(
      as.character(path_file(index_files[in_index])),
      as.character(path_rel(artifacts, site)),
      if (dir_exists(path(site, support))) support
    )
    if (length(where) == 0) NULL else data.frame(draft = d, where = where)
  })
  out <- do.call(rbind, leaks)
  if (is.null(out)) {
    data.frame(draft = character(), where = character())
  } else {
    out
  }
}

#' Where an image of `page` lives: a file path inside the site, or the URL
#' without its query for an external image.
image_location <- function(url, page, site) {
  if (is_internal(url)) {
    as.character(resolve_ref(url, path(site, page), site))
  } else {
    sub("[?#].*$", "", url)
  }
}

#' Published pages without the text and image that search engines and social
#' media show: no description, a post cover that is not the social preview, or
#' an SVG preview (LinkedIn and X show none).
check_page_meta <- function(site, source_dir) {
  sources <- list_sources(source_dir)
  sources <- sources[
    !path_rel(sources, source_dir) %in% c(find_drafts(source_dir), "404.qmd")
  ]
  pages <- path_ext_set(path_rel(sources, source_dir), "html")
  published <- file_exists(path(site, pages))

  rows <- Map(
    function(source, page) {
      doc <- read_html(path(site, page))
      if (!inherits(doc, "xml_node")) {
        return(NULL)
      }
      description <- xml_find_first(
        doc,
        "//meta[@name='description'][normalize-space(@content) != '']"
      )
      previews <- xml_attr(
        xml_find_all(
          doc,
          "//meta[@property='og:image' or @name='twitter:image']"
        ),
        "content"
      )
      previews <- vapply(previews, image_location, "", page, site)
      cover <- read_front_matter(source)$image
      problem <- c(
        if (inherits(description, "xml_missing")) "no description",
        if (
          !is.null(cover) &&
            !identical(unique(previews), image_location(cover, page, site))
        ) {
          "the cover is not the social preview"
        },
        if (any(tolower(path_ext(previews)) == "svg")) {
          "the social preview is an SVG"
        }
      )
      if (length(problem) > 0) data.frame(page = page, problem = problem)
    },
    sources[published],
    as.character(pages[published])
  )
  out <- do.call(rbind, unname(rows))
  if (is.null(out)) {
    data.frame(page = character(), problem = character())
  } else {
    out
  }
}

#' Pages that request CARTO tiles without an API key. CARTO serves only a
#' watermark to keyless raster requests, e.g. after a post that still calls
#' addProviderTiles("CartoDB...") is re-rendered (use R/carto_tiles.R).
check_unkeyed_carto <- function(site) {
  pages <- list_pages(site)
  unkeyed <- vapply(
    as.character(pages),
    function(p) {
      txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
      grepl(
        "addProviderTiles[\\\\\"]*,[\\\\\"]*args[\\\\\"]*:\\[[\\\\\"]*CartoDB",
        txt
      ) ||
        has_unkeyed_tile_url(txt)
    },
    logical(1),
    USE.NAMES = FALSE
  )
  as.character(path_rel(pages[unkeyed], site))
}

#' TRUE when any CARTO tile URL in `txt` lacks a nonempty `key` query
#' parameter. URLs end at a quote, backslash or whitespace, so this also works
#' on JSON escaped inside JSON (freeze files).
has_unkeyed_tile_url <- function(txt) {
  urls <- regmatches(
    txt,
    gregexpr("basemaps\\.cartocdn\\.com/[^\"'\\\\[:space:]]+", txt)
  )[[1]]
  tiles <- urls[grepl("\\.png", urls)]
  any(!grepl("[?&;]key=[^&\"'\\\\[:space:]]", tiles))
}

# Stale freezes ---------------------------------------------------------------

#' Prose of a Markdown document: everything outside the front matter, HTML
#' comments, fenced blocks and the output of executed chunks (`::: {.cell...}` in a freeze).
extract_prose <- function(text) {
  lines <- strsplit(paste(text, collapse = "\n"), "\r?\n")[[1]]
  ends <- which(trimws(lines) == "---")
  if (length(ends) >= 2 && ends[[1]] == 1) {
    lines <- lines[-seq_len(ends[[2]])]
  }

  keep <- logical(length(lines))
  fence <- ""
  cell_depth <- 0
  in_comment <- FALSE
  for (i in seq_along(lines)) {
    if (!nzchar(fence)) {
      text <- lines[[i]]
      if (in_comment) {
        in_comment <- !grepl("-->", text, fixed = TRUE)
        text <- if (in_comment) "" else sub("^.*?-->", "", text, perl = TRUE)
      }
      text <- gsub("<!--.*?-->", "", text, perl = TRUE)
      if (grepl("<!--", text, fixed = TRUE)) {
        in_comment <- TRUE
        text <- sub("<!--.*$", "", text, perl = TRUE)
      }
      lines[[i]] <- text
    }
    line <- trimws(lines[[i]])
    marker <- regmatches(line, regexpr("^(`{3,}|~{3,})", line))
    if (nzchar(fence)) {
      if (startsWith(line, fence)) {
        fence <- ""
      }
    } else if (length(marker) > 0) {
      fence <- marker
    } else if (cell_depth > 0) {
      # Output divs nest inside the cell; a bare ::: closes the innermost one
      if (grepl("^:::+$", line)) {
        cell_depth <- cell_depth - 1
      } else if (startsWith(line, ":::")) {
        cell_depth <- cell_depth + 1
      }
    } else if (grepl("^:::+ *\\{\\.cell\\b", line)) {
      cell_depth <- 1
    } else {
      keep[[i]] <- TRUE
    }
  }

  return(lines[keep])
}

#' Letters, digits, and the marks that change a number: decimal separators,
#' minus signs and percent signs. HTML tags, span attributes, other punctuation
#' and spacing are formatting.
normalize_prose <- function(lines) {
  lines <- sub("^\\s*\\d+[.)]\\s+", "", lines, perl = TRUE)
  lines <- gsub("</?[A-Za-z][^>]*>|(?<=\\])\\{[^}]*\\}", "", lines, perl = TRUE)
  other <- "(?!(?<=\\d)[.,](?=\\d)|[-\u2212](?=\\d)|%)[^\\p{L}\\p{N}]"

  return(gsub(other, "", lines, perl = TRUE))
}

#' Lines of `lines` whose text does not occur in `reference`. A line with
#' inline R code is compared piece by piece, around the computed values.
find_missing_lines <- function(lines, reference) {
  reference <- paste(normalize_prose(reference), collapse = "")
  is_missing <- vapply(
    strsplit(lines, INLINE_CODE, perl = TRUE),
    function(pieces) {
      pieces <- normalize_prose(pieces)
      pieces <- pieces[nzchar(pieces)]
      found <- vapply(pieces, grepl, logical(1), x = reference, fixed = TRUE)
      return(!all(found))
    },
    logical(1)
  )

  return(trimws(lines[is_missing]))
}

#' TRUE for lines that show a computed value: they match a source line with
#' inline R code once the code is replaced by any text.
is_inline_result <- function(lines, source_lines) {
  templates <- grep(INLINE_CODE, source_lines, perl = TRUE, value = TRUE)
  matched <- logical(length(lines))
  for (template in templates) {
    # The extra piece keeps the end of the line when it is not inline code
    pieces <- strsplit(paste0(template, " "), INLINE_CODE, perl = TRUE)[[1]]
    pattern <- paste0("\\Q", normalize_prose(pieces), "\\E", collapse = ".*")
    pattern <- paste0("^", pattern, "$")
    matched <- matched | grepl(pattern, normalize_prose(lines), perl = TRUE)
  }

  return(matched)
}

#' Edits that separate the source of a post from its frozen Markdown.
find_edits <- function(source_text, frozen_text) {
  source_prose <- extract_prose(source_text)
  frozen_prose <- extract_prose(frozen_text)
  is_asis <- any(grepl(ASIS_OUTPUT, source_text, perl = TRUE))
  is_inline <- any(grepl(INLINE_CODE, source_prose, perl = TRUE))

  added <- find_missing_lines(source_prose, frozen_prose)
  # Text printed by an asis chunk looks like text deleted from the source
  removed <- if (is_asis) {
    character()
  } else {
    find_missing_lines(frozen_prose, source_prose)
  }
  removed <- removed[!is_inline_result(removed, source_prose)]
  edits <- c(
    sprintf("not published: %s", added),
    sprintf("still published: %s", removed)
  )

  joined <- function(lines) paste(normalize_prose(lines), collapse = "")
  is_comparable <- !is_asis && !is_inline && length(edits) == 0
  if (is_comparable && joined(source_prose) != joined(frozen_prose)) {
    edits <- "the text is in another order, or a repeated passage changed"
  }

  return(edits)
}

#' Published posts whose prose differs from their _freeze/ entry. Project
#' renders replay the freeze, so such an edit is not on the site until the post
#' is rendered again (or blessed, see R/bless_freeze.R).
check_stale_freeze <- function(source_dir) {
  sources <- as.character(path_rel(list_sources(source_dir), source_dir))
  sources <- setdiff(sources, find_drafts(source_dir))
  freezes <- path(
    source_dir,
    "_freeze",
    path_ext_remove(sources),
    "execute-results",
    "html.json"
  )

  rows <- Map(
    function(source, freeze) {
      source_text <- readLines(
        path(source_dir, source),
        warn = FALSE,
        encoding = "UTF-8"
      )
      # Quarto ignores the freeze of a source without chunks
      if (!any(grepl("^\\s*```+\\s*\\{r[ ,}]", source_text))) {
        return(NULL)
      }
      frozen <- jsonlite::fromJSON(freeze, simplifyVector = FALSE)
      problem <- find_edits(source_text, frozen$result$markdown)
      return(data.frame(
        source = rep(source, length(problem)),
        problem = problem
      ))
    },
    sources[file_exists(freezes)],
    freezes[file_exists(freezes)]
  )
  stale <- do.call(rbind, unname(rows))
  if (is.null(stale)) {
    stale <- data.frame(source = character(), problem = character())
  }

  return(stale)
}

# Report ----------------------------------------------------------------------

report_rows <- function(df, header, fmt) {
  if (nrow(df) == 0) {
    cli_alert_success("{header}: none")
    return(invisible())
  }
  cli_alert_danger("{header}: {nrow(df)}")
  shown <- utils::head(df, 50)
  for (i in seq_len(nrow(shown))) {
    # Passed as a value, so braces in the text are not read as code
    line <- fmt(shown[i, , drop = FALSE])
    cli_bullets(c(" " = "{line}"))
  }
  if (nrow(df) > 50) cli_bullets(c(" " = "... and {nrow(df) - 50} more"))
}

check_site <- function(site = "_site", source_dir = ".") {
  if (!dir_exists(site)) {
    cli_abort("Site directory {.path {site}} does not exist.")
  }
  cli_h1("Checking {.path {site}}")

  refs <- collect_refs(site)
  results <- list(
    broken = check_broken_refs(refs),
    build_paths = check_build_paths(refs),
    nested = data.frame(dir = check_nested_build_dirs(site)),
    drafts = check_draft_leaks(site, source_dir),
    carto = data.frame(page = check_unkeyed_carto(site)),
    meta = check_page_meta(site, source_dir),
    stale = check_stale_freeze(source_dir),
    large = check_large_assets(refs)
  )

  report_rows(results$broken, "Broken internal references", function(r) {
    paste0(r$origin, " -> ", r$url)
  })
  report_rows(
    results$build_paths,
    "References to build-output paths",
    function(r) {
      paste0(r$origin, " -> ", r$url)
    }
  )
  report_rows(results$nested, "Nested build-output folders", function(r) r$dir)
  report_rows(results$drafts, "Draft leaks", function(r) {
    paste0(r$draft, " in ", r$where)
  })
  report_rows(results$carto, "CARTO tiles without an API key", function(r) {
    r$page
  })
  report_rows(
    results$meta,
    "Page descriptions and social previews",
    function(r) {
      paste0(r$page, ": ", r$problem)
    }
  )
  report_rows(
    results$stale,
    "Edits missing from _freeze/ (render the post again)",
    function(r) {
      paste0(r$source, ": ", strtrim(r$problem, 120))
    }
  )
  if (nrow(results$large) > 0) {
    cli_alert_warning("Referenced assets over 5 MB: {nrow(results$large)}")
    for (i in seq_len(nrow(results$large))) {
      cli_bullets(c(
        " " = "{results$large$mb[i]} MB {path_rel(results$large$file[i], site)}"
      ))
    }
  }

  n_errors <- sum(vapply(
    results[setdiff(names(results), "large")],
    nrow,
    0L
  ))
  results$n_errors <- n_errors
  invisible(results)
}

# Main ------------------------------------------------------------------------

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  site <- if (length(args) > 0) args[[1]] else "_site"
  res <- check_site(site)
  if (res$n_errors > 0) {
    cli_alert_danger("{res$n_errors} problem{?s} found.")
    quit(status = 1)
  }
  cli_alert_success("Site check passed.")
}
