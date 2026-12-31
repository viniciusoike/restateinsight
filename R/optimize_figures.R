# Figure Optimization Script ----
#
# PURPOSE
#   Shrinks the heavy files that posts publish, with no visible change:
#   1. SVGs: svgo rounds path coordinates to 2 decimals of a pixel. Covers
#      frozen figures and the images under static/images/ and posts/ that a
#      post mentions.
#   2. Frozen SVGs still above 1 MB compressed (choropleths with thousands of
#      polygons): replaced by a lossless WebP at twice the size the page
#      shows, and the frozen markdown points to the new file. A larger image
#      looks worse: the borders between polygons of the same color are seams
#      one pixel wide, which fade when the browser shrinks the image.
#   3. Leaflet maps: polygon coordinates keep 5 decimals (about 1 m).
#   4. PNGs with no commit yet: oxipng recompresses them without loss and keeps
#      their metadata, color profile included. Committed PNGs stay as they are, because git would
#      store the new version next to the old one.
#
#   Rendering a post with execution writes the original figures again, so run
#   this script after adding or re-executing a post, before committing. Files
#   already optimized are skipped. CI compresses every PNG of the live site
#   (see netlify.yml), including the ones committed before this script did.
#
# REQUIREMENTS
#   brew install svgo librsvg webp oxipng
#
# USAGE
#   Rscript R/optimize_figures.R                     # dry run
#   Rscript R/optimize_figures.R --apply             # write changes
#   Rscript R/optimize_figures.R --apply --webp-above 0.5   # limit in MB
#
#   Run from the project root. Undo with `git restore _freeze static posts`.
#   New PNGs have no version to restore, but their pixels do not change.

library(cli)
library(fs)

# Config ----------------------------------------------------------------------

FREEZE_ROOT <- "_freeze"
SVG_MIN_BYTES <- 100 * 1024
SVG_PRECISION <- 2L
WEBP_ABOVE_MB <- 1
# Twice the box that posts give to large maps: the 800 px text column by
# height=900px
WEBP_MAX_WIDTH <- 1600L
WEBP_MAX_HEIGHT <- 1800L
COORDINATE_DECIMALS <- 5L
PNG_PATHSPECS <- c("_freeze/*.png", "posts/*.png", "static/images/*.png")

# Leaflet polygons: "lng":[...] and "lat":[...], with the quotes escaped when
# the widget sits inside the freeze JSON
COORDINATE_PATTERN <- r"{\\?"(?:lng|lat)\\?":\[[^\]]*\]}"

# Helpers ---------------------------------------------------------------------

read_text <- function(path) {
  text <- rawToChar(readBin(path, "raw", file_size(path)))
  Encoding(text) <- "UTF-8"

  return(text)
}

write_text <- function(text, path) {
  writeBin(charToRaw(text), path)

  return(invisible(path))
}

run_tool <- function(tool, args) {
  # Node needs extra heap for the largest maps
  status <- system2(
    tool,
    args,
    stdout = FALSE,
    stderr = FALSE,
    env = "NODE_OPTIONS=--max-old-space-size=8192"
  )
  if (status != 0) {
    cli_abort("{.code {tool}} failed with status {status}.")
  }

  return(invisible(NULL))
}

compressed_mb <- function(path) {
  content <- readBin(path, "raw", file_size(path))

  return(length(memCompress(content, "gzip")) / 1e6)
}

# svgo drops the XML prolog that cairo and svglite write
has_prolog <- function(path) {
  return(identical(rawToChar(readBin(path, "raw", 5)), "<?xml"))
}

# SVG -------------------------------------------------------------------------

find_frozen_svgs <- function() {
  return(as.character(dir_ls(
    FREEZE_ROOT,
    recurse = TRUE,
    type = "file",
    regexp = "/figure-html/[^/]+\\.svg$"
  )))
}

# Images outside the freeze, restricted to those a post mentions by name
find_source_svgs <- function() {
  svgs <- as.character(dir_ls(
    c("static/images", "posts"),
    recurse = TRUE,
    type = "file",
    glob = "*.svg"
  ))
  posts <- dir_ls("posts", recurse = TRUE, type = "file", glob = "*.qmd")
  post_text <- vapply(posts, read_text, character(1))
  is_mentioned <- vapply(
    path_file(svgs),
    function(name) any(grepl(paste0("/", name), post_text, fixed = TRUE)),
    logical(1)
  )

  return(svgs[is_mentioned])
}

needs_svgo <- function(svgs) {
  is_heavy <- file_size(svgs) >= SVG_MIN_BYTES

  return(is_heavy & vapply(svgs, has_prolog, logical(1)))
}

minify_svg <- function(svg) {
  tmp <- file_temp(ext = "svg")
  on.exit(if (file_exists(tmp)) file_delete(tmp))
  run_tool(
    "svgo",
    c(
      "--precision",
      SVG_PRECISION,
      "--multipass",
      "--quiet",
      "--input",
      shQuote(path_abs(svg)),
      "--output",
      shQuote(tmp)
    )
  )
  if (file_size(tmp) < file_size(svg)) {
    file_copy(tmp, svg, overwrite = TRUE)
  }

  return(invisible(svg))
}

# WebP ------------------------------------------------------------------------

svg_to_webp <- function(svg, webp) {
  png <- file_temp(ext = "png")
  on.exit(if (file_exists(png)) file_delete(png))
  run_tool(
    "rsvg-convert",
    c(
      "--keep-aspect-ratio",
      "--width",
      WEBP_MAX_WIDTH,
      "--height",
      WEBP_MAX_HEIGHT,
      shQuote(svg),
      "--output",
      shQuote(png)
    )
  )
  run_tool(
    "cwebp",
    c("-quiet", "-lossless", "-z", 9, shQuote(png), "-o", shQuote(webp))
  )

  return(invisible(webp))
}

frozen_markdown_path <- function(svg) {
  return(path(path_dir(path_dir(svg)), "execute-results/html.json"))
}

# FALSE for leftovers of renamed chunks, which prune_build_cache.R archives
is_shown <- function(svg) {
  results <- frozen_markdown_path(svg)
  link <- paste0("figure-html/", path_file(svg))

  return(
    file_exists(results) && grepl(link, read_text(results), fixed = TRUE)
  )
}

# Replaces a frozen SVG by a WebP and points the frozen markdown to it
convert_frozen_svg <- function(svg) {
  webp <- path_ext_set(svg, "webp")
  results <- frozen_markdown_path(svg)

  svg_to_webp(svg, webp)
  frozen <- gsub(
    paste0("figure-html/", path_file(svg)),
    paste0("figure-html/", path_file(webp)),
    read_text(results),
    fixed = TRUE
  )
  write_text(frozen, results)
  file_delete(svg)

  return(invisible(webp))
}

# PNG -------------------------------------------------------------------------

run_git <- function(args) {
  output <- suppressWarnings(system2(
    "git",
    c("-c core.quotepath=off", args),
    stdout = TRUE
  ))
  if (!is.null(attr(output, "status"))) {
    cli_abort("{.code git {args[[1]]}} failed.")
  }

  return(output)
}

git_paths <- function(args) {
  return(run_git(c(args, "--", shQuote(PNG_PATHSPECS))))
}

find_uncommitted_pngs <- function() {
  new <- git_paths(c("ls-files", "--others", "--exclude-standard"))
  changed <- git_paths(c("diff", "--name-only", "--diff-filter=d", "HEAD"))

  pngs <- unique(c(new, changed))

  return(pngs[!is_committed(pngs)])
}

# TRUE for content that git already stores, such as the figures of a moved post
is_committed <- function(paths) {
  if (length(paths) == 0) {
    return(logical(0))
  }
  ids <- run_git(c("hash-object", "--", shQuote(paths)))
  committed <- run_git(c(
    "ls-tree",
    "-r",
    shQuote("--format=%(objectname)"),
    "HEAD"
  ))

  return(ids %in% committed)
}

find_staged_pngs <- function() {
  return(git_paths(c("diff", "--cached", "--name-only", "--diff-filter=d")))
}

compress_pngs <- function(pngs) {
  run_tool("oxipng", c("--opt 2", "--quiet", shQuote(pngs)))

  return(invisible(pngs))
}

# Leaflet ---------------------------------------------------------------------

trim_coordinates <- function(text) {
  matches <- gregexpr(COORDINATE_PATTERN, text, perl = TRUE)
  extra_decimals <- sprintf("(\\.\\d{%d})\\d+", COORDINATE_DECIMALS)
  regmatches(text, matches) <- lapply(
    regmatches(text, matches),
    function(x) gsub(extra_decimals, "\\1", x, perl = TRUE)
  )

  return(text)
}

# Frozen markdown embeds most widgets; some posts save them as HTML files
find_widget_files <- function() {
  return(as.character(dir_ls(
    FREEZE_ROOT,
    recurse = TRUE,
    type = "file",
    regexp = "/execute-results/html\\.json$|/widgets/[^/]+\\.html$"
  )))
}

# Scan ------------------------------------------------------------------------

if (!file_exists("_quarto.yml") || !dir_exists(FREEZE_ROOT)) {
  cli_abort(
    "Run this script from the project root (where {.file _quarto.yml} is)."
  )
}
tools <- c("svgo", "rsvg-convert", "cwebp", "oxipng")
missing_tools <- tools[!nzchar(Sys.which(tools))]
if (length(missing_tools) > 0) {
  cli_abort(c(
    "Missing command-line tool{?s}: {.code {missing_tools}}.",
    "i" = "Install with {.code brew install svgo librsvg webp oxipng}."
  ))
}

args <- commandArgs(trailingOnly = TRUE)
apply_changes <- "--apply" %in% args
webp_above <- if ("--webp-above" %in% args) {
  suppressWarnings(as.numeric(args[match("--webp-above", args) + 1]))
} else {
  WEBP_ABOVE_MB
}
if (is.na(webp_above)) {
  cli_abort("{.code --webp-above} needs a size in MB.")
}

svgs <- c(find_frozen_svgs(), find_source_svgs())
svgs <- svgs[needs_svgo(svgs)]
svg_bytes <- file_size(svgs)

cli_h1("SVGs to minify")
cli_ul(paste0(svgs, " (", format(svg_bytes), ")"))
cli_text("{length(svgs)} file{?s}, {sum(svg_bytes)}.")

pngs <- find_uncommitted_pngs()
png_bytes <- file_size(pngs)

cli_h1("Uncommitted PNGs to compress")
if (length(pngs) > 0) {
  cli_ul(paste0(pngs, " (", format(png_bytes), ")"))
}
cli_text("{length(pngs)} file{?s}, {sum(png_bytes)}.")

if (!apply_changes) {
  cli_rule()
  cli_alert_info("Dry run. Re-run with {.code --apply} to write changes.")
  quit(save = "no")
}

# Write -----------------------------------------------------------------------

for (svg in cli_progress_along(svgs, name = "Minifying SVGs")) {
  minify_svg(svgs[[svg]])
}
cli_alert_success("SVGs: {sum(svg_bytes)} to {sum(file_size(svgs))}.")

if (length(pngs) > 0) {
  compress_pngs(pngs)
  cli_alert_success("PNGs: {sum(png_bytes)} to {sum(file_size(pngs))}.")

  staged <- intersect(pngs, find_staged_pngs())
  if (length(staged) > 0) {
    cli_alert_warning(
      "Run {.code git add} again on these PNGs, which were staged before the compression:"
    )
    cli_ul(staged)
  }
}

cli_h1("SVGs replaced by WebP")
frozen_svgs <- Filter(is_shown, find_frozen_svgs())
is_above <- vapply(frozen_svgs, compressed_mb, numeric(1)) > webp_above
for (svg in frozen_svgs[is_above]) {
  webp <- convert_frozen_svg(svg)
  cli_alert_success("{.path {webp}} ({file_size(webp)})")
}

if (any(is_above)) {
  cli_alert_info(
    "Commit the new WebP files in {.path _freeze/}: CI renders the site from them."
  )
}

cli_h1("Leaflet coordinates")
for (widget in find_widget_files()) {
  text <- read_text(widget)
  trimmed <- trim_coordinates(text)
  if (!identical(text, trimmed)) {
    before <- file_size(widget)
    write_text(trimmed, widget)
    cli_alert_success("{.path {widget}}: {before} to {file_size(widget)}")
  }
}
