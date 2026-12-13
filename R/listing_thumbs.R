# Listing Thumbnail Script ----
#
# PURPOSE
#   Listing pages (blog, tutorials) show post covers in cards about 360 px
#   wide, while the covers are up to 2700 px wide. This script gives the cards
#   an 800 px WebP. Posts keep the full cover in `image:`, which social media
#   previews use.
#
#   Runs in two modes:
#   - after each render (project.post-render in _quarto.yml): points the card
#     images of the rendered pages to the thumbnails that exist. A cover
#     without a thumbnail keeps its original image.
#   - with --build: creates the missing thumbnails from the covers in _site/.
#     A cover newer than its thumbnail is built again.
#
# USAGE
#   Rscript R/listing_thumbs.R --build   # after adding a post; commit the result
#
#   Run from the project root, with blog.html already rendered.
#   Thumbnails mirror the cover's path:
#     static/images/standalone/x.png
#       -> static/images/listing/standalone/x.png.webp

library(cli)
library(fs)

# Config ----------------------------------------------------------------------

THUMB_ROOT <- "static/images/listing"
THUMB_WIDTH <- 800L
THUMB_QUALITY <- 85L

CARD_PATTERN <- '<img[^>]*class="thumbnail-image[^>]*>'
SRC_PATTERN <- '(?<=src=")[^"]*'

# Helpers ---------------------------------------------------------------------

read_text <- function(path) {
  text <- rawToChar(readBin(path, "raw", file_size(path)))
  Encoding(text) <- "UTF-8"

  return(text)
}

# "./static/images/a/x.png" -> "static/images/listing/a/x.png.webp"
thumb_path <- function(src) {
  cover <- sub("^\\./", "", src)

  return(paste0(THUMB_ROOT, "/", sub("^static/images/", "", cover), ".webp"))
}

is_thumb <- function(src) {
  return(startsWith(sub("^\\./", "", src), paste0(THUMB_ROOT, "/")))
}

# Undoes thumb_path(): the cover lives under static/images/ or, for figures
# made by a post, at the same path from the site root
cover_source <- function(thumb_src, site) {
  cover <- sub(paste0("^\\./", THUMB_ROOT, "/(.*)\\.webp$"), "\\1", thumb_src)
  in_images <- paste0("static/images/", cover)
  is_image <- file_exists(path(site, utils::URLdecode(in_images)))

  return(paste0("./", if (is_image) in_images else cover))
}

# Images of the cards that this site serves
card_sources <- function(html) {
  cards <- regmatches(html, gregexpr(CARD_PATTERN, html))[[1]]
  sources <- regmatches(cards, regexpr(SRC_PATTERN, cards, perl = TRUE))

  return(unique(sources[!grepl("^([a-z]+:|//)", sources)]))
}

# Build -----------------------------------------------------------------------

build_thumb <- function(cover, thumb) {
  image <- if (tolower(path_ext(cover)) == "svg") {
    magick::image_read_svg(cover, width = THUMB_WIDTH)
  } else {
    magick::image_read(cover)[1]
  }
  # ">" only shrinks: a cover already narrower than the limit keeps its size
  image <- magick::image_resize(image, paste0(THUMB_WIDTH, "x>"))
  dir_create(path_dir(thumb))
  magick::image_write(image, thumb, format = "webp", quality = THUMB_QUALITY)

  return(invisible(thumb))
}

build_thumbs <- function(pages, site) {
  sources <- unique(unlist(lapply(pages, function(p) {
    card_sources(read_text(p))
  })))
  swapped <- is_thumb(sources)
  sources[swapped] <- vapply(
    sources[swapped],
    cover_source,
    character(1),
    site = site
  )
  covers <- path(
    site,
    vapply(sub("^\\./", "", sources), utils::URLdecode, character(1))
  )
  thumbs <- vapply(sources, thumb_path, character(1))
  is_stale <- !file_exists(thumbs) |
    file_info(covers)$modification_time > file_info(thumbs)$modification_time

  for (i in which(is_stale)) {
    build_thumb(covers[[i]], thumbs[[i]])
    cli_alert_success("{.path {thumbs[[i]]}} ({file_size(thumbs[[i]])})")
  }
  cli_alert_info("{sum(is_stale)} thumbnail{?s} built.")

  return(invisible(thumbs))
}

# Swap ------------------------------------------------------------------------

swap_page <- function(page, site) {
  html <- read_text(page)
  matches <- gregexpr(CARD_PATTERN, html)
  cards <- regmatches(html, matches)[[1]]
  for (src in card_sources(html)) {
    thumb <- if (is_thumb(src)) sub("^\\./", "", src) else thumb_path(src)
    if (!file_exists(thumb)) {
      next
    }
    # Quarto copies only the files it finds linked in the pages
    dir_create(path(site, path_dir(thumb)))
    file_copy(thumb, path(site, thumb), overwrite = TRUE)
    cards <- sub(
      paste0('src="', src, '"'),
      paste0('src="./', thumb, '"'),
      cards,
      fixed = TRUE
    )
  }
  swapped <- html
  regmatches(swapped, matches) <- list(cards)
  if (!identical(swapped, html)) {
    writeBin(charToRaw(swapped), page)
  }

  return(invisible(page))
}

# Main ------------------------------------------------------------------------

site <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_site")
pages <- dir_ls(site, glob = "*.html")

if ("--build" %in% commandArgs(trailingOnly = TRUE)) {
  build_thumbs(pages, site)
}
for (page in pages) {
  swap_page(page, site)
}
