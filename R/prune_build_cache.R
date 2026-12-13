# Build Cache Pruning Script ----
#
# PURPOSE
#   Removes build leftovers that no render will ever read again:
#   - _freeze/ entries whose source .qmd no longer exists (renamed or
#     deleted posts)
#   - .quarto/quarto-session-temp* dirs left behind by killed renders
#   - _freeze/ figures that no document shows any more, such as
#     unnamed-chunk-2-1.svg after its chunk got a label. Quarto publishes
#     every frozen figure, shown or not.
#
#   Orphaned figures double as visual references, so the script moves them to
#   an archive folder, one subfolder per post, and never deletes them. Without
#   --archive-to it only lists them.
#
#   Dry run by default: prints what would be removed and exits.
#
# USAGE
#   Rscript R/prune_build_cache.R                                 # dry run
#   Rscript R/prune_build_cache.R --apply                         # delete
#   Rscript R/prune_build_cache.R --apply --archive-to <folder>   # + figures
#
#   Run from the project root. Orphaned _freeze/ entries are tracked in git,
#   so a deletion can be undone with `git restore _freeze/`. Session temp
#   dirs are gitignored scratch space; they are skipped while any quarto
#   render or preview process is running.

library(cli)
library(fs)

# Config ----------------------------------------------------------------------

FREEZE_ROOT <- "_freeze/posts"
QUARTO_DIR <- ".quarto"
FIGURE_PATTERN <- "/figure-html/[^/]+\\.(svg|png|jpe?g|gif|webp)$"

# Helpers ---------------------------------------------------------------------

find_freeze_orphans <- function(freeze_root) {
  markers <- dir_ls(
    freeze_root,
    recurse = TRUE,
    type = "directory",
    regexp = "/(execute-results|figure-html)$"
  )
  doc_dirs <- unique(path_dir(markers))
  sources <- paste0(path_rel(doc_dirs, start = "_freeze"), ".qmd")

  return(doc_dirs[!file_exists(sources)])
}

read_text <- function(path) {
  text <- rawToChar(readBin(path, "raw", file_size(path)))
  Encoding(text) <- "UTF-8"

  return(text)
}

# "_freeze/posts/<cat>/<slug>/index/figure-html/x.svg" -> the part before
# "/figure-html"
figure_doc <- function(figures) {
  return(sub("/figure-html/.*$", "", figures))
}

# Figures missing from their own document's frozen markdown and from every
# other file that could link to them. Links are matched from the post's folder
# on ("<slug>/index_files/figure-html/x.png"), which covers absolute paths and
# relative ones from a sibling post. Everything a renamed or deleted post left
# in figure-html/ counts as an orphan, widgets and PDFs included.
find_orphan_figures <- function(freeze_root) {
  files <- as.character(dir_ls(
    freeze_root,
    recurse = TRUE,
    type = "file",
    regexp = "/figure-html/"
  ))
  has_source <- file_exists(paste0(
    path_rel(figure_doc(files), start = "_freeze"),
    ".qmd"
  ))
  figures <- files[!has_source | grepl(FIGURE_PATTERN, files)]
  doc_dirs <- figure_doc(figures)

  frozen <- dir_ls(
    freeze_root,
    recurse = TRUE,
    glob = "*/execute-results/*.json"
  )
  frozen_text <- vapply(frozen, read_text, character(1))
  frozen_dirs <- as.character(path_dir(path_dir(frozen)))

  sources <- c(
    dir_ls("posts", recurse = TRUE, type = "file", regexp = "\\.(qmd|yml)$"),
    dir_ls(".", type = "file", regexp = "\\.(qmd|yml)$|_redirects$"),
    dir_ls("static/gallery", glob = "*.json", fail = FALSE)
  )
  all_text <- c(frozen_text, vapply(sources, read_text, character(1)))

  # Links may encode spaces and accents ("plot%202.png")
  contains <- function(text, link) {
    encoded <- utils::URLencode(link)
    lowercase <- gsub("(%[0-9A-F]{2})", "\\L\\1", encoded, perl = TRUE)
    links <- unique(c(link, encoded, lowercase))

    return(any(vapply(
      links,
      function(x) any(grepl(x, text, fixed = TRUE)),
      logical(1)
    )))
  }
  is_orphan <- vapply(
    seq_along(figures),
    function(i) {
      doc <- path_rel(doc_dirs[[i]], start = "_freeze")
      if (!file_exists(paste0(doc, ".qmd"))) {
        return(TRUE)
      }
      in_page <- paste0("figure-html/", path_file(figures[[i]]))
      stem <- if (path_file(doc) == "index") {
        path(path_file(path_dir(doc)), "index")
      } else {
        path_file(doc)
      }
      is_own <- frozen_dirs == doc_dirs[[i]]

      return(
        !contains(frozen_text[is_own], in_page) &&
          !contains(all_text, paste0(stem, "_files/", in_page))
      )
    },
    logical(1)
  )

  return(figures[is_orphan])
}

# "_freeze/posts/<cat>/<slug>/index/figure-html/x.svg" -> "<slug>"
figure_post <- function(figures) {
  docs <- figure_doc(figures)
  is_index <- path_file(docs) == "index"
  docs[is_index] <- path_dir(docs[is_index])

  return(path_file(docs))
}

# Where to archive a figure: its own name or, when a different figure already
# has that name, the name plus the figure's md5. Never an occupied path, unless
# it holds the same figure.
archive_target <- function(figure, archive_dir) {
  hash <- unname(tools::md5sum(figure))
  name <- path_file(figure)
  folder <- path(
    archive_dir,
    figure_post(figure),
    path_dir(sub("^.*/figure-html/", "", figure))
  )
  candidates <- path(
    folder,
    c(
      name,
      paste0(
        path_ext_remove(name),
        "-",
        c(substr(hash, 1, 8), hash),
        ".",
        path_ext(name)
      )
    )
  )
  is_free <- !file_exists(candidates) |
    unname(tools::md5sum(candidates)) %in% hash
  if (!any(is_free)) {
    cli_abort(
      "No free name for {.path {figure}} in {.path {folder}}. Nothing was deleted."
    )
  }

  return(candidates[is_free][[1]])
}

# Copies every figure and checks the copies before deleting any original.
archive_figures <- function(figures, archive_dir) {
  for (figure in figures) {
    target <- archive_target(figure, archive_dir)
    dir_create(path_dir(target))
    if (!file_exists(target)) {
      file_copy(figure, target, overwrite = FALSE)
    }
    if (
      !identical(unname(tools::md5sum(target)), unname(tools::md5sum(figure)))
    ) {
      cli_abort(
        "{.path {figure}} did not copy correctly to {.path {target}}. Nothing was deleted."
      )
    }
  }
  file_delete(figures)

  return(invisible(figures))
}

# Resolves symlinks for a folder that may not exist yet
path_real_or_abs <- function(folder) {
  existing <- path_abs(folder)
  while (!dir_exists(existing)) {
    existing <- path_dir(existing)
  }

  return(path(path_real(existing), path_rel(path_abs(folder), existing)))
}

find_session_temps <- function(quarto_dir) {
  if (!dir_exists(quarto_dir)) {
    return(character(0))
  }
  temps <- dir_ls(
    quarto_dir,
    type = "directory",
    regexp = "quarto-session-temp"
  )

  return(temps)
}

quarto_is_running <- function() {
  status <- suppressWarnings(system2(
    "pgrep",
    c("-f", shQuote("[q]uarto.*(render|preview)")),
    stdout = FALSE,
    stderr = FALSE
  ))

  return(status == 0)
}

remove_empty_parents <- function(dirs, stop_at) {
  parents <- unique(path_dir(dirs))
  while (length(parents) > 0) {
    parents <- parents[parents != stop_at & dir_exists(parents)]
    is_empty <- vapply(
      parents,
      function(d) all(path_file(dir_ls(d, all = TRUE)) == ".DS_Store"),
      logical(1)
    )
    dir_delete(parents[is_empty])
    parents <- unique(path_dir(parents[is_empty]))
  }

  return(invisible(NULL))
}

dir_total_size <- function(dirs) {
  if (length(dirs) == 0) {
    return(as_fs_bytes(0))
  }
  sizes <- vapply(
    dirs,
    function(d) sum(dir_info(d, recurse = TRUE, type = "file")$size),
    numeric(1)
  )

  return(as_fs_bytes(sum(sizes)))
}

# Scan ------------------------------------------------------------------------

if (!file_exists("_quarto.yml") || !dir_exists(FREEZE_ROOT)) {
  cli_abort(
    "Run this script from the project root (where {.file _quarto.yml} is)."
  )
}

args <- commandArgs(trailingOnly = TRUE)
apply_changes <- "--apply" %in% args
archive_dir <- if ("--archive-to" %in% args) {
  args[match("--archive-to", args) + 1]
}
if (
  !is.null(archive_dir) && (is.na(archive_dir) || startsWith(archive_dir, "--"))
) {
  cli_abort("{.code --archive-to} needs a folder.")
}
if (
  !is.null(archive_dir) &&
    path_has_parent(path_real_or_abs(archive_dir), path_real(FREEZE_ROOT))
) {
  cli_abort("{.code --archive-to} must be outside {.path _freeze/}.")
}

orphans <- find_freeze_orphans(FREEZE_ROOT)
orphan_figures <- find_orphan_figures(FREEZE_ROOT)

# A renamed post's freeze may hold the only copy of its figures
holds_figures <- vapply(
  orphans,
  function(d) any(path_has_parent(orphan_figures, d)),
  logical(1)
)
if (is.null(archive_dir) && any(holds_figures)) {
  cli_alert_warning(
    "Keeping {sum(holds_figures)} orphaned freeze entr{?y/ies} with figures. Use {.code --archive-to <folder>} to archive the figures and delete the rest."
  )
  orphans <- orphans[!holds_figures]
}
temps <- find_session_temps(QUARTO_DIR)

skip_temps <- length(temps) > 0 && quarto_is_running()
if (skip_temps) {
  cli_alert_warning(
    "A quarto render or preview is running; leaving {.path {QUARTO_DIR}} alone."
  )
  temps <- character(0)
}

cli_h1("Orphaned freeze entries")
if (length(orphans) == 0) {
  cli_alert_success("None.")
} else {
  cli_ul(orphans)
  cli_text("{length(orphans)} entr{?y/ies}, {dir_total_size(orphans)}.")
}

cli_h1("Orphaned figures")
if (length(orphan_figures) == 0) {
  cli_alert_success("None.")
} else {
  cli_ul(orphan_figures)
  cli_text(
    "{length(orphan_figures)} figure{?s}, {sum(file_size(orphan_figures))}."
  )
}

cli_h1("Quarto session temp dirs")
cli_text("{length(temps)} dir{?s}, {dir_total_size(temps)}.")

# Delete ----------------------------------------------------------------------

if (!apply_changes) {
  cli_rule()
  cli_alert_info("Dry run. Re-run with {.code --apply} to delete.")
  quit(save = "no")
}

if (length(orphan_figures) > 0 && is.null(archive_dir)) {
  cli_alert_warning(
    "Kept {length(orphan_figures)} orphaned figure{?s}. Move {?it/them} with {.code --archive-to <folder>}."
  )
} else if (length(orphan_figures) > 0) {
  archive_figures(orphan_figures, archive_dir)
  cli_alert_success(
    "Moved {length(orphan_figures)} orphaned figure{?s} to {.path {archive_dir}}."
  )
}

dir_delete(orphans)
remove_empty_parents(orphans, stop_at = FREEZE_ROOT)
dir_delete(temps)

cli_rule()
cli_alert_success(
  "Removed {length(orphans)} freeze entr{?y/ies} and {length(temps)} temp dir{?s}."
)
cli_alert_info(
  "Review with {.code git status _freeze}; undo with {.code git restore _freeze}."
)
