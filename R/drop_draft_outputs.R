# Drop Draft Outputs ----
#
# PURPOSE
#   Quarto post-render script (project.post-render in _quarto.yml). Under
#   the default draft-mode: gone, a draft renders as an empty stub, but
#   Quarto still copies its frozen figures (<stem>_files/) into the output.
#   This deletes those folders so unpublished figures never deploy.
#
#   Skips any output dir other than _site/, so the draft profile
#   (_site-draft/, R/preview-draft.sh) keeps its figures.

source("R/check_site.R")

out_dir <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_site")

if (path_file(out_dir) == "_site") {
  for (d in draft_output_dirs(out_dir)) {
    dir_delete(path(out_dir, d))
    cli_alert_info("Removed draft output {.path {path(out_dir, d)}}")
  }
}
