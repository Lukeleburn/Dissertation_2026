# Aktiviert den Dual-Export fuer ein Analyseskript.
# Funktioniert bei Ausfuehrung aus der Projektwurzel oder aus analysis/.

.figure_style_candidates <- c(
  file.path(getwd(), "analysis", "_figure_style.R"),
  file.path(getwd(), "_figure_style.R")
)
.figure_style_file <- .figure_style_candidates[file.exists(.figure_style_candidates)]
if (!length(.figure_style_file)) {
  stop("'_figure_style.R' wurde weder in analysis/ noch im Arbeitsverzeichnis gefunden.")
}

sys.source(.figure_style_file[[1]], envir = .GlobalEnv)
assign(
  "ggsave",
  get("ggsave_with_manuscript_copy", envir = .GlobalEnv),
  envir = .GlobalEnv
)
assign("write_csv", get("diss_write_csv", envir = .GlobalEnv), envir = .GlobalEnv)
assign("saveRDS", get("diss_saveRDS", envir = .GlobalEnv), envir = .GlobalEnv)
assign("writeLines", get("diss_writeLines", envir = .GlobalEnv), envir = .GlobalEnv)
assign("write.csv", get("diss_write.csv", envir = .GlobalEnv), envir = .GlobalEnv)
assign("unlink", get("diss_unlink", envir = .GlobalEnv), envir = .GlobalEnv)
assign("pdf", get("diss_pdf", envir = .GlobalEnv), envir = .GlobalEnv)

rm(.figure_style_candidates, .figure_style_file)
