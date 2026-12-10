# Regenerate the code-based tables and figures of Pelz, Chindarkar & Urpelainen
# (2021), World Development 137, 105204.
# Usage, from the repository root:  Rscript run_all.R
# Runtime about 17 minutes (most of it the probit marginal effects at the end).
#
# Steps:
#   0. Code/00_download_inputs.R          household data from Dataverse (AHFINM v2.1)
#   1. Code/01_run_analysis.R             all tables and Figs. 2 to 8 (sources Code/analysis/)
#   2. Code/02_make_fig1_nsso.R           Fig. 1
#   3. Code/03_make_updated_figs4to7.R    Figs. 4 to 7, as published and with clustered SEs
#
# The deposited analysis code is unchanged apart from file paths and header comments. 01_run_analysis.R
# is run expression by expression (following each source() into the sub-script)
# because the energy cost burden panel of Fig. 8 refers to a column, fuel_cost,
# that no script creates: in a plain run that error stops everything after it.
# Those two expressions in Code/analysis/descriptive_figures.R are skipped with a
# message; any other error stops the run.

if (!nzchar(Sys.getenv("RENV_PROJECT"))) {
  stop("renv is not active: run from the repository root so .Rprofile loads renv, ",
       "after renv::restore() (see README.md).")
}
cat("R:", R.version.string, "\n")
dir.create(here::here("Data", "processed", "unused"), showWarnings = FALSE, recursive = TRUE)
# fixest::esttex can append to an existing file, so start from empty output folders.
for (f in c(list.files(here::here("Manuscript"), recursive = TRUE, full.names = TRUE),
            list.files(here::here("Data", "processed", "unused"), full.names = TRUE))) file.remove(f)

# 0. Data
source(here::here("Code", "00_download_inputs.R"))

# 1. Main analysis
known_failure <- function(path, msg) {
  basename(path) == "descriptive_figures.R" && grepl("fuel_cost|energy_costs", msg)
}
skipped <- character()
run_file <- function(path) {
  cat("\n== ", sub(paste0(here::here(), "/"), "", path, fixed = TRUE), "\n", sep = "")
  exprs <- parse(path, keep.source = TRUE)
  srcs <- attr(exprs, "srcref")
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    if (is.call(e) && identical(e[[1]], as.name("source"))) {
      run_file(eval(e[[2]], envir = globalenv()))
      next
    }
    msg <- tryCatch({
      v <- withVisible(eval(e, envir = globalenv()))
      if (v$visible && inherits(v$value, "ggplot")) print(v$value)
      NULL
    }, error = function(err) conditionMessage(err))
    if (!is.null(msg)) {
      where <- sprintf("%s:%d", basename(path), srcs[[i]][1])
      if (!known_failure(path, msg)) stop(where, ": ", msg)
      skipped <<- c(skipped, where)
      cat("skipped (Fig. 8 left, fuel_cost is not defined):", where, "\n")
    }
  }
}
# Plots printed without saving go to Data/processed/rplots_device.pdf.
pdf(here::here("Data", "processed", "rplots_device.pdf"), width = 8, height = 6)
t0 <- Sys.time()
run_file(here::here("Code", "01_run_analysis.R"))
dev.off()
cat("elapsed:", format(Sys.time() - t0), "\n")
# The failed panel leaves ggsave() to save the previous plot under the energy
# burden file name; remove it so no wrong figure stands in for Fig. 8 left.
if (length(skipped)) unlink(here::here("Manuscript", "Figures", "fig8a_energy_burden.png"))

# Workspace for step 3 and Code/checks/ (Data/processed/ is not tracked)
save.image(file = here::here("Data", "processed", "workspace.RData"))

# 2. Fig. 1 and 3. updated Figs. 4 to 7, each in its own R process
rscript <- file.path(R.home("bin"), "Rscript")
for (s in c("Code/02_make_fig1_nsso.R", "Code/03_make_updated_figs4to7.R")) {
  cat("\n== ", s, "\n", sep = "")
  # pdf(NULL): plots printed without saving are discarded instead of written to Rplots.pdf
  status <- system2(rscript, c("-e", shQuote(sprintf("pdf(NULL); source('%s')", here::here(s)))))
  if (status != 0) stop(s, " failed (exit ", status, ")")
}
