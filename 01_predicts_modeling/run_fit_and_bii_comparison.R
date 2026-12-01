# Reproduce fit diagnostics and three-method BII comparisons for 2015/2030.
# R_LIBS_USER="$PWD/predicts_modeling/.Rlib" Rscript predicts_modeling/run_fit_and_bii_comparison.R
args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
setwd(dirname(normalizePath(script)))
source("code/00_libraries.R")
source("code/01_config.R")
source("code/02_helpers.R")
setDTthreads(2)
analysis_dir <- file.path(output_dir, "07_fit_and_bii_comparison")
analysis_cache <- file.path(tmp_dir, "fit_and_bii_comparison")
dir.create(analysis_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(analysis_cache, recursive = TRUE, showWarnings = FALSE)
save_analysis <- function(x, name) fwrite(x, file.path(analysis_dir, paste0(name, ".csv")))
stage <- if(length(args)) args[1] else "all"
stopifnot(stage %in% c("all", "diagnostics", "projection", "figures"))
if(stage %in% c("all", "diagnostics")) source("code/fit_diagnostics.R")
if(stage %in% c("all", "projection")) source("code/compare_bii_methods.R")
if(stage %in% c("all", "figures")) source("code/fit_bii_figures.R")
if(stage %in% c("all", "projection")) source("code/check_fit_bii_comparison.R")
if(stage %in% c("all", "figures")) {
  report_status <- system2("python3",file.path(code_dir,"create_fit_bii_report.py"))
  if(report_status!=0L) stop("Report generation failed")
  explorer_status <- system2("python3",file.path(code_dir,"create_aez_fit_explorer.py"))
  if(explorer_status!=0L) stop("AEZ fit explorer generation failed")
}
writeLines(capture.output(sessionInfo()), file.path(analysis_dir, "session_info.txt"))
inputs <- c(model_bundle_path, prepared_site_path, composition_pairs_path,
  file.path(output_dir,"06_meeting_followup/selected_coefficients_5_vs_8.csv"),
  file.path(output_dir,"06_meeting_followup/candidate_response_inference.csv"),
  luh2_historical_path, luh2_future_path, luh2_static_path,
  file.path(code_dir,c("fit_diagnostics.R","compare_bii_methods.R","fit_bii_figures.R",
    "check_fit_bii_comparison.R","create_fit_bii_report.py","create_aez_fit_explorer.py")))
save_analysis(data.table(path=inputs, bytes=file.info(inputs)$size,
  modified=as.character(file.info(inputs)$mtime)), "input_manifest")
