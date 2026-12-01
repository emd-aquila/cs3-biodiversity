# Run from any working directory with: Rscript predicts_modeling/run_workflow.R
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_path <- if (length(script_arg)) sub("^--file=", "", script_arg[[1]]) else "run_workflow.R"
setwd(dirname(normalizePath(script_path, mustWork = TRUE)))

source(file.path("code", "00_libraries.R"))
source(file.path("code", "01_config.R"))
source(file.path("code", "02_helpers.R"))
source(file.path("code", "03_prepare_predicts.R"))
source(file.path("code", "04_fit_bii_models.R"))
if (!"--coefficients-only" %in% commandArgs(trailingOnly = TRUE)) {
  source(file.path("code", "05_project_luh2.R"))
}
