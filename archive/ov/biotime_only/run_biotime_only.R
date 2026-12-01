#!/usr/bin/env Rscript

script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
workflow_dir <- dirname(normalizePath(script_path))
run_stage <- function(path) {
  message("\n=====================================================")
  message("Running: ", path)
  message("=====================================================")
  status <- system2("Rscript", path)
  if (!identical(status, 0L)) {
    stop("Stage failed: ", path, call. = FALSE)
  }
}

run_stage(file.path(workflow_dir, "01_data_cleaning", "code", "run_data_cleaning.R"))
run_stage(file.path(workflow_dir, "02_deforestation_matching", "code", "run_deforestation_matching.R"))
run_stage(file.path(workflow_dir, "03_regression", "code", "run_regression.R"))
run_stage(file.path(workflow_dir, "04_visualization", "code", "run_visualization.R"))

message("BioTIME-only workflow complete.")
