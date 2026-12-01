# =====================================================
# Run the PREDICTS-only data preparation stage
# =====================================================

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
stage_dir <- if (length(file_arg) > 0) {
  dirname(normalizePath(sub("^--file=", "", file_arg[[1]])))
} else {
  normalizePath(getwd())
}
code_dir <- file.path(stage_dir, "code")

if (!dir.exists(code_dir)) {
  stop("PREDICTS preparation code directory not found: ", code_dir, call. = FALSE)
}

old_wd <- getwd()
on.exit(setwd(old_wd), add = TRUE)
setwd(code_dir)

source("00_libraries.R")
source("01_config.R")
source("02_helpers.R")
source("03_process_predicts.R")

message("PREDICTS-only data preparation complete.")
