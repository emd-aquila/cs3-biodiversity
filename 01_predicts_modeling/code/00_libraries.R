# Packages used by the PREDICTS-only BII workflow.
# lme4 is installed project-locally to keep this analysis reproducible on this
# machine; no system R library is modified.
project_library <- file.path(normalizePath(getwd(), mustWork = TRUE), ".Rlib")
if (dir.exists(project_library)) .libPaths(c(project_library, .libPaths()))

required_packages <- c("data.table", "dplyr", "readr", "sf", "terra", "lme4", "ggplot2", "tidyr", "scales")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Missing required R package(s): ", paste(missing_packages, collapse = ", "), call. = FALSE)
}

invisible(lapply(required_packages, library, character.only = TRUE))
available_cores <- suppressWarnings(parallel::detectCores(logical = TRUE))
if (!is.finite(available_cores) || available_cores < 2L) available_cores <- 2L
setDTthreads(as.integer(available_cores - 1L))
