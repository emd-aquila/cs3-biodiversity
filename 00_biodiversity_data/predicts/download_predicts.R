# Run with Rscript from any directory. Uses the two NHM releases in the analysis.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
destination <- dirname(normalizePath(script))
if (!requireNamespace("predictsr", quietly = TRUE)) stop("Install the CRAN package predictsr.")
options(timeout = max(3600, getOption("timeout")))

fetch <- function(path, reader, expected_rows, required_columns, read_table, write_table) {
  valid <- function(table) {
    is.data.frame(table) && nrow(table) == expected_rows && all(required_columns %in% names(table))
  }
  if (file.exists(path) && tryCatch(valid(read_table(path)), error = function(e) FALSE)) {
    return(message("Verified ", path))
  }
  table <- reader(extract = c(2016, 2022))
  if (!valid(table)) {
    stop("NHM returned an incomplete or changed release for ", basename(path))
  }
  partial <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(partial))
  write_table(table, partial)
  if (!file.rename(partial, path)) stop("Could not install ", path)
  message("Wrote ", path)
}

fetch(file.path(destination, "predicts_database_raw.rds"), predictsr::GetPredictsData,
      4318808L, c("SSBS", "Measurement", "Effort_corrected_measurement"),
      readRDS, function(x, path) saveRDS(as.data.frame(x), path, compress = "gzip"))
fetch(file.path(destination, "predicts_site_summaries_raw.csv"), predictsr::GetSitelevelSummaries,
      35738L, c("SSBS", "Habitat_as_described", "Longitude", "Latitude"),
      utils::read.csv, function(x, path) utils::write.csv(x, path, row.names = FALSE, na = ""))
