# Download the raw PREDICTS and BioTIME data
#
#
# Output formats: change "yes" to "no" to skip writing that format.
SAVE_RDS <- "yes"
SAVE_CSV <- "yes"

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_dir <- if (length(file_arg)) {
  dirname(normalizePath(sub("^--file=", "", file_arg[[1]]), mustWork = TRUE))
} else {
  normalizePath(getwd(), mustWork = TRUE)
}

predicts_dir <- file.path(script_dir, "predicts")
biotime_dir <- file.path(script_dir, "biotime")
dir.create(predicts_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(biotime_dir, recursive = TRUE, showWarnings = FALSE)

options(timeout = max(3600, getOption("timeout", 60)))

parse_yes_no <- function(value, name) {
  value <- tolower(trimws(value))
  if (!value %in% c("yes", "no")) {
    stop(name, " must be either 'yes' or 'no'.", call. = FALSE)
  }
  identical(value, "yes")
}

save_rds <- parse_yes_no(SAVE_RDS, "SAVE_RDS")
save_csv <- parse_yes_no(SAVE_CSV, "SAVE_CSV")
if (!save_rds && !save_csv) {
  stop("Set at least one of SAVE_RDS or SAVE_CSV to 'yes'.", call. = FALSE)
}

download_one <- function(url, destination) {
  if (file.exists(destination) && file.size(destination) > 0) {
    message("Already present: ", destination)
    return(invisible(destination))
  }

  partial <- paste0(destination, ".part")
  if (file.exists(partial)) unlink(partial)
  on.exit(if (file.exists(partial)) unlink(partial), add = TRUE)

  message("Downloading: ", basename(destination))
  utils::download.file(url, partial, mode = "wb", quiet = FALSE)
  if (!file.exists(partial) || file.size(partial) == 0) {
    stop("Download was empty: ", url, call. = FALSE)
  }
  if (!file.rename(partial, destination)) {
    stop("Could not move completed download to: ", destination, call. = FALSE)
  }
  message("Wrote: ", destination)
  invisible(destination)
}

assert_tabular <- function(x, label) {
  if (!is.data.frame(x) || nrow(x) == 0 || ncol(x) == 0) {
    stop(label, " is empty or is not a tabular data set.", call. = FALSE)
  }
}

write_rds <- function(x, destination) {
  partial <- paste0(destination, ".part")
  if (file.exists(partial)) unlink(partial)
  on.exit(if (file.exists(partial)) unlink(partial), add = TRUE)

  saveRDS(as.data.frame(x), partial, compress = "gzip")
  if (!file.rename(partial, destination)) {
    stop("Could not move completed RDS to: ", destination, call. = FALSE)
  }
  message("Wrote: ", destination)
  invisible(destination)
}

write_csv <- function(x, destination) {
  partial <- paste0(destination, ".part")
  if (file.exists(partial)) unlink(partial)
  on.exit(if (file.exists(partial)) unlink(partial), add = TRUE)

  utils::write.csv(x, partial, row.names = FALSE, na = "")
  if (!file.rename(partial, destination)) {
    stop("Could not move completed CSV to: ", destination, call. = FALSE)
  }
  message("Wrote: ", destination)
  invisible(destination)
}

download_rds <- function(url, label) {
  temporary_file <- tempfile(pattern = "biodiversity-download-", fileext = ".rds")
  on.exit(if (file.exists(temporary_file)) unlink(temporary_file), add = TRUE)
  download_one(url, temporary_file)

  x <- readRDS(temporary_file)
  assert_tabular(x, label)
  x
}

read_csv_table <- function(path, label) {
  x <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    fileEncoding = "UTF-8"
  )
  assert_tabular(x, label)
  x
}

requested_outputs_present <- function(rds_path, csv_path) {
  (!save_rds || (file.exists(rds_path) && file.size(rds_path) > 0)) &&
    (!save_csv || (file.exists(csv_path) && file.size(csv_path) > 0))
}

write_requested_outputs <- function(x, rds_path, csv_path, label) {
  assert_tabular(x, label)
  if (save_rds && (!file.exists(rds_path) || file.size(rds_path) == 0)) {
    write_rds(x, rds_path)
  }
  if (save_csv && (!file.exists(csv_path) || file.size(csv_path) == 0)) {
    write_csv(x, csv_path)
  }
  invisible(NULL)
}

load_existing_output <- function(rds_path, csv_path, label) {
  if (file.exists(rds_path) && file.size(rds_path) > 0) {
    x <- readRDS(rds_path)
    assert_tabular(x, label)
    return(x)
  }
  if (file.exists(csv_path) && file.size(csv_path) > 0) {
    return(read_csv_table(csv_path, label))
  }
  NULL
}

combine_releases <- function(release_2016, release_2022, rds_path, csv_path, label) {
  if (requested_outputs_present(rds_path, csv_path)) {
    message("Requested ", label, " outputs are already present.")
    return(invisible(NULL))
  }

  combined <- load_existing_output(rds_path, csv_path, paste0("combined ", label))
  if (is.null(combined)) {
    first <- download_rds(release_2016, paste0(label, " (2016 release)"))
    second <- download_rds(release_2022, paste0(label, " (2022 release)"))
    columns <- unique(c(names(first), names(second)))
    first_missing <- setdiff(columns, names(first))
    second_missing <- setdiff(columns, names(second))
    for (column in first_missing) first[[column]] <- NA
    for (column in second_missing) second[[column]] <- NA
    combined <- rbind(first[, columns, drop = FALSE], second[, columns, drop = FALSE])
  }

  write_requested_outputs(combined, rds_path, csv_path, paste0("combined ", label))
}

download_csv_outputs <- function(url, rds_path, csv_path, label) {
  if (requested_outputs_present(rds_path, csv_path)) {
    message("Requested ", label, " outputs are already present.")
    return(invisible(NULL))
  }

  x <- load_existing_output(rds_path, csv_path, label)
  if (is.null(x)) {
    source_csv <- if (save_csv) csv_path else tempfile(pattern = "biodiversity-download-", fileext = ".csv")
    cleanup_source <- !save_csv
    if (cleanup_source) on.exit(if (file.exists(source_csv)) unlink(source_csv), add = TRUE)
    download_one(url, source_csv)
    x <- read_csv_table(source_csv, label)
  }
  write_requested_outputs(x, rds_path, csv_path, label)
}

download_rds_outputs <- function(url, rds_path, csv_path, label) {
  if (requested_outputs_present(rds_path, csv_path)) {
    message("Requested ", label, " outputs are already present.")
    return(invisible(NULL))
  }

  x <- load_existing_output(rds_path, csv_path, label)
  if (is.null(x)) {
    source_rds <- if (save_rds) rds_path else tempfile(pattern = "biodiversity-download-", fileext = ".rds")
    cleanup_source <- !save_rds
    if (cleanup_source) on.exit(if (file.exists(source_rds)) unlink(source_rds), add = TRUE)
    download_one(url, source_rds)
    x <- readRDS(source_rds)
  }
  write_requested_outputs(x, rds_path, csv_path, label)
}

# PREDICTS releases published by the Natural History Museum, London. The 2022
# release is an addition to (rather than a replacement for) the 2016 release.
predicts_database_urls <- c(
  `2016` = "https://data.nhm.ac.uk/dataset/4e3a9108-3e25-43d8-9f58-31b40fe438d6/resource/6fa1dedf-c546-41e0-a470-17c4863686b8/download/diversity.rds",
  `2022` = "https://data.nhm.ac.uk/dataset/d2bf57f3-ea67-469d-afd4-0b6416be9af2/resource/5b91276b-9051-4f48-9a5b-b3106730e4ae/download/database2ndrelease.rds"
)
predicts_site_summary_urls <- c(
  `2016` = "https://data.nhm.ac.uk/dataset/4e3a9108-3e25-43d8-9f58-31b40fe438d6/resource/12f66228-4e23-4f0d-8435-18467e283512/download/site.rds",
  `2022` = "https://data.nhm.ac.uk/dataset/d2bf57f3-ea67-469d-afd4-0b6416be9af2/resource/83e40a70-bf91-4d85-b8af-adff624baab1/download/sites.rds"
)
predicts_reference_urls <- c(
  predicts_references_2016.csv = "https://data.nhm.ac.uk/dataset/4e3a9108-3e25-43d8-9f58-31b40fe438d6/resource/0fa5adcc-0bd7-4d4c-a367-364043bb840a/download/reference.csv",
  predicts_references_2022.csv = "https://data.nhm.ac.uk/dataset/d2bf57f3-ea67-469d-afd4-0b6416be9af2/resource/01202b78-0c52-4beb-82ab-8486746e958a/download/references.csv"
)

# BioTIME 2.0 files published on Zenodo. The observation table is distributed
# as RDS; its metadata and study-reference tables are distributed as CSV.
biotime_data_url <- "https://zenodo.org/records/15222193/files/biotime_v2_query_15April25.rds?download=1"
biotime_metadata_url <- "https://zenodo.org/records/15222193/files/biotime_v2_metadata_15April25.csv?download=1"
biotime_references_url <- "https://zenodo.org/records/15222193/files/references_biotime_v2_15April25.csv?download=1"

message("Downloading PREDICTS files to: ", predicts_dir)
combine_releases(
  predicts_database_urls[["2016"]],
  predicts_database_urls[["2022"]],
  file.path(predicts_dir, "predicts_database_raw.rds"),
  file.path(predicts_dir, "predicts_database_raw.csv"),
  "PREDICTS database"
)
combine_releases(
  predicts_site_summary_urls[["2016"]],
  predicts_site_summary_urls[["2022"]],
  file.path(predicts_dir, "predicts_site_summaries_raw.rds"),
  file.path(predicts_dir, "predicts_site_summaries_raw.csv"),
  "PREDICTS site summaries"
)
for (filename in names(predicts_reference_urls)) {
  csv_path <- file.path(predicts_dir, filename)
  rds_path <- sub("\\.csv$", ".rds", csv_path)
  download_csv_outputs(predicts_reference_urls[[filename]], rds_path, csv_path, paste0("PREDICTS ", filename))
}

message("Downloading BioTIME files to: ", biotime_dir)
download_rds_outputs(
  biotime_data_url,
  file.path(biotime_dir, "biotime_data_raw.rds"),
  file.path(biotime_dir, "biotime_data_raw.csv"),
  "BioTIME observations"
)
download_csv_outputs(
  biotime_metadata_url,
  file.path(biotime_dir, "biotime_metadata_raw.rds"),
  file.path(biotime_dir, "biotime_metadata_raw.csv"),
  "BioTIME metadata"
)
download_csv_outputs(
  biotime_references_url,
  file.path(biotime_dir, "biotime_references_raw.rds"),
  file.path(biotime_dir, "biotime_references_raw.csv"),
  "BioTIME references"
)

message("\nDownload complete. Files written:")
output_paths <- c(
  if (save_rds) file.path(predicts_dir, "predicts_database_raw.rds"),
  if (save_csv) file.path(predicts_dir, "predicts_database_raw.csv"),
  if (save_rds) file.path(predicts_dir, "predicts_site_summaries_raw.rds"),
  if (save_csv) file.path(predicts_dir, "predicts_site_summaries_raw.csv"),
  if (save_rds) file.path(predicts_dir, sub("\\.csv$", ".rds", names(predicts_reference_urls))),
  if (save_csv) file.path(predicts_dir, names(predicts_reference_urls)),
  if (save_rds) file.path(biotime_dir, "biotime_data_raw.rds"),
  if (save_csv) file.path(biotime_dir, "biotime_data_raw.csv"),
  if (save_rds) file.path(biotime_dir, "biotime_metadata_raw.rds"),
  if (save_csv) file.path(biotime_dir, "biotime_metadata_raw.csv"),
  if (save_rds) file.path(biotime_dir, "biotime_references_raw.rds"),
  if (save_csv) file.path(biotime_dir, "biotime_references_raw.csv")
)
for (path in output_paths) {
  message("  ", path)
}
