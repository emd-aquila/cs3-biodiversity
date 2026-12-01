# =====================================================
# Configuration for the PREDICTS-only preparation stage
# =====================================================

stage_dir <- normalizePath(file.path(getwd(), ".."), winslash = "/", mustWork = TRUE)
workflow_dir <- normalizePath(file.path(stage_dir, ".."), winslash = "/", mustWork = TRUE)
pipeline_dir <- normalizePath(file.path(workflow_dir, ".."), winslash = "/", mustWork = TRUE)
project_dir <- normalizePath(file.path(pipeline_dir, ".."), winslash = "/", mustWork = TRUE)
biodiversity_data_dir <- file.path(project_dir, "00_biodiversity_data")

code_dir <- file.path(stage_dir, "code")
predicts_raw_dir <- file.path(biodiversity_data_dir, "predicts")
output_dir <- file.path(stage_dir, "output")
predicts_dir <- file.path(stage_dir, "predicts_info")
tmp_dir <- file.path(stage_dir, ".tmp")

for (dir_path in c(output_dir, predicts_dir, tmp_dir)) {
  dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
}

predicts_release_years <- c(2016, 2022)
predicts_raw_rds_path <- file.path(predicts_raw_dir, "predicts_database_raw.rds")
predicts_raw_aux_json_path <- paste0(predicts_raw_rds_path, ".aux.json")
predicts_metadata_raw_rds_path <- file.path(predicts_raw_dir, "predicts_site_summaries_raw.rds")
predicts_reference_2016_path <- file.path(predicts_raw_dir, "predicts_references_2016.csv")
predicts_reference_2022_path <- file.path(predicts_raw_dir, "predicts_references_2022.csv")

predicts_output_rds_path <- file.path(output_dir, "predicts_database.rds")
predicts_output_csv_path <- file.path(output_dir, "predicts_database.csv")
predicts_filtered_csv_path <- file.path(predicts_dir, "predicts_data.csv")
predicts_filtered_rds_path <- file.path(predicts_dir, "predicts_data.rds")
predicts_metadata_csv_path <- file.path(predicts_dir, "predicts_metadata.csv")
predicts_metadata_rds_path <- file.path(predicts_dir, "predicts_metadata.rds")
predicts_references_path <- file.path(predicts_dir, "predicts_references.csv")
predicts_references_rds_path <- file.path(predicts_dir, "predicts_references.rds")
predicts_reference_overlap_path <- file.path(tmp_dir, "predicts_reference_overlap_screen.csv")
predicts_summary_path <- file.path(tmp_dir, "predicts_download_summary.csv")
predicts_readme_path <- file.path(tmp_dir, "predicts_readme.md")

date_min <- as.Date("2000-01-01")
date_max <- as.Date("2024-12-31")

predicts_filtered_cols <- c(
  "Reference", "Study_number", "Site_name", "Site_number", "Source_ID", "SSBS",
  "Country", "Biome", "Predominant_land_use", "Use_intensity",
  "Years_since_fragmentation_or_conversion", "UN_subregion", "Hotspot",
  "Latitude", "Longitude", "Kingdom", "Phylum", "Class", "Order", "Family",
  "Genus", "Diversity_metric_unit", "Effort_corrected_measurement", "Measurement",
  "Sampling_effort", "Sampling_effort_unit", "Sample_date_resolution",
  "Sample_start_earliest", "Sample_end_latest", "Sample_midpoint"
)

integrated_database_cols <- c(
  "database", "sample_id", "site_id", "assemblage_id", "study_id",
  "source_id", "standard_source_id", "reference", "doi",
  "sample_year", "sample_start_date", "sample_end_date", "sample_midpoint",
  "latitude", "longitude", "taxon_name", "resolved_name", "Kingdom", "Phylum",
  "Class", "Order", "Family", "Genus", "Species", "measurement", "abundance",
  "effort_corrected_measurement", "sampling_effort", "sampling_effort_unit",
  "effort_standardized", "effort_standardization_method",
  "raw_sample_events_available", "sample_events_selected", "n_observation_rows",
  "rarefaction_seed", "biotime_grid_resolution"
)
