# Configuration for a PREDICTS-only, land-use-only BII workflow.
# Paths intentionally point to shared source data and to archived historical
# code/data; no EPPA or Demeter preparation is included here.

bii_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
repo_root <- normalizePath(file.path(bii_dir, ".."), winslash = "/", mustWork = TRUE)
code_dir <- file.path(bii_dir, "code")
input_dir <- file.path(bii_dir, "input")
tmp_dir <- Sys.getenv("PREDICTS_CACHE_DIR", file.path(bii_dir, "tmp", "balanced_bray_curtis"))
output_dir <- Sys.getenv("PREDICTS_OUTPUT_DIR", file.path(bii_dir, "output", "15_balanced_bray_curtis"))
for (path in c(input_dir, tmp_dir, output_dir)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

predicts_raw_path <- file.path(repo_root, "00_biodiversity_data", "predicts", "predicts_database_raw.rds")
aez_shapefile_path <- file.path(repo_root, "00_spatial_data", "aez", "AEZ_shp_file.shp")
country_shapefile_path <- file.path(repo_root, "00_spatial_data", "naturalearth_10m_countries", "ne_10m_admin_0_countries.shp")

# The historical BII implementation has been preserved rather than deleted.
archived_bii_dir <- file.path(repo_root, "archive", "bii_hansen")
luh2_historical_path <- file.path(archived_bii_dir, "input", "luh2", "raw", "luh2_v2h_states_850-2015.nc")
luh2_future_path <- file.path(archived_bii_dir, "input", "luh2", "raw", "luh2_v2f_ssp245_states_2015-2100.nc")
luh2_static_path <- file.path(archived_bii_dir, "input", "luh2", "raw", "luh2_v2h_static_quarterdeg.nc")
luh2_years <- c(2015L, 2030L)
luh2_2030_scenario <- "SSP2-4.5 (LUH2 v2f MESSAGE-GLOBIOM)"

reference_pressure_class <- "primary_minimal"
pressure_classes <- c(reference_pressure_class, "primary_other", "secondary", "plantation", "cropland", "pasture", "urban")
projection_pressure_classes <- c(reference_pressure_class, "secondary", "cropland", "pasture", "urban")

# GTAP Table 2 (Lee et al., 2005) numbers the six growing-period classes
# consecutively within each climate zone, starting with tropical AEZ1.
aez_groups <- data.table(
  aez = paste0("AEZ", 1:18),
  aez_group = rep(c("tropical", "temperate", "boreal"), each = 6L)
)

# These are modelling choices, not claims about the PREDICTS database. They
# are exported with every run so sensitivity analyses can alter them cleanly.
minimum_studies_per_response <- 8L
similarity_adjustment <- 0.001
composition_distance_reference_km <- 0
max_pairs_per_study <- Inf
random_seed <- 42L

# BII is calculated separately by eligible broad taxon and then averaged with
# equal taxon weights for the headline map/table. The taxon-specific outputs
# remain available; no implicit species- or observation-weighting is used.
requested_taxon_groups <- c("Mammals", "Birds", "Reptiles", "Amphibians", "Plants", "Invertebrates")
minimum_taxa_per_overall_tile <- 1L
# Map scaling only: retain the full 0–1 BII values in tables and GeoTIFFs, but
# display the observed 0.4–1 range to make spatial differences legible.
map_bii_lower <- 0.4
map_bii_upper <- 1.0

# Pipeline paths.
prepared_site_path <- file.path(tmp_dir, "predicts_sites_with_aez.rds")
prepared_composition_path <- file.path(tmp_dir, "predicts_composition.rds")
composition_pairs_path <- file.path(tmp_dir, "predicts_balanced_bray_pairs.rds")
model_bundle_path <- file.path(tmp_dir, "bii_predicts_model_bundle.rds")
selected_responses_path <- file.path(output_dir, "03_coefficients", "selected_response_coefficients.csv")
projection_dir <- file.path(output_dir, "04_luh2_projection")
