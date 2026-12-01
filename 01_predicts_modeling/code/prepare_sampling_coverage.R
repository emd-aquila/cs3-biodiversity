# Reconstruct the manuscript's preprocessing population without refitting models.
# Run from the repository root: Rscript 01_predicts_modeling/code/prepare_sampling_coverage.R
suppressPackageStartupMessages({ library(data.table); library(sf) })
repo <- normalizePath(getwd(), mustWork = TRUE)
stopifnot(file.exists(file.path(repo, "01_predicts_modeling/code/02_helpers.R")))
source(file.path(repo, "01_predicts_modeling/code/02_helpers.R"))
out <- file.path(repo, "01_predicts_modeling/output/11_sampling_coverage")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
raw_path <- file.path(repo, "00_biodiversity_data/predicts/predicts_database_raw.rds")
aez_path <- file.path(repo, "00_spatial_data/aez/AEZ_shp_file.shp")
records <- as.data.table(readRDS(raw_path))
audit <- data.table(stage = "Combined extract", records = nrow(records), removed_records = 0L)
record_stage <- function(label, previous) {
  audit <<- rbind(audit, data.table(stage = label, records = nrow(records),
                                   removed_records = previous - nrow(records)))
}
n <- nrow(records)
records <- records[Diversity_metric_type == "Abundance"]
record_stage("Abundance only", n)
n <- nrow(records)
records <- records[!is.na(SS) & !is.na(SSB) & !is.na(SSBS) &
  is.finite(as.numeric(Longitude)) & is.finite(as.numeric(Latitude)) &
  is.finite(as.numeric(Measurement)) & is.finite(as.numeric(Effort_corrected_measurement))]
record_stage("Required identifiers and finite numeric fields", n)
n <- nrow(records)
records[, land_use := normalise_land_use(Predominant_land_use)]
records <- records[!is.na(land_use)]
record_stage("Six land use categories", n)
n <- nrow(records)
records[, taxon_group := make_taxon_group(Kingdom, Class)]
records <- records[!is.na(taxon_group)]
record_stage("Six taxonomic groups", n)

# SSBS is the composite Study-Block-Site identifier, not a unique coordinate.
sites <- records[, .(study_id = as.character(SS[1]), block_id = as.character(SSB[1]),
                     longitude = as.numeric(Longitude[1]), latitude = as.numeric(Latitude[1]),
                     samples = .N, taxon_group = taxon_group[1], land_use = land_use[1],
                     n_coordinates = uniqueN(paste(Longitude, Latitude)),
                     n_studies = uniqueN(SS)), by = .(site_id = as.character(SSBS))]
stopifnot(all(sites$n_coordinates == 1L), all(sites$n_studies == 1L))
sites[, c("n_coordinates", "n_studies") := NULL]
sf_use_s2(FALSE) # Match the analysis pipeline: GEOS on the supplied WGS84 mosaic.
polygons <- st_read(aez_path, quiet = TRUE)
points <- st_as_sf(sites, coords = c("longitude", "latitude"), crs = 4326)
hits <- suppressWarnings(st_intersects(points, polygons))
first_hit <- vapply(hits, function(x) if (length(x)) x[[1]] else NA_integer_, integer(1))
sites[, `:=`(aez = as.character(polygons$AEZ[first_hit]), n_polygon_matches = lengths(hits))]
fwrite(sites[is.na(aez)], file.path(out, "excluded_sites_without_aez.csv"))
excluded <- sites[is.na(aez), sum(samples)]
spatial_audit <- data.table(
  metric = c("candidate_sites", "excluded_sites_without_aez", "retained_sites",
             "excluded_records_without_aez", "retained_records", "retained_studies",
             "candidate_sites_with_multiple_polygon_matches"),
  value = c(nrow(sites), sites[is.na(aez), .N], sites[!is.na(aez), .N], excluded,
            sites[!is.na(aez), sum(samples)], sites[!is.na(aez), uniqueN(study_id)],
            sites[n_polygon_matches > 1L, .N]))
sites <- sites[!is.na(aez)]
audit <- rbind(audit, data.table(stage = "Sites intersecting an AEZ", records = sum(sites$samples),
                                 removed_records = excluded))
stopifnot(identical(audit$records, c(4318808L, 3671179L, 3671179L, 3664185L, 3576140L, 3500868L)),
          nrow(sites) == 29913L, sum(sites$samples) == 3500868L,
          uniqueN(sites$study_id) == 706L, sum(sites$samples <= 0L) == 0L)

# Independently compare every ID, AEZ and coordinate to the validated population.
validated_path <- file.path(repo, "01_predicts_modeling/tmp/preprocessing_aez_scaling_check/output/01_data/predicts_sites_with_aez.csv")
if (file.exists(validated_path)) {
validated <- fread(validated_path)
# Existing pipeline IDs concatenate SS and SSBS with '__'.
comparison <- merge(sites[, .(pipeline_id = paste(study_id, site_id, sep = "__"), aez,
                              longitude, latitude)],
                    validated[, .(pipeline_id = site_id, aez, longitude, latitude)],
                    by = "pipeline_id", all = TRUE, suffixes = c("_new", "_validated"))
stopifnot(nrow(comparison) == 29913L, !anyNA(comparison),
          all(comparison$aez_new == comparison$aez_validated),
          all(abs(comparison$longitude_new - comparison$longitude_validated) < 1e-9),
          all(abs(comparison$latitude_new - comparison$latitude_validated) < 1e-9))
message("Verified every site against the previously validated population.")
}

counts <- merge(data.table(aez = paste0("AEZ", 1:18)),
                sites[, .(sites = .N, samples = sum(samples)), by = aez], by = "aez", all.x = TRUE)
counts[is.na(sites), `:=`(sites = 0L, samples = 0L)]
counts[, aez_number := as.integer(sub("AEZ", "", aez))]
setorder(counts, aez_number)
counts[, aez_number := NULL]
counts[, `:=`(sites_percent = 100 * sites / sum(sites),
              samples_percent = 100 * samples / sum(samples))]
setorder(sites, site_id)
fwrite(sites, file.path(out, "retained_sites.csv"))
fwrite(counts, file.path(out, "aez_sample_site_counts.csv"))
fwrite(counts, file.path(out, "aez_sample_site_counts.tsv"), sep = "\t")
fwrite(audit, file.path(out, "filter_audit.csv"))
fwrite(spatial_audit, file.path(out, "spatial_audit.csv"))
fwrite(sites[, .(sites = .N, samples = sum(samples)), by = taxon_group],
       file.path(out, "taxon_count_audit.csv"))
provenance <- data.table(path = c(raw_path, aez_path, sub("shp$", "DBF", aez_path),
                                 sub("shp$", "SHX", aez_path), sub("shp$", "PRJ", aez_path)))
provenance[, md5 := unname(tools::md5sum(path))]
fwrite(provenance, file.path(out, "input_checksums.csv"))
capture.output(sessionInfo(), file = file.path(out, "R_session_info.txt"))
print(audit)
print(spatial_audit)
print(counts)
message("Verified all manuscript totals.")
