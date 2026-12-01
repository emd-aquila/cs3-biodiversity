# Prepare PREDICTS abundance sites and same-study balanced-Bray comparison pairs.

assert_file(predicts_raw_path, "raw PREDICTS extract")
assert_file(aez_shapefile_path, "AEZ polygons")
message("Reading PREDICTS: ", predicts_raw_path)
raw <- data.table::as.data.table(readRDS(predicts_raw_path))

required_columns <- c(
  "Diversity_metric_type", "SS", "SSB", "SSBS", "Predominant_land_use", "Use_intensity",
  "Longitude", "Latitude", "Taxon_name_entered", "Measurement",
  "Effort_corrected_measurement", "Sampling_effort", "Kingdom", "Class"
)
missing_columns <- setdiff(required_columns, names(raw))
if (length(missing_columns)) stop("PREDICTS extract is missing: ", paste(missing_columns, collapse = ", "), call. = FALSE)

raw_abundance_records <- raw[Diversity_metric_type == "Abundance", .N]
raw_fungal_abundance_records <- raw[
  Diversity_metric_type == "Abundance" & tolower(clean_chr(Kingdom)) %in% "fungi", .N
]
excluded_fungal_abundance_records <- raw_fungal_abundance_records

records <- raw[
  Diversity_metric_type == "Abundance" &
    !(tolower(clean_chr(Kingdom)) %in% "fungi") &
    !is.na(SS) & !is.na(SSB) & !is.na(SSBS) &
    is.finite(as.numeric(Effort_corrected_measurement)) &
    is.finite(as.numeric(Measurement)) &
    is.finite(as.numeric(Longitude)) & is.finite(as.numeric(Latitude))
]
stopifnot(!any(tolower(clean_chr(records$Kingdom)) %in% "fungi"))
records[, `:=`(
  study_id = as.character(SS),
  block_id = paste(SS, SSB, sep = "__"),
  site_id = paste(SS, SSBS, sep = "__"),
  land_use = normalise_land_use(Predominant_land_use),
  intensity = normalise_intensity(Use_intensity),
  taxon_group = make_taxon_group(Kingdom, Class),
  species_id = clean_chr(Taxon_name_entered),
  longitude = as.numeric(Longitude), latitude = as.numeric(Latitude),
  sampling_effort = as.numeric(Sampling_effort),
  effort_corrected = as.numeric(Effort_corrected_measurement),
  raw_measurement = as.numeric(Measurement)
)]
records[, pressure_class := make_pressure_class(land_use, intensity)]
records <- records[!is.na(pressure_class) & !is.na(taxon_group) & !is.na(species_id)]
records[, assemblage_id := study_id]
sites_all <- records[, .(
  total_abundance = sum(effort_corrected, na.rm = TRUE),
  pressure_class = first_nonmissing(pressure_class),
  land_use = first_nonmissing(land_use), intensity = first_nonmissing(intensity),
  block_id = first_nonmissing(block_id), taxon_group = first_nonmissing(taxon_group),
  longitude = suppressWarnings(as.numeric(first_nonmissing(as.character(longitude)))),
  latitude = suppressWarnings(as.numeric(first_nonmissing(as.character(latitude)))),
  sampling_effort = suppressWarnings(as.numeric(first_nonmissing(as.character(sampling_effort))))
), by = .(study_id, site_id, assemblage_id)]
sites_all <- sites_all[is.finite(total_abundance) & total_abundance >= 0]

# Exclude sites outside the AEZ domain before calculating study maxima. A site
# that cannot enter the fitted abundance model must not set its study's scale.
sites <- assign_site_aez(copy(sites_all))
sites <- sites[!is.na(aez) & !is.na(aez_group)]
n_sites_after_aez_assignment <- nrow(sites)
n_records_after_aez_assignment <- records[site_id %in% sites$site_id, .N]
sites[, max_study_abundance := max(total_abundance), by = assemblage_id]
sites <- sites[max_study_abundance > 0]
sites[, `:=`(
  relative_abundance = total_abundance / max_study_abundance,
  sqrt_relative_abundance = sqrt(total_abundance / max_study_abundance)
)]

study_support <- sites[, .(
  n_sites = .N,
  n_land_use_classes = uniqueN(land_use),
  land_use_classes = paste(sort(unique(land_use)), collapse = ";"),
  n_pressure_classes = uniqueN(pressure_class),
  pressure_classes = paste(sort(unique(pressure_class)), collapse = ";"),
  has_primary_minimal = any(pressure_class == reference_pressure_class)
), by = study_id]
# Land-use contrast is a diagnostic and coefficient-support concept, not a
# reason to discard an otherwise valid abundance study. Use normalized
# Predominant_land_use here (not Use_intensity) for the diagnostic.
study_support[, `:=`(
  has_predominant_landuse_contrast = n_land_use_classes >= 2L,
  has_primary_minimal = as.logical(has_primary_minimal)
)]

# All usable abundance sites are retained for the abundance mixed model.
sites[, `:=`(
  pressure_class = factor(as.character(pressure_class), levels = pressure_classes),
  taxon_group = factor(as.character(taxon_group))
)]

# Composition uses raw abundance and requires equal sampling effort within a
# study, following the tutorial's guard against survey-effort artefacts.
composition <- records[site_id %in% sites$site_id,
                       .(raw_measurement = sum(raw_measurement, na.rm = TRUE)),
                       by = .(study_id, site_id, assemblage_id, species_id)]

build_pairs <- function(site, composition) {
  metadata <- copy(site)[is.finite(sampling_effort)]
  metadata[, n_sampling_efforts := uniqueN(sampling_effort), by = assemblage_id]
  metadata[, n_primary_minimal := sum(pressure_class == reference_pressure_class), by = assemblage_id]
  study_species <- composition[, .(n_species = uniqueN(species_id)), by = assemblage_id]
  metadata <- merge(metadata, study_species, by = "assemblage_id", all.x = TRUE, sort = FALSE)
  study_eligibility <- metadata[, .(
    n_sites = .N,
    n_sampling_efforts = first(n_sampling_efforts),
    n_primary_minimal = first(n_primary_minimal),
    n_species = first(n_species)
  ), by = .(study_id, assemblage_id)]
  study_eligibility[, eligible_for_composition :=
    n_sampling_efforts == 1L & n_primary_minimal > 0L & n_species > 1L]
  metadata <- metadata[assemblage_id %chin% study_eligibility[eligible_for_composition == TRUE, assemblage_id]]
  assemblages <- unique(metadata$assemblage_id)
  result <- vector("list", length(assemblages))
  set.seed(random_seed)

  for (i in seq_along(assemblages)) {
    assembly <- assemblages[[i]]
    meta <- metadata[assemblage_id == assembly]
    baselines <- meta[pressure_class == reference_pressure_class, site_id]
    index <- CJ(baseline_site_id = baselines, target_site_id = meta$site_id, unique = TRUE)
    index <- index[baseline_site_id != target_site_id]
    if (is.finite(max_pairs_per_study) && nrow(index) > max_pairs_per_study) {
      index <- index[sample(.N, max_pairs_per_study)]
    }
    if (!nrow(index)) next

    records_here <- composition[assemblage_id == assembly]
    abundances <- split(records_here$raw_measurement, records_here$site_id)
    species <- split(records_here$species_id, records_here$site_id)
    vectors <- Map(function(values, ids) stats::setNames(values, ids), abundances, species)
    index[, similarity := mapply(
      function(reference, target) balanced_bray_similarity(vectors[[reference]], vectors[[target]]),
      baseline_site_id, target_site_id
    )]
    index <- merge(index, meta[, .(
      target_site_id = site_id, aez, aez_group, pressure_class, taxon_group,
      target_longitude = longitude, target_latitude = latitude
    )], by = "target_site_id", all.x = TRUE, sort = FALSE)
    index <- merge(index, meta[, .(
      baseline_site_id = site_id, baseline_longitude = longitude, baseline_latitude = latitude
    )], by = "baseline_site_id", all.x = TRUE, sort = FALSE)
    index[, `:=`(
      study_id = meta$study_id[[1L]],
      geographic_distance_km = haversine_km(baseline_longitude, baseline_latitude, target_longitude, target_latitude)
    )]
    index[, log10_geographic_distance := log10(geographic_distance_km + 1)]
    result[[i]] <- index[is.finite(similarity) & is.finite(log10_geographic_distance),
                          .(study_id, baseline_site_id, target_site_id, aez, aez_group,
                            pressure_class, taxon_group, similarity, geographic_distance_km,
                            log10_geographic_distance)]
  }
  pairs <- rbindlist(result, fill = TRUE)
  if (!nrow(pairs)) stop("No valid balanced-Bray PREDICTS pairs were created.", call. = FALSE)
  pairs[, logit_similarity := adjusted_logit(similarity)]
  list(pairs = pairs, study_eligibility = study_eligibility)
}

message("Building same-study balanced-Bray compositional pairs.")
pair_result <- build_pairs(sites, composition)
pairs <- pair_result$pairs
composition_study_eligibility <- pair_result$study_eligibility

dir.create(file.path(output_dir, "01_data"), recursive = TRUE, showWarnings = FALSE)
write_csv(study_support, file.path(output_dir, "01_data", "study_landuse_contrast_eligibility.csv"))
write_csv(composition_study_eligibility, file.path(output_dir, "01_data", "study_composition_eligibility.csv"))
write_csv(sites[, .(study_id, site_id, pressure_class, taxon_group, aez, aez_group, longitude, latitude)],
          file.path(output_dir, "01_data", "predicts_sites_with_aez.csv"))
write_csv(data.table(
  metric = c("raw_records", "raw_abundance_records", "raw_fungal_abundance_records", "excluded_fungal_abundance_records",
             "records_after_bii_filters", "sites_before_aez_assignment",
             "studies_with_predominant_landuse_contrast", "sites_after_aez_assignment",
             "records_after_aez_assignment", "records_excluded_without_aez",
             "sites_after_abundance_standardization",
             "abundance_studies_after_aez_assignment", "composition_eligible_studies", "balanced_bray_pairs"),
  value = c(nrow(raw), raw_abundance_records, raw_fungal_abundance_records, excluded_fungal_abundance_records,
            nrow(records), nrow(sites_all),
            study_support[has_predominant_landuse_contrast == TRUE, .N], n_sites_after_aez_assignment,
            n_records_after_aez_assignment, nrow(records) - n_records_after_aez_assignment,
            nrow(sites),
            uniqueN(sites$study_id), uniqueN(pairs$study_id), nrow(pairs))
), file.path(output_dir, "01_data", "preparation_audit.csv"))

saveRDS(sites, prepared_site_path, compress = "gzip")
saveRDS(composition, prepared_composition_path, compress = "gzip")
saveRDS(pairs, composition_pairs_path, compress = "gzip")
message("Prepared ", nrow(sites), " sites and ", nrow(pairs), " compositional pairs.")
