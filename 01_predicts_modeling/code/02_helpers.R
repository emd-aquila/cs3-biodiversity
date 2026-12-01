assert_file <- function(path, label) {
  if (!file.exists(path)) stop("Missing ", label, ": ", path, call. = FALSE)
}

write_csv <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(as.data.frame(x), path, na = "")
  message("Wrote ", path)
  invisible(path)
}

clean_chr <- function(x) {
  result <- trimws(as.character(x))
  result[is.na(result) | !nzchar(result)] <- NA_character_
  result
}

first_nonmissing <- function(x) {
  x <- x[!is.na(x) & nzchar(as.character(x))]
  if (length(x)) as.character(x[[1]]) else NA_character_
}

normalise_land_use <- function(x) {
  x <- tolower(clean_chr(x))
  out <- rep(NA_character_, length(x))
  out[x == "primary vegetation"] <- "primary_other"
  out[grepl("secondary vegetation", x, fixed = TRUE)] <- "secondary"
  out[x == "plantation forest"] <- "plantation"
  out[x == "cropland"] <- "cropland"
  out[x == "pasture"] <- "pasture"
  out[x == "urban"] <- "urban"
  out
}

normalise_intensity <- function(x) {
  x <- tolower(clean_chr(x))
  out <- rep(NA_character_, length(x))
  out[x %in% c("minimal use", "minimal")] <- "minimal"
  out[x %in% c("light use", "light")] <- "light"
  out[x %in% c("intense use", "intense")] <- "intense"
  out
}

make_pressure_class <- function(land_use, intensity) {
  out <- land_use
  out[land_use == "primary_other" & intensity == "minimal"] <- reference_pressure_class
  out
}

make_taxon_group <- function(kingdom, taxon_class) {
  kingdom <- tolower(clean_chr(kingdom))
  taxon_class <- clean_chr(taxon_class)
  out <- rep(NA_character_, length(kingdom))
  out[kingdom == "plantae"] <- "Plants"
  out[kingdom == "animalia"] <- "Invertebrates"
  out[kingdom == "animalia" & taxon_class == "Mammalia"] <- "Mammals"
  out[kingdom == "animalia" & taxon_class == "Aves"] <- "Birds"
  out[kingdom == "animalia" & taxon_class == "Reptilia"] <- "Reptiles"
  out[kingdom == "animalia" & taxon_class == "Amphibia"] <- "Amphibians"
  out
}

adjusted_logit <- function(x) {
  x <- pmin(1, pmax(0, as.numeric(x)))
  qlogis((x + similarity_adjustment) / (1 + 2 * similarity_adjustment))
}

inverse_adjusted_logit <- function(x) {
  pmin(1, pmax(0, plogis(x) * (1 + 2 * similarity_adjustment) - similarity_adjustment))
}

haversine_km <- function(lon1, lat1, lon2, lat2) {
  r <- pi / 180
  lat1 <- lat1 * r; lat2 <- lat2 * r
  dlat <- lat2 - lat1; dlon <- (lon2 - lon1) * r
  a <- sin(dlat / 2)^2 + cos(lat1) * cos(lat2) * sin(dlon / 2)^2
  6371.0088 * 2 * atan2(sqrt(a), sqrt(pmax(0, 1 - a)))
}

# Match betapart::bray.part()$bray.bal and the tutorial's empty-site rules.
balanced_bray_similarity <- function(x, y) {
  total_x <- sum(x, na.rm = TRUE)
  total_y <- sum(y, na.rm = TRUE)
  smaller_total <- min(total_x, total_y)
  if (!is.finite(total_x + total_y) || max(total_x, total_y) <= 0) return(NA_real_)
  if (smaller_total <= 0) return(0)
  taxa <- union(names(x), names(y))
  x <- x[match(taxa, names(x))]; x[is.na(x)] <- 0
  y <- y[match(taxa, names(y))]; y[is.na(y)] <- 0
  sum(pmin(x, y)) / smaller_total
}

assign_site_aez <- function(site) {
  # The supplied AEZ mosaic has a small number of duplicated vertices that S2
  # rejects. GEOS intersects the same WGS84 polygons reliably for this lookup.
  sf::sf_use_s2(FALSE)
  aez <- sf::st_read(aez_shapefile_path, quiet = TRUE)[, "AEZ"]
  site[, aez_row_id__ := .I]
  points <- sf::st_as_sf(site, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
  # AEZ polygons are non-overlapping except on borders. Keep the first match
  # for a boundary point without invoking st_join(..., largest=TRUE), which
  # would need the unavailable lwgeom package for invalid polygon lengths.
  joined <- sf::st_join(points, aez, left = TRUE)
  lookup <- data.table::as.data.table(sf::st_drop_geometry(joined))[, .SD[1], by = aez_row_id__]
  site[, aez := lookup$AEZ[match(aez_row_id__, lookup$aez_row_id__)]]
  site[, aez_row_id__ := NULL]
  site <- merge(site, aez_groups, by = "aez", all.x = TRUE, sort = FALSE)
  site
}

eligible_taxa <- function(site) {
  coverage <- site[, .(n_sites = .N, n_eligible_studies = uniqueN(study_id)), by = taxon_group]
  coverage[, included := taxon_group %in% requested_taxon_groups]
  list(groups = coverage[included == TRUE, taxon_group], coverage = coverage)
}

make_support_table <- function(site, pairs, taxa) {
  grid <- CJ(aez = unique(aez_groups$aez), pressure_class = pressure_classes, taxon_group = taxa, unique = TRUE)
  grid <- merge(grid, aez_groups, by = "aez", all.x = TRUE)
  # The geographic support criterion is intentionally pooled across taxa: it
  # asks whether PREDICTS contains a same-study land-use comparison in an AEZ,
  # not whether every taxon independently clears an arbitrary count.
  # Keep all usable sites in the abundance model, as in the De Palma tutorial.
  # But only a study containing a primary-minimal reference and the target
  # class can count as direct evidence for an AEZ transition coefficient.
  site_for_support <- copy(site)
  site_for_support[, study_has_primary_minimal := any(pressure_class == reference_pressure_class), by = study_id]
  site_for_support <- site_for_support[study_has_primary_minimal == TRUE]
  abundance <- site_for_support[, .(abundance_n_studies = uniqueN(study_id), abundance_n_sites = .N),
                                by = .(aez, pressure_class)]
  composition <- pairs[, .(composition_n_studies = uniqueN(study_id), composition_n_pairs = .N),
                       by = .(aez, pressure_class)]
  group_abundance <- site_for_support[, .(group_abundance_n_studies = uniqueN(study_id), group_abundance_n_sites = .N),
                                      by = .(aez_group, pressure_class)]
  group_composition <- pairs[, .(group_composition_n_studies = uniqueN(study_id), group_composition_n_pairs = .N),
                               by = .(aez_group, pressure_class)]
  global_abundance <- site_for_support[, .(global_abundance_n_studies = uniqueN(study_id), global_abundance_n_sites = .N),
                                      by = pressure_class]
  global_composition <- pairs[, .(global_composition_n_studies = uniqueN(study_id), global_composition_n_pairs = .N),
                                 by = pressure_class]
  taxon_abundance <- site_for_support[, .(taxon_abundance_n_studies = uniqueN(study_id), taxon_abundance_n_sites = .N),
                                      by = .(aez, pressure_class, taxon_group)]
  taxon_composition <- pairs[, .(taxon_composition_n_studies = uniqueN(study_id), taxon_composition_n_pairs = .N),
                               by = .(aez, pressure_class, taxon_group)]
  out <- Reduce(function(x, y) merge(x, y, by = intersect(names(x), names(y)), all.x = TRUE, sort = FALSE),
                list(grid, abundance, composition, group_abundance, group_composition,
                     global_abundance, global_composition, taxon_abundance, taxon_composition))
  for (column in setdiff(names(out), c("aez", "aez_group", "pressure_class", "taxon_group"))) {
    set(out, which(is.na(out[[column]])), column, 0L)
  }
  out[, `:=`(
    abundance_direct_supported = abundance_n_studies >= minimum_studies_per_response,
    composition_direct_supported = composition_n_studies >= minimum_studies_per_response,
    abundance_group_supported = group_abundance_n_studies >= minimum_studies_per_response,
    composition_group_supported = group_composition_n_studies >= minimum_studies_per_response,
    abundance_global_supported = global_abundance_n_studies >= minimum_studies_per_response,
    composition_global_supported = global_composition_n_studies >= minimum_studies_per_response
  )]
  out[pressure_class == reference_pressure_class, `:=`(
    abundance_direct_supported = TRUE, composition_direct_supported = TRUE,
    abundance_group_supported = TRUE, composition_group_supported = TRUE,
    abundance_global_supported = TRUE, composition_global_supported = TRUE
  )]
  out
}

fit_lmer <- function(formula, data, label) {
  message("Fitting ", label, " (", nrow(data), " observations).")
  lme4::lmer(
    formula, data = data, REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa", optCtrl = list(maxfun = 200000),
      check.rankX = "message+drop.cols",
      check.conv.singular = "warning"
    )
  )
}

predict_component_grid <- function(model, component, geography_column, geography_values, taxa) {
  frame <- stats::model.frame(model)
  pressure_levels <- levels(frame$pressure_class)
  taxon_levels <- levels(frame$taxon_group)
  geography_levels <- levels(frame[[geography_column]])
  grid <- data.table::CJ(
    pressure_class = pressure_levels,
    geography = intersect(geography_values, geography_levels),
    taxon_group = intersect(taxa, taxon_levels),
    unique = TRUE
  )
  if (!nrow(grid)) return(data.table())
  names(grid)[names(grid) == "geography"] <- geography_column
  grid[, pressure_class := factor(pressure_class, levels = pressure_levels)]
  grid[, taxon_group := factor(taxon_group, levels = taxon_levels)]
  grid[, (geography_column) := factor(get(geography_column), levels = geography_levels)]
  # Random-effect identifiers are supplied only to satisfy predict(); re.form=NA
  # makes every fitted response a population-average fixed-effect prediction.
  for (column in c("study_id", "block_id", "target_site_id")) {
    if (column %in% names(frame)) grid[, (column) := as.character(frame[[column]][[1]])]
  }
  if ("log10_geographic_distance" %in% names(frame)) {
    grid[, log10_geographic_distance := log10(composition_distance_reference_km + 1)]
  }
  linear <- as.numeric(stats::predict(model, newdata = as.data.frame(grid), re.form = NA, allow.new.levels = TRUE))
  grid[, fitted_raw := if (component == "abundance") linear^2 else inverse_adjusted_logit(linear)]
  grid
}

predict_global_component_grid <- function(model, component, taxa) {
  frame <- stats::model.frame(model)
  pressure_levels <- levels(frame$pressure_class)
  taxon_levels <- levels(frame$taxon_group)
  grid <- data.table::CJ(
    pressure_class = pressure_levels,
    taxon_group = intersect(taxa, taxon_levels),
    unique = TRUE
  )
  grid[, pressure_class := factor(pressure_class, levels = pressure_levels)]
  grid[, taxon_group := factor(taxon_group, levels = taxon_levels)]
  # A harmless label lets the common normalisation helper operate by taxon.
  grid[, aez_group := "global"]
  for (column in c("study_id", "block_id", "target_site_id")) {
    if (column %in% names(frame)) grid[, (column) := as.character(frame[[column]][[1]])]
  }
  if ("log10_geographic_distance" %in% names(frame)) {
    grid[, log10_geographic_distance := log10(composition_distance_reference_km + 1)]
  }
  linear <- as.numeric(stats::predict(model, newdata = as.data.frame(grid), re.form = NA, allow.new.levels = TRUE))
  grid[, fitted_raw := if (component == "abundance") linear^2 else inverse_adjusted_logit(linear)]
  grid
}

normalise_predictions <- function(predictions, geography_column, component) {
  reference <- predictions[pressure_class == reference_pressure_class,
                           c(geography_column, "taxon_group", "fitted_raw"), with = FALSE]
  setnames(reference, "fitted_raw", "reference_raw")
  out <- merge(predictions, reference, by = c(geography_column, "taxon_group"), all.x = TRUE, sort = FALSE)
  setnames(out, "fitted_raw", paste0(component, "_raw"))
  out[, (paste0(component, "_relative")) := get(paste0(component, "_raw")) / reference_raw]
  out[pressure_class == reference_pressure_class, (paste0(component, "_relative")) := 1]
  out[, c("reference_raw") := NULL]
  out
}

coefficient_source <- function(support, direct, pooled, global, component) {
  direct_col <- paste0(component, "_direct_supported")
  group_col <- paste0(component, "_group_supported")
  global_col <- paste0(component, "_global_supported")
  value_col <- paste0(component, "_relative")
  direct <- copy(direct)[, .(aez, pressure_class, taxon_group, direct_value = get(value_col))]
  pooled <- copy(pooled)[, .(aez_group, pressure_class, taxon_group, pooled_value = get(value_col))]
  global <- copy(global)[, .(pressure_class, taxon_group, global_value = get(value_col))]
  result <- merge(support, direct, by = c("aez", "pressure_class", "taxon_group"), all.x = TRUE, sort = FALSE)
  result <- merge(result, pooled, by = c("aez_group", "pressure_class", "taxon_group"), all.x = TRUE, sort = FALSE)
  result <- merge(result, global, by = c("pressure_class", "taxon_group"), all.x = TRUE, sort = FALSE)
  result[, (paste0(component, "_estimate_scope")) := fifelse(
    get(direct_col), "aez", fifelse(get(group_col), "aez_group",
                                      fifelse(get(global_col), "global", "not_estimable"))
  )]
  result[, (paste0(component, "_relative")) := fifelse(
    get(direct_col), direct_value, fifelse(get(group_col), pooled_value,
                                            fifelse(get(global_col), global_value, NA_real_))
  )]
  result[, c("direct_value", "pooled_value", "global_value") := NULL]
  result
}

make_transition_table <- function(responses, component, value_column = paste0(component, "_relative")) {
  from <- responses[, .(aez, aez_group, taxon_group, from_pressure_class = pressure_class,
                        from_value = get(value_column))]
  to <- responses[, .(aez, aez_group, taxon_group, to_pressure_class = pressure_class,
                      to_value = get(value_column))]
  out <- merge(from, to, by = c("aez", "aez_group", "taxon_group"), allow.cartesian = TRUE)
  out[, `:=`(
    component = component,
    transition_multiplier = to_value / from_value,
    proportional_change = to_value / from_value - 1
  )]
  out[, c("from_value", "to_value") := NULL]
  out
}
