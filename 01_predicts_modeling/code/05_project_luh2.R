# Project selected PREDICTS response coefficients onto LUH2 state fractions.
# This script deliberately has no EPPA/Demeter input adapter. LUH2 is used only
# as the reproducible 2015/2030 demonstration requested for this workflow.

assert_file(selected_responses_path, "selected BII response coefficients")
assert_file(luh2_historical_path, "LUH2 historical states")
assert_file(luh2_future_path, "LUH2 SSP2-4.5 states")
assert_file(luh2_static_path, "LUH2 static grid")
responses <- data.table::as.data.table(readr::read_csv(selected_responses_path, show_col_types = FALSE))
taxa <- sort(unique(responses[coefficient_status != "not_estimable", taxon_group]))
if (!length(taxa)) stop("No estimable taxon response coefficients are available for projection.", call. = FALSE)
dir.create(projection_dir, recursive = TRUE, showWarnings = FALSE)

luh2_layer <- function(path, variable, year, start_year) {
  dataset <- terra::sds(path)
  layer_index <- as.integer(year - start_year + 1L)
  raster <- dataset[[variable]]
  if (layer_index < 1L || layer_index > terra::nlyr(raster)) {
    stop("LUH2 year ", year, " is absent from ", basename(path), call. = FALSE)
  }
  raster[[layer_index]]
}

read_luh2_fractions <- function(year) {
  source_path <- if (year <= 2015L) luh2_historical_path else luh2_future_path
  source_start <- if (year <= 2015L) 850L else 2015L
  layer <- function(variable) luh2_layer(source_path, variable, year, source_start)
  fractions <- c(
    layer("primf") + layer("primn"),
    layer("secdf") + layer("secdn"),
    layer("c3ann") + layer("c4ann") + layer("c3per") + layer("c4per") + layer("c3nfx"),
    layer("pastr") + layer("range"),
    layer("urban")
  )
  names(fractions) <- projection_pressure_classes
  total <- terra::app(fractions, fun = sum, na.rm = TRUE)
  # State variables are shares of the whole grid cell. Convert to fractions of
  # terrestrial managed/vegetated area before applying a response function.
  normalized <- do.call(c, lapply(seq_along(projection_pressure_classes), function(i) {
    terra::ifel(total > 0, fractions[[i]] / total, NA)
  }))
  names(normalized) <- projection_pressure_classes
  list(fractions = normalized, land_fraction = total)
}

make_context_rasters <- function(template) {
  context_dir <- file.path(tmp_dir, "luh2_context")
  dir.create(context_dir, recursive = TRUE, showWarnings = FALSE)
  aez_path <- file.path(context_dir, "aez_code.tif")
  continent_path <- file.path(context_dir, "continent_code.tif")
  if (!file.exists(aez_path)) {
    message("Rasterizing AEZ polygons to the LUH2 grid.")
    aez_vector <- terra::vect(aez_shapefile_path)
    aez_vector$aez_code <- match(as.character(aez_vector$AEZ), aez_groups$aez)
    aez_raster <- terra::rasterize(aez_vector, template, field = "aez_code", background = NA, touches = TRUE)
    terra::writeRaster(aez_raster, aez_path, overwrite = TRUE, datatype = "INT1U")
  }
  if (!file.exists(continent_path)) {
    message("Rasterizing continent boundaries to the LUH2 grid.")
    countries <- terra::vect(country_shapefile_path)
    continent_levels <- sort(unique(as.character(countries$CONTINENT)))
    countries$continent_code <- match(as.character(countries$CONTINENT), continent_levels)
    continent_raster <- terra::rasterize(countries, template, field = "continent_code", background = NA, touches = TRUE)
    terra::writeRaster(continent_raster, continent_path, overwrite = TRUE, datatype = "INT1U")
    write_csv(data.table(continent_code = seq_along(continent_levels), continent = continent_levels),
              file.path(context_dir, "continent_lookup.csv"))
  }
  list(
    aez = terra::rast(aez_path), continent = terra::rast(continent_path),
    continent_lookup = data.table::as.data.table(readr::read_csv(file.path(context_dir, "continent_lookup.csv"), show_col_types = FALSE))
  )
}

coefficient_raster <- function(aez_raster, taxon, class_value, component) {
  component_column <- paste0(component, "_relative")
  values_by_aez <- responses[
    taxon_group == taxon & pressure_class == class_value,
    .(aez, value = get(component_column))
  ]
  if (component == "composition") values_by_aez[, value := pmin(value, 1)]
  values_by_aez <- merge(aez_groups[, .(aez)], values_by_aez, by = "aez", all.x = TRUE, sort = FALSE)
  terra::subst(aez_raster, from = seq_len(nrow(aez_groups)), to = values_by_aez$value, others = NA)
}

project_component <- function(fractions, aez_raster, taxon, component) {
  terms <- vector("list", length(projection_pressure_classes))
  unsupported <- vector("list", length(projection_pressure_classes))
  for (i in seq_along(projection_pressure_classes)) {
    land_use <- projection_pressure_classes[[i]]
    coefficient <- coefficient_raster(aez_raster, taxon, land_use, component)
    fraction <- fractions[[land_use]]
    unsupported[[i]] <- terra::ifel(fraction > 1e-12 & is.na(coefficient), 1, 0)
    # A zero LUH2 fraction does not require an estimate of that land-use class.
    terms[[i]] <- terra::ifel(fraction > 1e-12, fraction * coefficient, 0)
  }
  sum_terms <- terra::app(do.call(c, terms), fun = sum, na.rm = TRUE)
  has_unsupported <- terra::app(do.call(c, unsupported), fun = sum, na.rm = TRUE) > 0
  terra::ifel(has_unsupported, NA, sum_terms)
}

project_taxon <- function(fractions, aez_raster, taxon) {
  abundance <- project_component(fractions, aez_raster, taxon, "abundance")
  composition <- project_component(fractions, aez_raster, taxon, "composition")
  list(abundance = abundance, composition = composition, bii = abundance * composition)
}

mean_raster <- function(rasters, minimum_n = 1L) {
  stack <- do.call(c, unname(rasters))
  n <- terra::app(stack, fun = function(x) sum(is.finite(x)))
  mean_value <- terra::app(stack, fun = function(x) mean(x, na.rm = TRUE))
  list(value = terra::ifel(n >= minimum_n, mean_value, NA), n = n)
}

summarise_projection <- function(year, taxon, rasters, weights, aez_raster, continent_raster, continent_lookup) {
  values <- terra::values(c(rasters$bii, rasters$abundance, rasters$composition,
                            weights, aez_raster, continent_raster), mat = TRUE)
  colnames(values) <- c("bii", "abundance", "composition", "area_km2", "aez_code", "continent_code")
  table <- data.table::as.data.table(values)
  table <- table[is.finite(area_km2) & area_km2 > 0 & is.finite(aez_code)]
  potential_area <- sum(table$area_km2)
  valid <- table[is.finite(bii)]
  aggregate_one <- function(x, label) {
    area <- sum(x$area_km2)
    data.table(
      year = year, taxon_group = taxon, aggregation = label,
      land_area_km2 = area,
      modelled_area_coverage = if (potential_area > 0) area / potential_area else NA_real_,
      relative_abundance = if (area > 0) weighted.mean(x$abundance, x$area_km2) else NA_real_,
      compositional_similarity = if (area > 0) weighted.mean(x$composition, x$area_km2) else NA_real_,
      bii_unbounded = if (area > 0) weighted.mean(x$bii, x$area_km2) else NA_real_,
      bii_capped_0_1 = if (area > 0) weighted.mean(pmin(1, pmax(0, x$bii)), x$area_km2) else NA_real_,
      n_luh2_cells = nrow(x)
    )
  }
  global <- aggregate_one(valid, "Global")
  continent <- valid[is.finite(continent_code)]
  continent <- merge(continent, continent_lookup, by = "continent_code", all.x = TRUE, sort = FALSE)
  regional <- continent[, aggregate_one(.SD, first(continent)), by = continent]
  regional[, continent := NULL]
  rbindlist(list(global, regional), fill = TRUE)
}

colour_map <- grDevices::colorRampPalette(c("#b2182b", "#ef8a62", "#fee08b", "#d9ef8b", "#1a9850"))(100)
plot_bii_map <- function(raster, path, title, countries) {
  grDevices::png(path, width = 1800, height = 900, res = 160)
  terra::plot(terra::clamp(raster, lower = map_bii_lower, upper = map_bii_upper, values = TRUE), col = colour_map,
              range = c(map_bii_lower, map_bii_upper), main = title, axes = FALSE,
              plg = list(title = paste0("BII (display ", map_bii_lower, "–", map_bii_upper, ")")))
  terra::lines(countries, col = grDevices::adjustcolor("grey20", alpha.f = 0.45), lwd = 0.25)
  grDevices::dev.off()
}

first_year <- luh2_years[[1]]
template <- read_luh2_fractions(first_year)$fractions[[1]]
context <- make_context_rasters(template)
cell_area <- terra::sds(luh2_static_path)[["carea"]]
countries_vector <- terra::vect(country_shapefile_path)
all_summaries <- list()
overall_by_year <- list()

for (year in luh2_years) {
  message("Projecting LUH2 year ", year, ".")
  luh2 <- read_luh2_fractions(year)
  # LUH2 cell area is in km²; the land fraction makes regional/global results
  # area-weighted without treating ocean/water portions as land.
  weights <- cell_area * luh2$land_fraction
  taxon_results <- lapply(taxa, function(taxon) project_taxon(luh2$fractions, context$aez, taxon))
  names(taxon_results) <- taxa
  for (taxon in taxa) {
    all_summaries[[length(all_summaries) + 1L]] <- summarise_projection(
      year, taxon, taxon_results[[taxon]], weights, context$aez, context$continent, context$continent_lookup
    )
  }
  # The headline BII is the equal-weight mean of taxon-specific BII values,
  # not the product of separately averaged components.
  overall_abundance <- mean_raster(lapply(taxon_results, `[[`, "abundance"), minimum_taxa_per_overall_tile)
  overall_composition <- mean_raster(lapply(taxon_results, `[[`, "composition"), minimum_taxa_per_overall_tile)
  overall_bii <- mean_raster(lapply(taxon_results, `[[`, "bii"), minimum_taxa_per_overall_tile)
  overall <- list(abundance = overall_abundance$value, composition = overall_composition$value, bii = overall_bii$value)
  all_summaries[[length(all_summaries) + 1L]] <- summarise_projection(
    year, "Overall_equal_taxa", overall, weights, context$aez, context$continent, context$continent_lookup
  )
  all_summaries[[length(all_summaries) + 1L]] <- {
    n_values <- terra::values(overall_bii$n, mat = FALSE)
    weight_values <- terra::values(weights, mat = FALSE)
    data.table(
      year = year, taxon_group = "Overall_equal_taxa", aggregation = "Taxon-coverage diagnostic",
      land_area_km2 = sum(weight_values[is.finite(weight_values) & n_values >= minimum_taxa_per_overall_tile]),
      modelled_area_coverage = NA_real_, relative_abundance = NA_real_, compositional_similarity = NA_real_,
      bii_unbounded = NA_real_, bii_capped_0_1 = NA_real_, n_luh2_cells = sum(n_values >= minimum_taxa_per_overall_tile, na.rm = TRUE)
    )
  }
  safe_year <- as.character(year)
  terra::writeRaster(overall$bii, file.path(projection_dir, paste0("bii_equal_taxa_", safe_year, ".tif")), overwrite = TRUE)
  terra::writeRaster(overall_bii$n, file.path(projection_dir, paste0("bii_equal_taxa_n_taxa_", safe_year, ".tif")), overwrite = TRUE)
  plot_bii_map(overall$bii, file.path(projection_dir, paste0("bii_equal_taxa_", safe_year, ".png")),
               paste0("PREDICTS BII projected onto LUH2 ", year), countries_vector)
  overall_by_year[[safe_year]] <- overall$bii
}

summary_table <- rbindlist(all_summaries, fill = TRUE)
write_csv(summary_table, file.path(projection_dir, "regional_and_global_bii_summary.csv"))
write_csv(summary_table[aggregation == "Global"], file.path(projection_dir, "global_bii_summary.csv"))
headline <- summary_table[
  taxon_group == "Overall_equal_taxa" & aggregation != "Taxon-coverage diagnostic" &
    aggregation != "Seven seas (open ocean)",
  .(region = aggregation, year, bii_capped_0_1, bii_unbounded,
    relative_abundance, compositional_similarity, land_area_km2)
]
headline_wide <- dcast(headline, region ~ year, value.var = c(
  "bii_capped_0_1", "bii_unbounded", "relative_abundance", "compositional_similarity", "land_area_km2"
))
write_csv(headline_wide, file.path(projection_dir, "headline_area_weighted_bii_by_region_2015_2030.csv"))
headline_taxa <- summary_table[aggregation == "Global" & taxon_group != "Overall_equal_taxa",
                              .(taxon_group, year, bii_capped_0_1, bii_unbounded,
                                relative_abundance, compositional_similarity, land_area_km2)]
headline_taxa_wide <- dcast(headline_taxa, taxon_group ~ year, value.var = c(
  "bii_capped_0_1", "bii_unbounded", "relative_abundance", "compositional_similarity", "land_area_km2"
))
write_csv(headline_taxa_wide, file.path(projection_dir, "headline_area_weighted_bii_by_taxon_2015_2030.csv"))

if (length(luh2_years) >= 2L) {
  first_label <- as.character(luh2_years[[1]])
  final_label <- as.character(luh2_years[[length(luh2_years)]])
  delta <- overall_by_year[[final_label]] - overall_by_year[[first_label]]
  terra::writeRaster(delta, file.path(projection_dir, paste0("bii_change_", first_label, "_", final_label, ".tif")), overwrite = TRUE)
  grDevices::png(file.path(projection_dir, paste0("bii_maps_", first_label, "_", final_label, ".png")), width = 2000, height = 900, res = 160)
  graphics::par(mfrow = c(1, 2), mar = c(2, 2, 3, 4))
  terra::plot(terra::clamp(overall_by_year[[first_label]], map_bii_lower, map_bii_upper, values = TRUE), col = colour_map,
              range = c(map_bii_lower, map_bii_upper), main = paste0("BII ", first_label), axes = FALSE,
              plg = list(title = paste0("BII (", map_bii_lower, "–", map_bii_upper, ")")))
  terra::lines(countries_vector, col = grDevices::adjustcolor("grey20", alpha.f = 0.4), lwd = 0.2)
  terra::plot(terra::clamp(overall_by_year[[final_label]], map_bii_lower, map_bii_upper, values = TRUE), col = colour_map,
              range = c(map_bii_lower, map_bii_upper), main = paste0("BII ", final_label), axes = FALSE,
              plg = list(title = paste0("BII (", map_bii_lower, "–", map_bii_upper, ")")))
  terra::lines(countries_vector, col = grDevices::adjustcolor("grey20", alpha.f = 0.4), lwd = 0.2)
  grDevices::dev.off()
  comparison <- summary_table[taxon_group == "Overall_equal_taxa" & aggregation != "Global" &
                                aggregation != "Taxon-coverage diagnostic" &
                                aggregation != "Seven seas (open ocean)"]
  chart <- ggplot(comparison, aes(x = aggregation, y = bii_capped_0_1, fill = factor(year))) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(title = "Area-weighted BII by continent", x = NULL, y = "BII (capped 0–1)", fill = "LUH2 year") +
    theme_minimal(base_size = 12) + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  ggsave(file.path(projection_dir, paste0("continent_bii_", first_label, "_", final_label, ".png")), chart,
         width = 10, height = 6, dpi = 220)
}
message("Completed LUH2 BII projections.")
