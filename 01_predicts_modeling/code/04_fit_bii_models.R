# Fit all-site PREDICTS BII mixed models and turn fixed-effect predictions into
# land-use response coefficients.  The AEZ and AEZ-group fits are candidates;
# support rules decide which prediction is published for each component.

assert_file(prepared_site_path, "prepared PREDICTS sites")
assert_file(composition_pairs_path, "balanced-Bray PREDICTS pairs")
site <- data.table::as.data.table(readRDS(prepared_site_path))
pairs <- data.table::as.data.table(readRDS(composition_pairs_path))

for (prepared in list(site, pairs)) {
  expected_group <- aez_groups$aez_group[match(prepared$aez, aez_groups$aez)]
  if (anyNA(expected_group) || !identical(as.character(prepared$aez_group), expected_group)) {
    stop("Rebuild the prepared PREDICTS sites and pairs with the current AEZ climate groups.")
  }
}

site[, `:=`(pressure_class = as.character(pressure_class), taxon_group = as.character(taxon_group))]
pairs[, `:=`(pressure_class = as.character(pressure_class), taxon_group = as.character(taxon_group))]
taxon_selection <- eligible_taxa(site)
taxa <- sort(as.character(taxon_selection$groups))
if (!length(taxa)) stop("No broad taxon group satisfies the configured coverage threshold.", call. = FALSE)
write_csv(taxon_selection$coverage, file.path(output_dir, "01_data", "taxon_coverage_and_inclusion.csv"))
message("Taxon groups included in fitted models: ", paste(taxa, collapse = ", "))

site <- site[taxon_group %chin% taxa & !is.na(aez) & !is.na(aez_group)]
pairs <- pairs[taxon_group %chin% taxa & !is.na(aez) & !is.na(aez_group)]
for (dataset in list(site, pairs)) {
  dataset[, pressure_class := factor(pressure_class, levels = pressure_classes)]
  dataset[, taxon_group := factor(taxon_group, levels = taxa)]
}
# Reassign because list() preserves references only for data.table objects but
# explicit lines make the factor setup clear to readers and to future changes.
site[, `:=`(pressure_class = factor(as.character(pressure_class), levels = pressure_classes),
            taxon_group = factor(as.character(taxon_group), levels = taxa),
            aez = factor(as.character(aez), levels = aez_groups$aez),
            aez_group = factor(as.character(aez_group), levels = unique(aez_groups$aez_group)))]
pairs[, `:=`(pressure_class = factor(as.character(pressure_class), levels = pressure_classes),
             taxon_group = factor(as.character(taxon_group), levels = taxa),
             aez = factor(as.character(aez), levels = aez_groups$aez),
             aez_group = factor(as.character(aez_group), levels = unique(aez_groups$aez_group)))]
site[, pressure_class := stats::relevel(pressure_class, ref = reference_pressure_class)]
pairs[, pressure_class := stats::relevel(pressure_class, ref = reference_pressure_class)]

support <- make_support_table(site, pairs, taxa)
dir.create(file.path(output_dir, "02_models"), recursive = TRUE, showWarnings = FALSE)
write_csv(support, file.path(output_dir, "02_models", "aez_landuse_taxon_comparison_support.csv"))

# The specifications deliberately use all eligible sites/pairs, with the two
# requested geography choices. They contain land-use-by-geography and
# land-use-by-taxon interactions. A saturated three-way interaction is not
# identifiable for many AEZ × land-use × taxon cells, so it is not silently
# fitted and dropped by the optimizer; the support-based AEZ/group selection
# below is the transparent alternative.
group_abundance <- fit_lmer(
  sqrt_relative_abundance ~ pressure_class * aez_group + pressure_class * taxon_group +
    (1 | study_id) + (1 | block_id),
  site, "AEZ-group abundance model"
)
group_composition <- fit_lmer(
  logit_similarity ~ pressure_class * aez_group + pressure_class * taxon_group +
    log10_geographic_distance + (1 | study_id) + (1 | target_site_id),
  pairs, "AEZ-group compositional-similarity model"
)
global_abundance <- fit_lmer(
  sqrt_relative_abundance ~ pressure_class * taxon_group + (1 | study_id) + (1 | block_id),
  site, "global abundance fallback model"
)
global_composition <- fit_lmer(
  logit_similarity ~ pressure_class * taxon_group + log10_geographic_distance +
    (1 | study_id) + (1 | target_site_id),
  pairs, "global compositional-similarity fallback model"
)
aez_abundance <- fit_lmer(
  sqrt_relative_abundance ~ pressure_class * aez + pressure_class * taxon_group +
    (1 | study_id) + (1 | block_id),
  site, "AEZ abundance model"
)
aez_composition <- fit_lmer(
  logit_similarity ~ pressure_class * aez + pressure_class * taxon_group +
    log10_geographic_distance + (1 | study_id) + (1 | target_site_id),
  pairs, "AEZ compositional-similarity model"
)

models <- list(
  global = list(abundance = global_abundance, composition = global_composition),
  aez_group = list(abundance = group_abundance, composition = group_composition),
  aez = list(abundance = aez_abundance, composition = aez_composition)
)
saveRDS(models, model_bundle_path, compress = "gzip")

diagnostics <- rbindlist(lapply(names(models), function(scope) {
  rbindlist(lapply(names(models[[scope]]), function(component) {
    model <- models[[scope]][[component]]
    convergence <- model@optinfo$conv$lme4$messages
    data.table(
      scope = scope, component = component, n_observations = nobs(model),
      n_fixed_effects = length(lme4::fixef(model)),
      singular = lme4::isSingular(model, tol = 1e-4),
      convergence_messages = if (length(convergence)) paste(convergence, collapse = "; ") else NA_character_,
      AIC = AIC(model), BIC = BIC(model)
    )
  }))
}))
write_csv(diagnostics, file.path(output_dir, "02_models", "model_diagnostics.csv"))
write_csv(rbindlist(lapply(names(models), function(scope) {
  rbindlist(lapply(names(models[[scope]]), function(component) {
    data.table(scope = scope, component = component,
               term = names(lme4::fixef(models[[scope]][[component]])),
               estimate = as.numeric(lme4::fixef(models[[scope]][[component]])))
  }))
})), file.path(output_dir, "02_models", "fixed_effect_estimates.csv"))

predict_response_set <- function(scope, geography_column, geography_values) {
  abundance <- normalise_predictions(
    predict_component_grid(models[[scope]]$abundance, "abundance", geography_column, geography_values, taxa),
    geography_column, "abundance"
  )
  composition <- normalise_predictions(
    predict_component_grid(models[[scope]]$composition, "composition", geography_column, geography_values, taxa),
    geography_column, "composition"
  )
  merge(
    abundance[, c(geography_column, "pressure_class", "taxon_group", "abundance_raw", "abundance_relative"), with = FALSE],
    composition[, c(geography_column, "pressure_class", "taxon_group", "composition_raw", "composition_relative"), with = FALSE],
    by = c(geography_column, "pressure_class", "taxon_group"), all = TRUE, sort = FALSE
  )
}

aez_predictions <- predict_response_set("aez", "aez", aez_groups$aez)
group_predictions <- predict_response_set("aez_group", "aez_group", unique(aez_groups$aez_group))
global_predictions <- merge(
  normalise_predictions(predict_global_component_grid(models$global$abundance, "abundance", taxa), "aez_group", "abundance")[,
    .(aez_group, pressure_class, taxon_group, abundance_raw, abundance_relative)],
  normalise_predictions(predict_global_component_grid(models$global$composition, "composition", taxa), "aez_group", "composition")[,
    .(aez_group, pressure_class, taxon_group, composition_raw, composition_relative)],
  by = c("aez_group", "pressure_class", "taxon_group"), all = TRUE, sort = FALSE
)[, aez_group := NULL]
write_csv(aez_predictions, file.path(output_dir, "03_coefficients", "candidate_aez_model_responses.csv"))
write_csv(group_predictions, file.path(output_dir, "03_coefficients", "candidate_aez_group_model_responses.csv"))
write_csv(global_predictions, file.path(output_dir, "03_coefficients", "candidate_global_model_responses.csv"))

abundance_selected <- coefficient_source(support, aez_predictions, group_predictions, global_predictions, "abundance")
composition_selected <- coefficient_source(support, aez_predictions, group_predictions, global_predictions, "composition")
responses <- merge(
  abundance_selected[, .(aez, aez_group, pressure_class, taxon_group,
                         abundance_n_studies, abundance_n_sites, group_abundance_n_studies, group_abundance_n_sites,
                         global_abundance_n_studies, global_abundance_n_sites,
                         taxon_abundance_n_studies, taxon_abundance_n_sites,
                         abundance_direct_supported, abundance_group_supported, abundance_global_supported,
                         abundance_estimate_scope, abundance_relative)],
  composition_selected[, .(aez, aez_group, pressure_class, taxon_group,
                           composition_n_studies, composition_n_pairs, group_composition_n_studies, group_composition_n_pairs,
                           global_composition_n_studies, global_composition_n_pairs,
                           taxon_composition_n_studies, taxon_composition_n_pairs,
                           composition_direct_supported, composition_group_supported, composition_global_supported,
                           composition_estimate_scope, composition_relative)],
  by = c("aez", "aez_group", "pressure_class", "taxon_group"), all = TRUE, sort = FALSE
)
responses[pressure_class == reference_pressure_class, `:=`(
  abundance_relative = 1, composition_relative = 1,
  abundance_estimate_scope = "reference", composition_estimate_scope = "reference"
)]
responses[, `:=`(
  bii_estimable = is.finite(abundance_relative) & is.finite(composition_relative),
  coefficient_status = fifelse(
    !is.finite(abundance_relative) | !is.finite(composition_relative), "not_estimable",
    fifelse(abundance_estimate_scope == "aez" & composition_estimate_scope == "aez", "aez",
            fifelse(abundance_estimate_scope == "reference", "reference",
                    fifelse(abundance_estimate_scope == "global" | composition_estimate_scope == "global",
                            "contains_global_fallback", "contains_aez_group_pooling")))
  )
)]
setorder(responses, aez, taxon_group, pressure_class)
responses[, `:=`(composition_projection = pmin(1, composition_relative),
                bii_relative = abundance_relative * pmin(1, composition_relative))]
write_csv(responses, selected_responses_path)

abundance_transitions <- make_transition_table(responses, "abundance")
composition_transitions <- make_transition_table(responses, "composition", "composition_projection")
write_csv(abundance_transitions, file.path(output_dir, "03_coefficients", "abundance_transition_multipliers_long.csv"))
write_csv(composition_transitions, file.path(output_dir, "03_coefficients", "compositional_similarity_transition_multipliers_long.csv"))

# Advisor-ready files: each detailed AEZ has its own labeled folder, broad
# response table, and transition multipliers. A multiplier is appropriate only
# for a complete conversion; fractional cells are projected component-wise.
for (zone in aez_groups$aez) {
  zone_dir <- file.path(output_dir, "03_coefficients", "by_aez", zone)
  zone_responses <- responses[aez == zone]
  write_csv(dcast(zone_responses, pressure_class ~ taxon_group, value.var = "abundance_relative"),
            file.path(zone_dir, paste0("abundance_coefficients_", zone, ".csv")))
  write_csv(dcast(zone_responses, pressure_class ~ taxon_group, value.var = "composition_projection"),
            file.path(zone_dir, paste0("compositional_similarity_coefficients_", zone, ".csv")))
  write_csv(zone_responses, file.path(zone_dir, paste0("coefficient_metadata_", zone, ".csv")))
  write_csv(abundance_transitions[aez == zone], file.path(zone_dir, paste0("abundance_transition_multipliers_", zone, ".csv")))
  write_csv(composition_transitions[aez == zone], file.path(zone_dir, paste0("compositional_similarity_transition_multipliers_", zone, ".csv")))
}

readme_lines <- c(
  "PREDICTS BII response coefficients", "",
  "Rows are fixed-effect predictions normalized to minimally used primary vegetation (= 1) for the same geography and broad taxon.",
  "The abundance and compositional-similarity components are estimated separately; their product is BII.",
  "Composition projection coefficients and the AEZ tables cap relative similarity at 1. The composition_relative column retains the uncapped model ratio for inference.",
  "An AEZ estimate is published only when its same-study comparison support meets the configured threshold for that component; otherwise the corresponding GTAP climate group is used when supported. The groups are tropical (AEZ1–6), temperate (AEZ7–12) and boreal (AEZ13–18). A supported global response supplies the remaining fallback.",
  "Transition multiplier = response(to land use) / response(from land use). It is valid for a complete categorical conversion only.",
  "For fractional LUH2 cells, calculate sum(fraction * abundance response), sum(fraction * composition response), then multiply the two sums."
)
writeLines(readme_lines, file.path(output_dir, "03_coefficients", "README.txt"))
message("Fitted models and wrote AEZ response/transition coefficients.")
