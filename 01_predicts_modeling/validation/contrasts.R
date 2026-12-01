# Equality has score 0.5; zero target or reference means remain usable.
relative_contrast <- function(target, reference) {
  total <- target + reference
  ifelse(is.finite(total) & total > 0, target / total, NA_real_)
}

candidate_formula <- function(component, candidate) {
  geography <- switch(candidate, global_pooled = "", aez_pooled = " * aez",
                      group_pooled = " * aez_group", global_taxon = " * taxon_group")
  formula <- if (component == "abundance") {
    paste0("sqrt_relative_abundance ~ pressure_class", geography,
           " + (1 | study_id) + (1 | block_id)")
  } else {
    paste0("logit_similarity ~ pressure_class", geography,
           " + log10_geographic_distance + (1 | study_id) + (1 | target_site_id)")
  }
  as.formula(formula)
}

predict_heldout <- function(model, test, component) {
  frame <- model.frame(model)
  fields <- intersect(c("pressure_class", "aez", "aez_group", "taxon_group"),
                      names(attr(lme4::getME(model, "X"), "contrasts")))
  categories <- unique(test[, ..fields])
  present <- rep(TRUE, nrow(categories))
  for (field in fields) {
    present <- present & categories[[field]] %chin% levels(frame[[field]])
  }
  valid <- categories[present]
  categories[, eta := NA_real_]
  if (nrow(valid)) {
    for (field in fields) {
      set(valid, j = field, value = factor(valid[[field]], levels = levels(frame[[field]])))
    }
    if (component == "composition") valid[, log10_geographic_distance := 0]
    design <- prediction_design(model, as.data.frame(valid))
    basis <- prediction_nullspace(model)
    estimable <- estimability::is.estble(design, basis)
    beta <- lme4::fixef(model)
    categories[present, eta := ifelse(estimable, drop(design[, names(beta), drop = FALSE] %*% beta), NA_real_)]
  }
  eta <- categories[test, eta, on = fields]
  if (component == "composition") {
    distance_coefficient <- unname(lme4::fixef(model)["log10_geographic_distance"])
    stopifnot(is.finite(distance_coefficient))
    inverse_adjusted_logit(eta + distance_coefficient * test$log10_geographic_distance)
  } else {
    eta^2
  }
}

class_means <- function(test, fields, component) {
  keys <- c("study_id", "aez", "aez_group", "taxon_group", "pressure_class")
  if (component == "composition") {
    # Average within target site first to avoid weighting sites by their pair counts.
    test <- test[, lapply(.SD, mean), by = c(keys, "target_site_id"), .SDcols = fields]
  }
  test[, c(list(target_sites = .N), lapply(.SD, mean)), by = keys, .SDcols = fields]
}

reference_contrasts <- function(means, fields, reference) {
  keys <- c("study_id", "aez", "aez_group", "taxon_group")
  ref <- means[pressure_class == reference, c(keys, "target_sites", fields), with = FALSE]
  setnames(ref, c("target_sites", fields), paste0("ref_", c("target_sites", fields)))
  means <- merge(means[pressure_class != reference], ref, by = keys)
  for (field in fields) {
    set(means, j = paste0(field, "_contrast"), value = relative_contrast(means[[field]], means[[paste0("ref_", field)]]))
  }
  means[is.finite(observed_contrast)]
}

select_geography <- function(contrasts, support, threshold) {
  rows <- support$aez[contrasts, on = .(aez, pressure_class)]
  rows <- support$group[rows, on = .(aez_group, pressure_class)]
  rows[is.na(n_local), n_local := 0L]
  rows[is.na(n_group), n_group := 0L]
  rows[, aez_scope := fcase(
    n_local >= threshold & is.finite(aez_pooled_contrast), "aez",
    n_group >= threshold & is.finite(group_pooled_contrast), "aez_group",
    is.finite(global_pooled_contrast), "global",
    default = "unavailable")]
  rows[, aez_policy_contrast := fcase(aez_scope == "aez", aez_pooled_contrast,
                                      aez_scope == "aez_group", group_pooled_contrast,
                                      aez_scope == "global", global_pooled_contrast)]
  rows
}
