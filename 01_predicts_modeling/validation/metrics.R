paired_scores <- function(predictions) {
  candidates <- list(aez_policy = predictions$aez_policy_contrast,
                     direct_aez = fifelse(predictions$aez_scope == "aez", predictions$aez_pooled_contrast, NA_real_),
                     global_taxon = predictions$global_taxon_contrast)
  rbindlist(lapply(names(candidates), function(name) {
    pred <- candidates[[name]]
    prediction_error <- pred - predictions$observed_contrast
    baseline_error <- predictions$global_pooled_contrast - predictions$observed_contrast
    valid <- is.finite(prediction_error) & is.finite(baseline_error)
    copy(predictions)[, .(fold, study_id, source_group, component, aez, taxon_group, pressure_class, aez_scope,
                          comparison = name, valid, baseline_error, prediction_error)]
  }))
}

projection_policy_scores <- function(predictions) {
  capped <- copy(predictions)
  fields <- c("global_pooled_contrast", "global_taxon_contrast", "aez_policy_contrast", "aez_pooled_contrast")
  # A relative similarity of 1 maps to 0.5 on the bounded contrast scale.
  capped[component == "composition", (fields) := lapply(.SD, pmin, 0.5), .SDcols = fields]
  paired_scores(capped)
}

summarize_group <- function(group, bootstrap_replicates) {
  usable <- group[valid == TRUE]
  studies <- usable[, .(baseline_mae = mean(abs(baseline_error)), candidate_mae = mean(abs(prediction_error)),
                        baseline_mse = mean(baseline_error^2), candidate_mse = mean(prediction_error^2)),
                    by = .(study_id, source_group)]
  n <- nrow(studies)
  n_sources <- uniqueN(studies$source_group)
  interval <- c(NA_real_, NA_real_)
  if (n_sources >= 2L && bootstrap_replicates > 0L) {
    groups <- studies[, .(n = .N, delta = sum(candidate_mae - baseline_mae)), by = source_group]
    draws <- replicate(bootstrap_replicates, {
      pick <- sample.int(n_sources, n_sources, replace = TRUE)
      sum(groups$delta[pick]) / sum(groups$n[pick])
    })
    interval <- unname(quantile(draws, c(.025, .975), type = 8))
  }
  data.table(
    eligible_contrasts = nrow(group), paired_contrasts = nrow(usable),
    eligible_studies = uniqueN(group$study_id), paired_studies = n, paired_source_groups = n_sources,
    baseline_mae = if (n) mean(studies$baseline_mae) else NA_real_,
    candidate_mae = if (n) mean(studies$candidate_mae) else NA_real_,
    mae_delta = if (n) mean(studies$candidate_mae - studies$baseline_mae) else NA_real_,
    mae_delta_lower = interval[1L], mae_delta_upper = interval[2L],
    baseline_rmse = if (n) sqrt(mean(studies$baseline_mse)) else NA_real_,
    candidate_rmse = if (n) sqrt(mean(studies$candidate_mse)) else NA_real_
  )
}

validation_summary <- function(scores, seed, bootstrap_replicates = 2000L) {
  set.seed(seed)
  priority <- c("cropland", "pasture", "secondary")
  demeter <- scores[pressure_class %chin% priority]
  combined <- rbindlist(list(
    scores[, summarize_group(.SD, bootstrap_replicates), by = .(comparison, component)][
      , `:=`(stratum = "all", level = "all")],
    demeter[, summarize_group(.SD, bootstrap_replicates), by = .(comparison, component)][
      , `:=`(stratum = "projected_classes", level = "cropland, pasture, secondary")],
    scores[, summarize_group(.SD, bootstrap_replicates), by = .(comparison, component, level = pressure_class)][
      , stratum := "land_use"],
    demeter[comparison == "global_taxon",
            summarize_group(.SD, bootstrap_replicates), by = .(comparison, component, level = taxon_group)][
      , stratum := "taxon_projected_classes"],
    scores[, summarize_group(.SD, 0L), by = .(comparison, component, level = as.character(fold))][
      , stratum := "fold"]
  ), use.names = TRUE)
  setcolorder(combined, c("comparison", "component", "stratum", "level"))
  combined
}

transition_summary <- function(class_means, classes, reference, seed, bootstrap_replicates = 2000L) {
  # A comparison between two non-reference classes uses each class's
  # response to the same primary-reference community for composition.
  anchors <- c("fold", "study_id", "source_group", "component", "aez", "taxon_group")
  columns <- c(anchors, "pressure_class", "observed", "global_pooled", "global_taxon")
  means <- class_means[pressure_class != reference, ..columns]
  paired <- merge(means, means, by = anchors, suffixes = c("_from", "_to"), allow.cartesian = TRUE)
  paired <- paired[match(pressure_class_from, classes) < match(pressure_class_to, classes)]
  nullable <- paired[, is.finite(relative_contrast(observed_to, observed_from))]
  pairs <- paired[nullable]
  pairs[, observed := relative_contrast(observed_to, observed_from)]
  pairs[, baseline_error := relative_contrast(global_pooled_to, global_pooled_from) - observed]
  pairs[, prediction_error := relative_contrast(global_taxon_to, global_taxon_from) - observed]
  pairs[, valid := is.finite(baseline_error) & is.finite(prediction_error)]
  set.seed(seed)
  pairs[, summarize_group(.SD, bootstrap_replicates),
        by = .(component, from_class = pressure_class_from, to_class = pressure_class_to)]
}
