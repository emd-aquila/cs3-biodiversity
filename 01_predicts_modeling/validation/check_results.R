# Independently check the shared folds, estimability policy and paired metrics.
argv <- commandArgs(trailingOnly = TRUE)
if (length(argv) > 1L) stop("Usage: Rscript check_results.R [OUTPUT_DIRECTORY]")
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
modeling <- dirname(dirname(normalizePath(script)))
if (dir.exists(file.path(modeling, ".Rlib"))) .libPaths(c(file.path(modeling, ".Rlib"), .libPaths()))
suppressPackageStartupMessages(library(data.table))
default_output <- file.path(modeling, "output", "15_balanced_bray_curtis")
directory <- if (length(argv)) argv[1L] else file.path(Sys.getenv("PREDICTS_OUTPUT_DIR", default_output),
                                                     "14_heldout_validation")
source(file.path(modeling, "validation", "contrasts.R"))
stopifnot(identical(relative_contrast(c(0, 1, 1, 0), c(1, 1, 0, 0)), c(0, .5, 1, NA_real_)))
folds <- fread(file.path(directory, "folds.csv"))
pred <- fread(file.path(directory, "heldout_contrasts.csv"))
means <- fread(file.path(directory, "heldout_class_means.csv"))
transitions <- fread(file.path(directory, "nonprimary_transition_performance.csv"))
fit <- fread(file.path(directory, "fit_diagnostics.csv"))
score <- fread(file.path(directory, "performance.csv"))[stratum == "all"]
stopifnot(uniqueN(folds$fold) == 5L,
          folds[, max(uniqueN(fold)), by = source_id][, all(V1 == 1L)],
          folds[, max(uniqueN(fold)), by = source_group][, all(V1 == 1L)],
          !anyDuplicated(folds$study_id),
          nrow(fit) == 40L, all(fit$optimizer_code == 0L), !any(fit$singular),
          all(folds[pred, fold == i.fold, on = "study_id"]),
          all(folds[means, fold == i.fold, on = "study_id"]),
          all(pred$observed_contrast >= 0 & pred$observed_contrast <= 1),
          all(pred$target_sites > 0 & pred$ref_target_sites > 0))
keys <- c("component", "study_id", "aez", "taxon_group", "pressure_class")
stopifnot(!anyDuplicated(pred, by = keys), !anyDuplicated(means, by = keys),
          pred[, uniqueN(fold), by = component][, all(V1 == 5L)],
          all(pred[aez_scope == "aez", n_local >= 8L & is.finite(aez_pooled_contrast)]),
          all(pred[aez_scope == "aez_group", n_group >= 8L & is.finite(group_pooled_contrast)]),
          all(pred[aez_scope == "global", aez_policy_contrast == global_pooled_contrast]))
for (i in seq_len(nrow(score))) {
  row <- score[i]
  observed <- pred[component == row$component]
  estimated <- switch(row$comparison,
                      aez_policy = observed$aez_policy_contrast,
                      direct_aez = ifelse(observed$aez_scope == "aez", observed$aez_pooled_contrast, NA_real_),
                      global_taxon = observed$global_taxon_contrast)
  observed[, candidate := estimated]
  usable <- observed[is.finite(candidate) & is.finite(global_pooled_contrast)]
  per_study <- usable[, .(base = mean(abs(observed_contrast - global_pooled_contrast)),
                          test = mean(abs(observed_contrast - candidate))), by = study_id]
  stopifnot(nrow(usable) == row$paired_contrasts, nrow(per_study) == row$paired_studies,
            isTRUE(all.equal(mean(per_study$base), row$baseline_mae)),
            isTRUE(all.equal(mean(per_study$test), row$candidate_mae)))
}
pair_keys <- c("study_id", "aez", "taxon_group")
for (i in seq_len(nrow(transitions))) {
  row <- transitions[i]
  input <- means[component == row$component]
  available <- merge(input[pressure_class == row$from_class], input[pressure_class == row$to_class],
                     by = pair_keys, suffixes = c("_from", "_to"))
  available[, `:=`(truth = observed_to / (observed_to + observed_from),
                   baseline = global_pooled_to / (global_pooled_to + global_pooled_from),
                   candidate = global_taxon_to / (global_taxon_to + global_taxon_from))]
  usable <- available[is.finite(truth) & is.finite(baseline) & is.finite(candidate)]
  per_study <- usable[, .(base = mean(abs(truth - baseline)), test = mean(abs(truth - candidate))), by = study_id]
  stopifnot(nrow(usable) == row$paired_contrasts, nrow(per_study) == row$paired_studies,
            isTRUE(all.equal(mean(per_study$base), row$baseline_mae)),
            isTRUE(all.equal(mean(per_study$test), row$candidate_mae)))
}
cat("PASS: source-held-out folds, 40 fit statuses, contrast bounds, AEZ fallback, and paired MAE summaries.\n")
