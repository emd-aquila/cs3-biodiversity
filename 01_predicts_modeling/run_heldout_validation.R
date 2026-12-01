# Validate land-use responses in a separate workstream with source-held-out folds.
argv <- commandArgs(trailingOnly = TRUE)
if (length(argv) > 2L) stop("Usage: Rscript run_heldout_validation.R [OUTPUT_DIRECTORY] [WORKERS]")
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
modeling <- dirname(normalizePath(script))
out <- NULL
if (length(argv)) {
  dir.create(argv[1L], recursive = TRUE, showWarnings = FALSE)
  out <- normalizePath(argv[1L], mustWork = TRUE)
}
workers <- if (length(argv) == 2L) as.integer(argv[2L]) else 1L
if (is.na(workers) || workers < 1L || workers > 5L) stop("WORKERS must be in 1:5")
if (.Platform$OS.type == "windows") workers <- 1L
setwd(modeling)
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
suppressPackageStartupMessages({library(data.table); library(lme4)})
setDTthreads(1L)
source("code/01_config.R")
if (is.null(out)) out <- file.path(output_dir, "14_heldout_validation")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
source("code/02_helpers.R")
source("code/uncertainty_helpers.R")
for (module in c("folds", "contrasts", "metrics")) source(file.path("validation", paste0(module, ".R")))

# Read the original prepared cohort only. No saved fits, coefficient estimates
# or projection data participate in training, prediction or scoring.
site <- as.data.table(readRDS(prepared_site_path))[
  taxon_group %in% requested_taxon_groups & !is.na(aez) & !is.na(aez_group)]
pairs <- as.data.table(readRDS(composition_pairs_path))[
  taxon_group %in% requested_taxon_groups & !is.na(aez) & !is.na(aez_group)]
for (dataset in list(site, pairs)) {
  fields <- c("study_id", "aez", "aez_group", "taxon_group", "pressure_class")
  dataset[, (fields) := lapply(.SD, as.character), .SDcols = fields]
}
fold_count <- 5L
folds <- source_folds(site, pairs, predicts_raw_path, fold_count, random_seed)
local_pairs <- eligible_reference_pairs(pairs, site, reference_pressure_class)
fwrite(folds, file.path(out, "folds.csv"))
invisible(gc())

run_fold <- function(fold_index) {
  held <- folds[fold == fold_index]
  message("Fold ", fold_index, " holds out ", nrow(held), " studies in ",
          uniqueN(held$source_group), " data-source groups")
  diagnostics <- list()
  predictions <- list()
  class_predictions <- list()
  for (component in c("abundance", "composition")) {
    data <- if (component == "abundance") site else pairs
    validation <- if (component == "abundance") site else local_pairs
    train <- data[!study_id %chin% held$study_id]
    test <- validation[study_id %chin% held$study_id]
    stopifnot(!any(train$study_id %chin% test$study_id))
    support <- training_support(train, component, reference_pressure_class)
    train[, pressure_class := factor(pressure_class, levels = pressure_classes)]
    train[, `:=`(aez = factor(aez), aez_group = factor(aez_group), taxon_group = factor(taxon_group))]
    test[, observed := if (component == "abundance") relative_abundance else similarity]
    candidates <- c("global_pooled", "global_taxon", "group_pooled", "aez_pooled")
    for (candidate in candidates) {
      fit <- fit_lmer(candidate_formula(component, candidate), train,
                      paste("validation fold", fold_index, component, candidate))
      stopifnot(nobs(fit) == nrow(train))
      test[, (candidate) := predict_heldout(fit, test, component)]
      diagnostics[[paste(component, candidate)]] <- data.table(
        fold = fold_index, component, candidate, training_rows = nobs(fit),
        training_studies = uniqueN(train$study_id), test_rows = nrow(test),
        test_studies = uniqueN(test$study_id), rank = length(lme4::fixef(fit)),
        dropped_columns = length(attr(lme4::getME(fit, "X"), "col.dropped")),
        singular = lme4::isSingular(fit), optimizer_code = fit@optinfo$conv$opt,
        messages = paste(fit@optinfo$conv$lme4$messages, collapse = " | ")
      )
      rm(fit)
      invisible(gc())
    }
    fields <- c("observed", candidates)
    means <- class_means(test, fields, component)
    contrasts <- reference_contrasts(means, fields, reference_pressure_class)
    contrasts <- select_geography(contrasts, support, minimum_studies_per_response)
    contrasts[, `:=`(fold = fold_index, component = component)]
    means[, `:=`(fold = fold_index, component = component)]
    identifiers <- held[, .(study_id, source_id, source_group)]
    predictions[[component]] <- identifiers[contrasts, on = "study_id"]
    class_predictions[[component]] <- identifiers[means, on = "study_id"]
  }
  list(predictions = rbindlist(predictions), class_means = rbindlist(class_predictions),
       diagnostics = rbindlist(diagnostics))
}

results <- parallel::mclapply(seq_len(fold_count), run_fold, mc.cores = workers, mc.preschedule = FALSE)
failed <- which(vapply(results, function(result) is.null(result) || inherits(result, "try-error"), logical(1)))
if (length(failed)) {
  details <- vapply(failed, function(i) paste("Fold", i, ":", paste(results[[i]], collapse = " ")), character(1))
  stop(paste(details, collapse = "\n"), call. = FALSE)
}
predictions <- rbindlist(lapply(results, `[[`, "predictions"))
class_predictions <- rbindlist(lapply(results, `[[`, "class_means"))
diagnostics <- rbindlist(lapply(results, `[[`, "diagnostics"))
stopifnot(!anyDuplicated(predictions, by = c("component", "study_id", "aez", "taxon_group", "pressure_class")),
          all(diagnostics$optimizer_code == 0L),
          all(predictions[aez_scope == "aez"]$n_local >= minimum_studies_per_response),
          all(predictions[aez_scope == "aez_group"]$n_group >= minimum_studies_per_response),
          all(predictions[aez_scope == "global", aez_policy_contrast == global_pooled_contrast]))
summary <- validation_summary(paired_scores(predictions), random_seed)
coverage <- predictions[, .(contrasts = .N, studies = uniqueN(study_id)), by = .(component, aez_scope, pressure_class)]
fwrite(predictions, file.path(out, "heldout_contrasts.csv"))
fwrite(class_predictions, file.path(out, "heldout_class_means.csv"))
fwrite(diagnostics, file.path(out, "fit_diagnostics.csv"))
fwrite(summary, file.path(out, "performance.csv"))
fwrite(validation_summary(projection_policy_scores(predictions), random_seed),
       file.path(out, "performance_projection_cap.csv"))
fwrite(coverage, file.path(out, "geographic_selection.csv"))
fwrite(transition_summary(class_predictions, pressure_classes, reference_pressure_class, random_seed),
       file.path(out, "nonprimary_transition_performance.csv"))
print(summary[stratum %chin% c("all", "projected_classes"),
              .(comparison, component, stratum, paired_contrasts, paired_studies, baseline_mae, candidate_mae,
                mae_delta, mae_delta_lower, mae_delta_upper)])
