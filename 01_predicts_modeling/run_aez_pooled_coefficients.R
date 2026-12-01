# Fit taxon-pooled geographic models to the saved PREDICTS model cohort.
argv <- commandArgs(trailingOnly = TRUE)
if (length(argv) > 1L) stop("Usage: Rscript run_aez_pooled_coefficients.R [OUTPUT_DIRECTORY]")
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
bii <- dirname(normalizePath(script))
if (length(argv)) {
  dir.create(argv[1L], recursive = TRUE, showWarnings = FALSE)
  argv[1L] <- normalizePath(argv[1L], mustWork = TRUE)
}
setwd(bii)
if (dir.exists(file.path(bii, ".Rlib"))) .libPaths(c(file.path(bii, ".Rlib"), .libPaths()))
suppressPackageStartupMessages({library(data.table); library(lme4)})
setDTthreads(2L)
source(file.path(bii, "code", "01_config.R"))
source(file.path(bii, "code", "02_helpers.R"))
source(file.path(bii, "code", "uncertainty_helpers.R"))

output <- if (length(argv)) argv[1L] else file.path(output_dir, "13_aez_pooled_coefficients")
followup <- file.path(output_dir, "06_meeting_followup")
bundle_path <- model_bundle_path
assert_file(bundle_path, "saved PREDICTS model bundle")
bundle <- readRDS(bundle_path)
support <- unique(fread(file.path(followup, "selected_coefficients_5_vs_8.csv"))[
  threshold == 8L, .(aez, aez_group, pressure_class, component, local_studies,
                    climate_studies, global_studies)])
global <- fread(file.path(followup, "global_response_coefficients.csv"))[
  scope == "pooled", .(component, pressure_class, global_ratio = inference_ratio)]
stopifnot(!anyDuplicated(support, by = c("aez", "pressure_class", "component")))
expected_group <- aez_groups$aez_group[match(support$aez, aez_groups$aez)]
stopifnot(!anyNA(expected_group), identical(support$aez_group, expected_group))

predict_ratios <- function(model, component, geography) {
  frame <- model.frame(model)
  target <- expand.grid(pressure_class = levels(frame$pressure_class),
                        zone = levels(frame[[geography]]), stringsAsFactors = FALSE)
  names(target)[2L] <- geography
  for (field in names(target)) target[[field]] <- factor(target[[field]], levels = levels(frame[[field]]))
  if (component == "composition") target$log10_geographic_distance <- 0
  baseline <- target
  baseline$pressure_class[] <- reference_pressure_class
  design <- prediction_design(model, target)
  ref_design <- prediction_design(model, baseline)
  nullspace <- prediction_nullspace(model)
  estimable <- estimability::is.estble(design, nullspace) &
    estimability::is.estble(ref_design, nullspace)
  beta <- fixef(model)
  target_eta <- drop(design[, names(beta), drop = FALSE] %*% beta)
  ref_eta <- drop(ref_design[, names(beta), drop = FALSE] %*% beta)
  response <- if (component == "abundance") function(x) x^2 else inverse_adjusted_logit
  ratio <- response(target_eta) / response(ref_eta)
  ratio[!estimable | !is.finite(ratio)] <- NA_real_
  data.table(component, pressure_class = as.character(target$pressure_class),
             geography_value = as.character(target[[geography]]), ratio)
}

fits <- list()
diagnostics <- list()
for (geography in c("aez", "aez_group")) {
  predictions <- list()
  for (component in c("abundance", "composition")) {
    original <- bundle[[geography]][[component]]
    # Removing the whole pressure-class by taxon term preserves the main
    # pressure-class term from the interaction with geography.
    formula <- update.formula(formula(original), . ~ . - taxon_group - pressure_class:taxon_group)
    stopifnot(!"taxon_group" %in% all.vars(formula))
    model <- fit_lmer(formula, model.frame(original), paste(geography, "pooled", component))
    messages <- model@optinfo$conv$lme4$messages
    optimizer_code <- model@optinfo$conv$opt
    stopifnot(nobs(model) == nobs(original), optimizer_code == 0L)
    diagnostics[[paste(geography, component)]] <- data.table(
      geography, component, observations = nobs(model), fixed_effects = length(fixef(model)),
      dropped_columns = length(attr(getME(model, "X"), "col.dropped")),
      singular = isSingular(model), optimizer_code,
      convergence_messages = paste(messages, collapse = " | "),
      formula = paste(deparse(formula), collapse = " "))
    predictions[[component]] <- predict_ratios(model, component, geography)
    rm(model)
    invisible(gc())
  }
  tab <- rbindlist(predictions)
  setnames(tab, c("geography_value", "ratio"), c(geography, paste0(geography, "_ratio")))
  fits[[geography]] <- tab
}

keys <- c("component", "pressure_class")
out <- merge(support, fits$aez, by = c(keys, "aez"), all.x = TRUE)
out <- merge(out, fits$aez_group, by = c(keys, "aez_group"), all.x = TRUE)
out <- merge(out, global, by = keys, all.x = TRUE)
out[, scope := fcase(
  pressure_class == reference_pressure_class, "reference",
  local_studies >= 8L & is.finite(aez_ratio), "aez",
  climate_studies >= 8L & is.finite(aez_group_ratio), "aez_group",
  is.finite(global_ratio), "global",
  default = "unavailable")]
out[, ratio := fcase(scope == "reference", 1, scope == "aez", aez_ratio,
                     scope == "aez_group", aez_group_ratio, scope == "global", global_ratio)]
out[, composition_capped := component == "composition" & is.finite(ratio) & ratio > 1]
out[composition_capped == TRUE, ratio := 1]
out[, `:=`(taxon_group = "Pooled", estimable = is.finite(ratio), threshold = 8L)]
out[, c("aez_ratio", "aez_group_ratio", "global_ratio") := NULL]
setorder(out, aez, pressure_class, component)
dir.create(output, recursive = TRUE, showWarnings = FALSE)
write_csv(rbindlist(diagnostics), file.path(output, "aez_pooled_fit_diagnostics.csv"))
temp <- tempfile(tmpdir = output)
fwrite(out, temp, na = "")
stopifnot(file.rename(temp, file.path(output, "aez_pooled.csv")))
