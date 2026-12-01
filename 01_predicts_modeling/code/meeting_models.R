models <- readRDS(model_bundle_path)
# Use exactly the observations from the current global fits. This keeps the
# sampling, pressure classes and reference definition fixed when pooling taxa.
ab <- as.data.table(model.frame(models$global$abundance))
cs <- as.data.table(model.frame(models$global$composition))
formulas <- list(
  abundance = sqrt_relative_abundance ~ pressure_class + (1 | study_id) + (1 | block_id),
  composition = logit_similarity ~ pressure_class + log10_geographic_distance +
    (1 | study_id) + (1 | target_site_id))
diagnostics <- list()
for (scope in c("pooled", "tutorial")) for (component in names(formulas)) {
  path <- file.path(followup_cache, paste0(scope, "_", component, ".rds"))
  dat <- copy(if (component == "abundance") ab else cs)
  if (scope == "tutorial" && component == "composition") {
    sim <- plogis(dat$logit_similarity) * 1.002 - .001
    stopifnot(all(sim >= -1e-12 & sim <= 1+1e-12))
    dat[, logit_similarity := car::logit(pmin(1,pmax(0,sim)), adjust=.001, percents=FALSE)]
  }
  if (!file.exists(path) || file.mtime(path) < file.mtime(model_bundle_path)) {
    message("Fitting ", scope, " ", component, " (", nrow(dat), " observations)")
    m <- lme4::lmer(formulas[[component]], data=dat, REML=scope=="tutorial",
      control=lmerControl(optimizer="bobyqa", optCtrl=list(maxfun=200000)))
    saveRDS(m, path)
  } else m <- readRDS(path)
  conv <- m@optinfo$conv$lme4$messages
  diagnostics[[paste(scope, component)]] <- data.table(scope, component,
    n=nobs(m), studies=uniqueN(dat$study_id), REML=isREML(m), singular=isSingular(m),
    convergence_messages=if(length(conv)) paste(conv,collapse="; ") else NA_character_,
    max_abs_scaled_gradient=if(is.null(m@optinfo$derivs$Hessian)) NA_real_ else
      max(abs(solve(chol(m@optinfo$derivs$Hessian),m@optinfo$derivs$gradient))))
}
save_followup(rbindlist(diagnostics), "global_model_diagnostics")
save_followup(rbindlist(lapply(c("pooled","tutorial"), function(scope)
  rbindlist(lapply(names(formulas), function(component) {
    m <- readRDS(file.path(followup_cache,paste0(scope,"_",component,".rds")))
    data.table(scope,component,term=names(fixef(m)),estimate=as.numeric(fixef(m)))
  })))), "global_fixed_effects")
message("Global pooled and published-tutorial specifications fitted.")
