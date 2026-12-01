# All diagnostics use the exact retained observations and transformed responses.
models <- readRDS(model_bundle_path)
metrics <- list(); zone_metrics <- list(); variance_rows <- list(); term_rows <- list()
residual_groups <- list(); calibration <- list(); plot_samples <- list()
set.seed(random_seed)
sse_r2 <- function(y,p) {
  denominator <- sum((y-mean(y))^2)
  if(length(y)<2 || denominator <= 0) return(NA_real_)
  1-sum((y-p)^2)/denominator
}
fit_stats <- function(y,p,study) {
  e <- y-p
  mse_by_study <- tapply(e^2, study, mean)
  c(r2_sse=sse_r2(y,p), rmse=sqrt(mean(e^2)), mae=mean(abs(e)),
    mean_residual=mean(e), study_equal_rmse=sqrt(mean(mse_by_study)))
}
for(component_name in c("abundance","composition")) {
  message("Diagnosing ",component_name)
  reference_frame <- model.frame(models$aez[[component_name]])
  source_data <- as.data.table(readRDS(if(component_name=="abundance") prepared_site_path else composition_pairs_path))
  source_data <- source_data[as.character(taxon_group) %in% levels(reference_frame$taxon_group)]
  # The preparation/fit preserves order, but verify identity rather than assume it.
  stopifnot(nrow(source_data)==nrow(reference_frame),
    identical(as.numeric(source_data[[names(reference_frame)[1]]]),as.numeric(reference_frame[[1]])),
    identical(as.character(source_data$study_id),as.character(reference_frame$study_id)),
    identical(as.character(source_data$aez),as.character(reference_frame$aez)))
  null_formula <- if(component_name=="abundance")
    sqrt_relative_abundance ~ 1+(1|study_id)+(1|block_id) else
    logit_similarity ~ 1+(1|study_id)+(1|target_site_id)
  # Cache keyed to the fitted bundle, not just a filename, to prevent stale refits.
  fingerprint <- unname(tools::md5sum(model_bundle_path))
  null_path <- file.path(analysis_cache,paste0("null_",component_name,".rds"))
  cached <- if(file.exists(null_path)) readRDS(null_path) else NULL
  if(is.null(cached) || !identical(cached$fingerprint,fingerprint)) {
    message("Fitting intercept-only comparison for ",component_name)
    null_model <- lmer(null_formula,data=reference_frame,REML=FALSE,
      control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=200000)))
    saveRDS(list(fingerprint=fingerprint,model=null_model),null_path)
  } else null_model <- cached$model
  model_set <- c(list(null=null_model),lapply(models,`[[`,component_name))
  for(scope_name in names(model_set)) {
    m <- model_set[[scope_name]]; frame <- model.frame(m)
    stopifnot(!isREML(m), identical(frame[[1]],reference_frame[[1]]),
      identical(as.character(frame$study_id),as.character(reference_frame$study_id)),
      identical(as.character(frame[[if(component_name=="abundance") "block_id" else "target_site_id"]]),
        as.character(reference_frame[[if(component_name=="abundance") "block_id" else "target_site_id"]])),
      all(vapply(VarCorr(m),nrow,integer(1))==1L))
    fixed <- as.numeric(predict(m,re.form=NA)); conditional <- as.numeric(fitted(m))
    y <- as.numeric(frame[[1]]); e <- y-conditional
    vfixed <- var(fixed); vrandom <- sum(vapply(VarCorr(m),function(v) v[1,1],numeric(1)))
    vresid <- sigma(m)^2; denominator <- vfixed+vrandom+vresid
    marginal <- vfixed/denominator; cond <- (vfixed+vrandom)/denominator
    # Independent implementation verification against the installed package.
    if(scope_name!="null" && requireNamespace("performance",quietly=TRUE)) {
      pkg <- performance::r2_nakagawa(m)
      stopifnot(abs(marginal-pkg$R2_marginal)<1e-7,abs(cond-pkg$R2_conditional)<1e-7)
    }
    ll <- logLik(m); dropped <- attr(getME(m,"X"),"col.dropped")
    conv <- m@optinfo$conv$lme4$messages
    stat <- data.table(scope=scope_name,component=component_name,n_observations=nobs(m),
      n_studies=uniqueN(frame$study_id),n_fixed_coefficients=length(fixef(m)),
      n_dropped_columns=length(dropped),n_likelihood_parameters=attr(ll,"df"),
      log_likelihood=as.numeric(ll),AIC=AIC(m),BIC=BIC(m),REML=isREML(m),
      singular=isSingular(m),convergence_messages=if(length(conv)) paste(conv,collapse="; ") else NA_character_,
      r2_marginal=marginal,r2_conditional=cond,
      r2_xu=1-var(e)/var(y),
      residual_variance_reduction_vs_null=1-vresid/sigma(null_model)^2,
      fixed_variance=vfixed,random_variance=vrandom,residual_variance=vresid,
      residual_skewness=mean(((e-mean(e))/sd(e))^3),
      residual_excess_kurtosis=mean(((e-mean(e))/sd(e))^4)-3,
      proportion_abs_residual_over_3_sigma=mean(abs(e/sigma(m))>3))
    for(kind in c("fixed","conditional")) {
      p <- if(kind=="fixed") fixed else conditional
      ss <- fit_stats(y,p,frame$study_id)
      for(n in names(ss)) stat[[paste0(kind,"_",n)]] <- ss[[n]]
    }
    if(requireNamespace("performance",quietly=TRUE))
      stopifnot(abs(stat$r2_xu-as.numeric(performance::r2_xu(m)))<1e-10)
    metrics[[paste(scope_name,component_name)]] <- stat
    vv <- as.data.table(as.data.frame(VarCorr(m)))
    vv[,`:=`(scope=scope_name,component=component_name)]
    variance_rows[[paste(scope_name,component_name)]] <- vv
    ff <- fixef(m,add.dropped=TRUE)
    term_rows[[paste(scope_name,component_name)]] <- data.table(scope=scope_name,
      component=component_name,term=names(ff),estimate=as.numeric(ff),dropped=is.na(ff))
    if(scope_name=="null") next
    d <- data.table(aez=as.character(source_data$aez),study=as.character(frame$study_id),
      taxon=as.character(source_data$taxon_group),pressure=as.character(source_data$pressure_class),
      observed=y,fixed=fixed,conditional=conditional,residual=e,standardized_residual=e/sigma(m))
    zm <- d[,{
      z <- data.table(n_observations=.N,n_studies=uniqueN(study),
        marginal_variance_r2=var(fixed)/(var(fixed)+vrandom+vresid),
        conditional_variance_r2=(var(fixed)+vrandom)/(var(fixed)+vrandom+vresid))
      for(kind in c("fixed","conditional")) {
        ss<-fit_stats(observed,get(kind),study)
        for(n in names(ss)) z[[paste0(kind,"_",n)]]<-ss[[n]]
      }
      z
    },by=aez]
    # Always include every zone; absent zones have n=0 and no fitted metric.
    zm <- merge(data.table(aez=aez_groups$aez),zm,by="aez",all.x=TRUE)
    zm[is.na(n_observations),`:=`(n_observations=0L,n_studies=0L)]
    zm[,`:=`(scope=scope_name,component=component_name)]
    zone_metrics[[paste(scope_name,component_name)]] <- zm
    for(group_name in c("aez","pressure","taxon")) {
      zz <- d[,.(n=.N,studies=uniqueN(study),mean_residual=mean(residual),
        sd_residual=sd(residual),rmse=sqrt(mean(residual^2)),
        proportion_over_3_sigma=mean(abs(standardized_residual)>3)),by=group_name]
      setnames(zz,group_name,"group_value")
      zz[,`:=`(group=group_name,scope=scope_name,component=component_name)]
      residual_groups[[length(residual_groups)+1L]]<-zz
    }
    cc <- d[,.(n=.N,studies=uniqueN(study),observed_mean=mean(observed),
      fixed_mean=mean(fixed),conditional_mean=mean(conditional),residual_mean=mean(residual)),
      by=.(aez,pressure)]
    cc[,`:=`(scope=scope_name,component=component_name)]
    calibration[[length(calibration)+1L]]<-cc
    # Reproducible plotting sample; metrics above always use every observation.
    sample_d <- d[, .SD[sample.int(.N,min(.N,1500L))],by=aez]
    sample_d[,`:=`(scope=scope_name,component=component_name)]
    plot_samples[[paste(scope_name,component_name)]]<-sample_d
  }
  rm(source_data,reference_frame,model_set,null_model); gc()
}
summary <- rbindlist(metrics)
summary[,`:=`(delta_AIC=AIC-min(AIC),delta_BIC=BIC-min(BIC)),by=component]
summary[,AIC_weight:=exp(-delta_AIC/2)/sum(exp(-delta_AIC/2)),by=component]
save_analysis(summary,"model_fit_metrics")
save_analysis(rbindlist(zone_metrics),"fit_metrics_by_aez")
save_analysis(rbindlist(variance_rows),"variance_components")
save_analysis(rbindlist(term_rows),"fixed_effect_coefficients")
save_analysis(rbindlist(residual_groups),"residual_summary_by_group")
save_analysis(rbindlist(calibration),"observed_fitted_by_aez_landuse")
saveRDS(rbindlist(plot_samples),file.path(analysis_cache,"diagnostic_plot_sample.rds"))
print(summary[,.(scope,component,r2_marginal,r2_conditional,r2_xu,delta_AIC,delta_BIC)])
