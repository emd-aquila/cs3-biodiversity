models <- readRDS(model_bundle_path)
for (scope in c("pooled","tutorial")) models[[scope]] <- setNames(lapply(c("abundance","composition"),
  function(comp) readRDS(file.path(followup_cache,paste0(scope,"_",comp,".rds")))), c("abundance","composition"))
support <- fread(file.path(output_dir,"02_models/aez_landuse_taxon_comparison_support.csv"))
original <- fread(selected_responses_path)
taxa <- sort(unique(original$taxon_group))
candidates <- rbindlist(lapply(c("aez","aez_group","global"), function(scope) {
  x <- fread(file.path(output_dir,"03_coefficients",paste0("candidate_",scope,"_model_responses.csv")))
  rbindlist(lapply(c("abundance","composition"),function(component) {
    z <- x[,.(pressure_class,taxon_group,ratio=get(paste0(component,"_relative")))]
    z[,`:=`(scope=scope,component=component,
      geography=if(scope=="global") "global" else x[[scope]])]
    z
  }))
}))
candidates[,key:=paste(component,scope,geography,pressure_class,taxon_group,sep="|")]
selected <- rbindlist(lapply(c(8L,5L), function(threshold)
  rbindlist(lapply(c("abundance","composition"), function(component) {
    z <- support[,.(aez,aez_group,pressure_class,taxon_group,
      local_studies=get(paste0(component,"_n_studies")),
      taxon_local_studies=get(paste0("taxon_",component,"_n_studies")),
      climate_studies=get(paste0("group_",component,"_n_studies")),
      global_studies=get(paste0("global_",component,"_n_studies")))]
    z[,`:=`(threshold=threshold,component=component)]
    z[,scope:=fifelse(local_studies>=threshold,"aez",fifelse(climate_studies>=threshold,"aez_group","global"))]
    # Reference ratios are the defining identity 1, including in zones absent
    # from the AEZ fit. Use the global reference design for this identity only.
    z[pressure_class==reference_pressure_class,scope:="global"]
    z[,geography:=fifelse(scope=="aez",aez,fifelse(scope=="aez_group",aez_group,"global"))]
    z[,key:=paste(component,scope,geography,pressure_class,taxon_group,sep="|")]
    z
  }))))
old <- rbindlist(lapply(c("abundance","composition"),function(comp)
  original[,.(aez,pressure_class,taxon_group,component=comp,original_ratio=get(paste0(comp,"_relative")))]))
check <- merge(merge(selected[threshold==8],candidates[,.(key,ratio)],by="key"),old,
               by=c("aez","pressure_class","taxon_group","component"))
stopifnot(nrow(check)==nrow(original)*2, max(abs(check$ratio-check$original_ratio),na.rm=TRUE)<1e-7)

jobs <- unique(rbindlist(list(
  selected[,.(key,component,scope,geography,pressure_class,taxon_group)],
  candidates[scope %in% c("global","aez_group"),.(key,component,scope,geography,pressure_class,taxon_group)],
  CJ(scope=c("pooled","tutorial"),component=c("abundance","composition"),pressure_class=pressure_classes)[,
     `:=`(geography="global",taxon_group="Pooled_all_taxa")][,
     key:=paste(component,scope,geography,pressure_class,taxon_group,sep="|")]
),fill=TRUE))
results <- list(); ecology <- list()
for (scope in names(models)) for (component in c("abundance","composition")) {
  current_scope <- scope; current_component <- component
  job <- jobs[scope==current_scope & component==current_component]
  m <- models[[scope]][[component]]
  path <- file.path(followup_cache,paste0(scope,"_",component,"_inference.rds"))
  message("Auditing ",scope," ",component,": ",nrow(job)," response predictions")
  fit_path <- if (scope %in% c("pooled", "tutorial")) {
    file.path(followup_cache, paste0(scope, "_", component, ".rds"))
  } else model_bundle_path
  use_cache <- file.exists(path) && file.mtime(path) >= file.mtime(fit_path)
  if (use_cache) {
    answer <- readRDS(path)
    use_cache <- identical(sort(answer$results$key), sort(job$key))
    if (scope == "aez_group") {
      use_cache <- use_cache && !is.null(answer$ecology) && any(is.finite(answer$ecology$df))
    }
  }
  if (!use_cache) {
    answer <- infer_job(m,job,component,scope)
    frame <- as.data.table(model.frame(m))
    answer$results[,target_studies:=vapply(seq_len(.N),function(i) {
      z <- frame[as.character(pressure_class)==job$pressure_class[i]]
      if("taxon_group" %in% names(frame)) z<-z[as.character(taxon_group)==job$taxon_group[i]]
      if(current_scope %in% c("aez","aez_group")) z<-z[as.character(get(current_scope))==job$geography[i]]
      uniqueN(z$study_id)
    },integer(1))]
    if (scope=="aez_group") {
      contrasts <- CJ(pressure_class=setdiff(pressure_classes,reference_pressure_class),taxon_group=taxa)
      a <- match(paste(component,scope,"tropical",contrasts$pressure_class,contrasts$taxon_group,sep="|"),answer$results$key)
      b <- match(paste(component,scope,"temperate",contrasts$pressure_class,contrasts$taxon_group,sep="|"),answer$results$key)
      ra <- answer$results$inference_ratio[a]; rb <- answer$results$inference_ratio[b]
      H <- answer$gradients[a,,drop=FALSE]-answer$gradients[b,,drop=FALSE]
      valid <- which(is.finite(ra)&is.finite(rb))
      contrasts[,`:=`(component=component,tropical=ra,temperate=rb,
        tropical_over_temperate=ra/rb,lower95=NA_real_,upper95=NA_real_,df=NA_real_,p=NA_real_)]
      if(length(valid)) {
        tt <- linear_contrast(answer$covariance$comp$fit,vcov=answer$covariance$robust,
          contrasts=H[valid,,drop=FALSE],p_values=FALSE)
        contrast_df <- if(!is.null(tt$df)) tt$df else tt$df_Satt
        delta <- log(ra[valid]/rb[valid])
        contrasts[valid,`:=`(lower95=exp(delta-qt(.975,contrast_df)*tt$SE),
          upper95=exp(delta+qt(.975,contrast_df)*tt$SE),df=contrast_df,
          p=2*pt(-abs(delta/tt$SE),contrast_df))]
      }
      answer$ecology <- contrasts
    }
    # Sufficient statistics are deliberately not cached: the compact inference
    # result is enough to reproduce outputs and avoids a large duplicate model.
    answer$covariance <- NULL; answer$gradients <- NULL
    saveRDS(answer,path)
  }
  results[[paste(scope,component)]] <- answer$results
  if(!is.null(answer$ecology)) ecology[[component]] <- answer$ecology
  rm(answer);gc()
}
inference <- rbindlist(results,fill=TRUE)
save_followup(inference,"candidate_response_inference")
selected <- merge(selected,inference[,.(key,ratio,inference_ratio,estimable,regular,
  cluster_lower95,cluster_upper95,cluster_df,cluster_se_log_ratio,target_studies)],by="key",all.x=TRUE)
stopifnot(nrow(selected)==length(taxa)*length(pressure_classes)*18*2*2)
save_followup(selected,"selected_coefficients_5_vs_8")
save_followup(inference[scope %in% c("global","pooled","tutorial")],"global_response_coefficients")
save_followup(dcast(inference[scope=="pooled"],pressure_class~component,
  value.var=c("ratio","cluster_lower95","cluster_upper95")),"global_pooled_coefficients")

bucket_rows <- ci_buckets(selected[pressure_class!=reference_pressure_class])
save_followup(bucket_rows,"ci_bucket_assignments")
counts <- rbindlist(list(
  bucket_rows[,.(n=.N,low_df=sum(very_low_df)),by=.(threshold,component,bucket)][,counting:="All AEZ entries"],
  unique(bucket_rows,by=c("threshold","key"))[,.(n=.N,low_df=sum(very_low_df)),
    by=.(threshold,component,bucket)][,counting:="Unique selected estimates"]
))
counts[,percent:=100*n/sum(n),by=.(threshold,component,counting)]
save_followup(counts,"ci_bucket_counts")
save_followup(bucket_rows[,.(coefficients=.N,estimable=sum(estimable & regular),
  local_taxon_zero=sum(taxon_local_studies==0),low_df=sum(very_low_df),
  median_radius_pct=median(radius_pct[is.finite(radius_pct)],na.rm=TRUE)),
  by=.(threshold,component,scope)],"threshold_support_summary")

changed <- merge(selected[threshold==8],selected[threshold==5],
  by=c("aez","aez_group","pressure_class","taxon_group","component"),suffixes=c("_8","_5"))
changed[,`:=`(source_changed=scope_5!=scope_8,coefficient_change=ratio_5-ratio_8)]
save_followup(changed,"threshold_coefficient_changes")
eco <- rbindlist(ecology)
eco[,holm_p:=p.adjust(p,method="holm",n=.N)]
eco[,conclusion:=fifelse(!is.finite(tropical_over_temperate),"Not estimable",
  fifelse(df<4,"Very low effective df",
    fifelse(holm_p<.05 & upper95<1,"Tropical lower",
      fifelse(holm_p<.05 & lower95>1,"Tropical higher","Unresolved"))))]
save_followup(eco,"tropical_temperate_contrasts")
print(counts[counting=="Unique selected estimates"])
print(eco[,.(n=.N),by=.(component,conclusion)])
paths <- c(model_bundle_path,selected_responses_path,
  file.path(output_dir,"02_models/aez_landuse_taxon_comparison_support.csv"),
  list.files(code_dir,pattern="^meeting_.*[.]R$",full.names=TRUE))
save_followup(data.table(file=paths,md5=unname(tools::md5sum(paths))),"input_fingerprints")
