# Separate sensitivity using the standard GTAP split (AEZ1-6 tropical;
# AEZ7-18 non-tropical). Production models and BII maps are not replaced.
original_models <- readRDS(model_bundle_path)
climate_results <- list(); diagnostics <- list()
for(component in c("abundance","composition")) {
  dat <- as.data.table(model.frame(original_models$aez[[component]]))
  dat[,aez_group:=factor(ifelse(as.integer(sub("AEZ","",as.character(aez)))<=6,
    "tropical","non_tropical"),levels=c("tropical","non_tropical"))]
  f <- if(component=="abundance") sqrt_relative_abundance ~ pressure_class*aez_group+
    pressure_class*taxon_group+(1|study_id)+(1|block_id) else
      logit_similarity ~ pressure_class*aez_group+pressure_class*taxon_group+
        log10_geographic_distance+(1|study_id)+(1|target_site_id)
  path <- file.path(followup_cache,paste0("gtap_tropical_",component,".rds"))
  if(file.exists(path) && file.mtime(path) >= file.mtime(model_bundle_path)) m<-readRDS(path) else {
    message("Fitting GTAP tropical/non-tropical ",component," sensitivity")
    m<-fit_lmer(f,dat,paste("GTAP tropical/non-tropical",component));saveRDS(m,path)
  }
  job <- CJ(geography=c("tropical","non_tropical"),pressure_class=pressure_classes,
            taxon_group=levels(dat$taxon_group))
  job[,`:=`(component=component,scope="aez_group")]
  job[,key:=paste(component,scope,geography,pressure_class,taxon_group,sep="|")]
  answer<-infer_job(m,job,component,"aez_group")
  save_followup(answer$results,paste0("gtap_tropical_",component,"_responses"))
  comparisons<-CJ(pressure_class=setdiff(pressure_classes,reference_pressure_class),taxon_group=levels(dat$taxon_group))
  a<-match(paste(component,"aez_group","tropical",comparisons$pressure_class,comparisons$taxon_group,sep="|"),job$key)
  b<-match(paste(component,"aez_group","non_tropical",comparisons$pressure_class,comparisons$taxon_group,sep="|"),job$key)
  ra<-answer$results$inference_ratio[a];rb<-answer$results$inference_ratio[b]
  H<-answer$gradients[a,,drop=FALSE]-answer$gradients[b,,drop=FALSE]
  valid<-which(is.finite(ra)&is.finite(rb))
  comparisons[,`:=`(component=component,tropical=ra,non_tropical=rb,
    tropical_over_non_tropical=ra/rb,lower95=NA_real_,upper95=NA_real_,df=NA_real_,p=NA_real_)]
  tests<-linear_contrast(answer$covariance$comp$fit,vcov=answer$covariance$robust,
    contrasts=H[valid,,drop=FALSE],p_values=FALSE)
  dfs<-if(!is.null(tests$df)) tests$df else tests$df_Satt
  delta<-log(ra[valid]/rb[valid])
  comparisons[valid,`:=`(lower95=exp(delta-qt(.975,dfs)*tests$SE),
    upper95=exp(delta+qt(.975,dfs)*tests$SE),df=dfs,p=2*pt(-abs(delta/tests$SE),dfs))]
  climate_results[[component]]<-comparisons
  conv<-m@optinfo$conv$lme4$messages
  diagnostics[[component]]<-data.table(component,n=nobs(m),singular=isSingular(m),
    convergence=if(length(conv))paste(conv,collapse="; ") else NA_character_)
}
e<-rbindlist(climate_results)
e[,holm_p:=p.adjust(p,method="holm",n=.N)]
e[,conclusion:=fifelse(!is.finite(tropical_over_non_tropical),"Not estimable",
  fifelse(df<4,"Very low effective df",fifelse(holm_p<.05&upper95<1,"Tropical lower",
    fifelse(holm_p<.05&lower95>1,"Tropical higher","Unresolved"))))]
save_followup(e,"gtap_tropical_non_tropical_contrasts")
save_followup(rbindlist(diagnostics),"gtap_tropical_model_diagnostics")
sites<-as.data.table(readRDS(prepared_site_path))
audit<-sites[,.(sites=.N,studies=uniqueN(study_id),median_latitude=median(latitude),
  proportion_within_geographic_tropics=mean(abs(latitude)<=23.436)),by=aez]
audit[,gtap_group:=fifelse(as.integer(sub("AEZ","",aez))<=6,"tropical",
  fifelse(as.integer(sub("AEZ","",aez))<=12,"temperate","boreal"))]
audit<-merge(audit,aez_groups,by="aez")
setorder(audit,aez)
save_followup(audit,"aez_climate_label_audit")
selected<-fread(file.path(followup_dir,"selected_coefficients_5_vs_8.csv"))[
  pressure_class!=reference_pressure_class]
selected[,gtap_group:=fifelse(as.integer(sub("AEZ","",aez))<=6,"tropical",
  fifelse(as.integer(sub("AEZ","",aez))<=12,"temperate","boreal"))]
summary<-selected[,.(n=.N,estimable=sum(is.finite(inference_ratio)),
  direct=sum(scope=="aez"),median=median(inference_ratio,na.rm=TRUE)),
  by=.(threshold,component,gtap_group,pressure_class)]
save_followup(summary,"aez_ecological_descriptive_summary")
print(e[,.(estimable=sum(is.finite(tropical_over_non_tropical)),
  tropical_lower=sum(tropical_over_non_tropical<1,na.rm=TRUE),
  holm_supported=sum(holm_p<.05,na.rm=TRUE)),by=component])
