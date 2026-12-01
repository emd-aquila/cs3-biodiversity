# Run from repository root. Scientific data outputs are kept separate from
# production coefficients. Requires lme4, data.table, clubSandwich, estimability.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
setwd(dirname(dirname(normalizePath(script))))
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(lme4)
library(data.table)
library(clubSandwich)
library(estimability)
source("code/01_config.R")
source("code/uncertainty_helpers.R")
setDTthreads(2)
out <- file.path(output_dir,"05_uncertainty")
dir.create(out,recursive=TRUE,showWarnings=FALSE)
models <- readRDS(model_bundle_path)
r <- fread(selected_responses_path)
r <- r[pressure_class != "primary_minimal"]
selected <- rbindlist(lapply(c("abundance","composition"),function(component) {
  z <- r[, .(aez,aez_group,pressure_class,taxon_group,component=component,
    scope=get(paste0(component,"_estimate_scope")),
    published_ratio=get(paste0(component,"_relative")),
    local_studies=get(paste0(component,"_n_studies")),
    taxon_local_studies=get(paste0("taxon_",component,"_n_studies")),
    climate_studies=get(paste0("group_",component,"_n_studies")),
    global_studies=get(paste0("global_",component,"_n_studies")))]
  z[, geography := fifelse(scope=="aez",aez,fifelse(scope=="aez_group",aez_group,"global"))]
  z[, key := paste(component,scope,geography,pressure_class,taxon_group,sep="|")]
  z
}))
all_results <- list(); diagnostics <- list(); counts <- list()
for (scope in names(models)) for (component in names(models[[scope]])) {
  message("Processing ",scope," ",component)
  m <- models[[scope]][[component]]
  frame <- as.data.table(model.frame(m))
  job_rows <- selected$scope == scope & selected$component == component
  job <- unique(selected[job_rows,
    .(key,scope,component,geography,pressure_class,taxon_group,published_ratio)])
  if (!nrow(job)) next
  new <- as.data.frame(job[,.(pressure_class,taxon_group)])
  if(scope!="global") new[[scope]] <- job$geography
  if(component=="composition") new$log10_geographic_distance <- 0
  for(n in intersect(names(new),names(frame))) if(is.factor(frame[[n]]))
    new[[n]] <- factor(new[[n]],levels=levels(frame[[n]]))
  ref <- new; ref$pressure_class <- factor("primary_minimal",levels=levels(frame$pressure_class))
  full_target <- prediction_design(m,new); full_ref <- prediction_design(m,ref)
  nullspace <- prediction_nullspace(m)
  target_ok <- is.estble(full_target,nullspace,tol=1e-8)
  ref_ok <- is.estble(full_ref,nullspace,tol=1e-8)
  contrast_ok <- is.estble(full_target-full_ref,nullspace,tol=1e-8)
  kept <- names(fixef(m)); target <- full_target[,kept,drop=FALSE]; reference <- full_ref[,kept,drop=FALSE]
  beta <- fixef(m)
  gradients <- lapply(seq_len(nrow(job)),function(i) ratio_gradient(target[i,],reference[i,],beta,component))
  job[, `:=`(target_estimable=target_ok,reference_estimable=ref_ok,contrast_estimable=contrast_ok,
    ratio_estimable=target_ok & ref_ok,
    regular_transform=vapply(gradients,`[[`,logical(1),"regular"),
    reconstructed_ratio=vapply(gradients,`[[`,numeric(1),"value"))]
  stopifnot(max(abs(job$reconstructed_ratio-job$published_ratio))<1e-7)
  G <- do.call(rbind,lapply(gradients,`[[`,"gradient"))
  comp <- compress_study_gls(m)
  robust <- vcovCR(comp$fit,cluster=comp$cluster,type="CR2")
  ii <- which(job$ratio_estimable & job$regular_transform)
  fields <- c("model_se_log_ratio","model_lower95","model_upper95","cluster_se_log_ratio",
    "cluster_df","cluster_lower95","cluster_upper95","contrast_df","contrast_p",
    "max_leave_study_change","leave_study_min","leave_study_max","leave_study_nonestimable")
  for(f in fields) job[,(f):=NA_real_]
  job[, `:=`(most_influential_study=NA_character_,leave_study_crosses_one=NA)]
  if(length(ii)) {
    ratio_tests <- linear_contrast(comp$fit,vcov=robust,contrasts=G[ii,,drop=FALSE],p_values=FALSE)
    contrasts <- target[ii,,drop=FALSE]-reference[ii,,drop=FALSE]
    difference_tests <- linear_contrast(comp$fit,vcov=robust,contrasts=contrasts,p_values=TRUE)
    se_model <- sqrt(rowSums((G[ii,,drop=FALSE] %*% as.matrix(vcov(m))) * G[ii,,drop=FALSE]))
    se_cluster <- ratio_tests$SE
    df <- ratio_tests$df
    # Actual clubSandwich output names are checked rather than guessed.
    if(is.null(df)) df <- ratio_tests$df_Satt
    stopifnot(length(df)==length(ii))
    df_contrast <- difference_tests$df
    if(is.null(df_contrast)) df_contrast <- difference_tests$df_Satt
    p <- difference_tests$p_val
    if(is.null(p)) p <- difference_tests$p_Satt
    stopifnot(length(p)==length(ii))
    value <- job$reconstructed_ratio[ii]
    job[ii, `:=`(model_se_log_ratio=se_model,
      model_lower95=exp(log(value)-qnorm(.975)*se_model),model_upper95=exp(log(value)+qnorm(.975)*se_model),
      cluster_se_log_ratio=se_cluster,cluster_df=df,
      cluster_lower95=exp(log(value)-qt(.975,df)*se_cluster),
      cluster_upper95=exp(log(value)+qt(.975,df)*se_cluster),
      contrast_df=df_contrast,contrast_p=p)]
    # Study deletion sensitivity holds the fitted variance components fixed.
    # It is not a full mixed-model refit or a nonparametric bootstrap.
    A <- crossprod(comp$Z); b <- crossprod(comp$Z,comp$response)
    leave <- matrix(NA_real_,nrow(job),length(comp$stats),dimnames=list(NULL,names(comp$stats)))
    for(j in seq_along(comp$stats)) {
      Aj <- A-comp$stats[[j]]$A; bj <- b-comp$stats[[j]]$b
      ej <- eigen((Aj+t(Aj))/2,symmetric=TRUE)
      keep <- ej$values > max(ej$values)*1e-9
      N <- ej$vectors[,!keep,drop=FALSE]
      ok <- if(ncol(N)) rowSums((target %*% N)^2)<1e-8 & rowSums((reference %*% N)^2)<1e-8 else rep(TRUE,nrow(job))
      betaj <- ej$vectors[,keep,drop=FALSE] %*% (crossprod(ej$vectors[,keep,drop=FALSE],bj)/ej$values[keep])
      et <- drop(target %*% betaj); er <- drop(reference %*% betaj)
      vals <- if(component=="abundance") et^2/er^2 else inverse_similarity(et)/inverse_similarity(er)
      if(component=="abundance") ok <- ok & et>0 & er>0
      vals[!ok | !is.finite(vals)] <- NA_real_
      leave[,j] <- vals
    }
    for(i in ii) {
      v <- leave[i,]; good <- which(is.finite(v)); if(!length(good)) next
      k <- good[which.max(abs(v[good]-job$published_ratio[i]))]
      job[i, `:=`(max_leave_study_change=max(abs(v[good]-published_ratio)),
        most_influential_study=names(comp$stats)[k],
        leave_study_min=min(v[good]),leave_study_max=max(v[good]),
        leave_study_nonestimable=sum(!is.finite(v)),
        leave_study_crosses_one=any((v[good]>1)!=(published_ratio>1)))]
    }
  }
  # Actual taxon/land-use coverage in the model at its selected geography.
  for(i in seq_len(nrow(job))) {
    z <- frame[as.character(taxon_group)==job$taxon_group[i]]
    if(scope!="global") z <- z[as.character(get(scope))==job$geography[i]]
    zt <- z[as.character(pressure_class)==job$pressure_class[i]]
    zr <- z[as.character(pressure_class)=="primary_minimal"]
    job[i, `:=`(source_taxon_target_studies=uniqueN(zt$study_id),
                 source_taxon_reference_studies=uniqueN(zr$study_id))]
  }
  diagnostics[[paste(scope,component)]] <- data.table(scope,component,
    observations=nobs(m),studies=uniqueN(frame$study_id),fixed_columns=length(beta),
    dropped_columns=length(attr(getME(m,"X"),"col.dropped")),
    singular=isSingular(m),beta_reconstruction_error=comp$beta_error,
    covariance_reconstruction_error=comp$covariance_error)
  all_results[[paste(scope,component)]] <- job
  counts[[paste(scope,component)]] <- frame[,.(observations=.N,studies=uniqueN(study_id)),
    by=.(pressure_class,taxon_group)][,`:=`(scope=scope,component=component)]
  fwrite(job,file.path(out,paste0(scope,"_",component,"_unique.csv")))
  rm(comp,robust);gc()
}
unique_results <- rbindlist(all_results,fill=TRUE)
# One family across BOTH components and all distinct selected source responses.
# Repeated AEZ copies of a pooled response are tested once. Non-estimable rows
# remain in the family size conservatively, but receive no p-value themselves.
unique_results[, holm_p := p.adjust(contrast_p,method="holm",n=.N)]
unique_results[, interval_status := fifelse(!ratio_estimable,"not_estimable",
  fifelse(!regular_transform,"nonregular_transform",fifelse(cluster_lower95>1,"above_one",
    fifelse(cluster_upper95<1,"below_one","includes_one"))))]
unique_results[, reliable_df := is.finite(cluster_df) & cluster_df>=4 & is.finite(contrast_df) & contrast_df>=4]
unique_results[, `:=`(inference_ratio=fifelse(ratio_estimable & regular_transform,published_ratio,NA_real_),
  extrapolated_taxon_target=source_taxon_target_studies==0,
  simultaneous_lower=exp(log(published_ratio)-qt(1-.05/(2*.N),cluster_df)*cluster_se_log_ratio),
  simultaneous_upper=exp(log(published_ratio)+qt(1-.05/(2*.N),cluster_df)*cluster_se_log_ratio))]
unique_results[, robust_direction := fifelse(!ratio_estimable,"not_estimable",
  fifelse(!regular_transform,"nonregular_transform",fifelse(!reliable_df,"very_low_effective_df",
    fifelse(holm_p<.05 & cluster_lower95>1,"above_one",
      fifelse(holm_p<.05 & cluster_upper95<1,"below_one","not_resolved")))))]
fwrite(unique_results,file.path(out,"unique_response_uncertainty.csv"))
joined <- merge(selected,unique_results[,setdiff(names(unique_results),c("scope","component","geography","pressure_class","taxon_group","published_ratio")),with=FALSE],by="key",all.x=TRUE)
setorder(joined,component,aez,pressure_class,taxon_group)
fwrite(joined,file.path(out,"coefficient_uncertainty.csv"))
fwrite(rbindlist(diagnostics),file.path(out,"model_audit.csv"))
fwrite(rbindlist(counts),file.path(out,"model_taxon_landuse_coverage.csv"))
summary <- joined[,.(coefficients=.N,previously_above_one=sum(published_ratio>1),
  nonestimable=sum(!ratio_estimable),above_one_nonestimable=sum(published_ratio>1 & !ratio_estimable),
  above_one_supported=sum(robust_direction=="above_one"),below_one_supported=sum(robust_direction=="below_one"),
  unresolved=sum(robust_direction=="not_resolved"),low_df=sum(robust_direction=="very_low_effective_df")),by=component]
fwrite(summary,file.path(out,"summary.csv"))
aez_summary <- joined[,.(previously_above_one=sum(published_ratio>1),
  above_one_nonestimable=sum(published_ratio>1 & !ratio_estimable),
  above_one_supported=sum(robust_direction=="above_one"),
  below_one_supported=sum(robust_direction=="below_one")),by=.(aez,component)]
aez_summary<-aez_summary[order(as.integer(sub("AEZ","",aez)),component)]
fwrite(aez_summary,file.path(out,"aez_summary.csv"))
writeLines(capture.output(sessionInfo()),file.path(out,"session_info.txt"))
input_paths <- c(model_bundle_path, selected_responses_path)
fwrite(data.table(file=input_paths,md5=unname(tools::md5sum(input_paths))),file.path(out,"input_fingerprints.csv"))
writeLines(c("# Uncertainty results", "",markdown_table(summary),"",markdown_table(aez_summary)),file.path(out,"summary.md"))
print(summary)
print(unique_results[,.(n=.N),by=.(component,robust_direction)])
