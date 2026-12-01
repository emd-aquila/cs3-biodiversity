# Targeted full variance-component refits to check the fixed-covariance
# study-deletion approximation for key findings. Not a bootstrap.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
setwd(dirname(dirname(normalizePath(script))))
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(lme4)
library(data.table)
library(estimability)
source("code/01_config.R")
source("code/uncertainty_helpers.R")
out <- file.path(output_dir,"05_uncertainty")
models <- readRDS(model_bundle_path)
u <- fread(file.path(out,"unique_response_uncertainty.csv"))
jobs <- u[robust_direction=="below_one" |
  (component=="abundance" & scope=="aez_group" & geography=="tropical" &
     pressure_class=="urban" & taxon_group=="Birds")]
results <- lapply(seq_len(nrow(jobs)),function(i) {
  j <- jobs[i]; message("Refitting after dropping influential study: ",j$key)
  m <- models[[j$scope]][[j$component]]
  d <- model.frame(m); d <- d[as.character(d$study_id)!=j$most_influential_study,]
  f <- lmer(formula(m),data=d,REML=FALSE,
    control=lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=200000)))
  new <- data.frame(pressure_class=factor(j$pressure_class,levels=levels(d$pressure_class)),
    taxon_group=factor(j$taxon_group,levels=levels(d$taxon_group)))
  if (j$component == "composition") {
    new$log10_geographic_distance <- log10(composition_distance_reference_km + 1)
  }
  if(j$scope!="global") new[[j$scope]] <- factor(j$geography,levels=levels(d[[j$scope]]))
  ref <- new;ref$pressure_class<-factor("primary_minimal",levels=levels(d$pressure_class))
  xt<-prediction_design(f,new);xr<-prediction_design(f,ref);nb<-prediction_nullspace(f)
  stopifnot(is.estble(xt,nb),is.estble(xr,nb))
  ratio<-ratio_gradient(xt[,names(fixef(f))],xr[,names(fixef(f))],fixef(f),j$component)$value
  as.data.table(list(key=j$key,study_removed=j$most_influential_study,
    original_ratio=j$published_ratio,full_refit_ratio=ratio,
    fixed_variance_min=j$leave_study_min,fixed_variance_max=j$leave_study_max,
    singular=isSingular(f),convergence=paste(f@optinfo$conv$lme4$messages,collapse="; ")))
})
fwrite(rbindlist(results),file.path(out,"targeted_full_refits.csv"))
print(rbindlist(results))
