# Same full-tile 2015 workflow, changing only composition response ratios > 1.
# Run from the repository root: Rscript predicts_modeling/run_composition_cap_test.R
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])
setwd(dirname(normalizePath(script)))
if(dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(data.table)
setDTthreads(2)
source("code/01_config.R")
out <- file.path(output_dir, "09_2015_bii_composition_capped")
delta_dir <- file.path(output_dir, "delta")
uncapped_dir <- file.path(output_dir, "08_2015_bii_tables")
for(d in c(out,delta_dir)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
cache <- readRDS(file.path(tmp_dir, "meeting_followup/projection_cache.rds"))
selected <- fread(file.path(output_dir, "06_meeting_followup/selected_coefficients_5_vs_8.csv"))
inference <- fread(file.path(output_dir, "06_meeting_followup/candidate_response_inference.csv"))
taxa <- c("Birds","Mammals","Reptiles","Amphibians","Plants","Invertebrates")
continents <- c("North America","South America","Africa","Europe","Asia","Oceania")
zones <- paste0("AEZ",1:18)
mask <- cache$shared_geography
weights <- cache$weights[mask]
region <- cache$continent[mask]
az <- cache$aezi[mask]
f <- cache$fractions[mask,,drop=FALSE]
stopifnot(sum(mask)==247616L,all(is.finite(weights)),all(weights>0),
  all(is.finite(f)),all(f>=0),max(abs(rowSums(f)-1))<1e-10)
inputs <- list(Global_pooled=inference[scope=="pooled"],
  Global_taxon=inference[scope=="global"],
  Threshold_8=selected[threshold==8],Threshold_5=selected[threshold==5])
capped_inputs <- lapply(inputs,function(x) {
  z <- copy(x)
  stopifnot(all(is.finite(z$ratio)),all(z$ratio>=0))
  z[component=="composition",ratio:=pmin(1,ratio)]
  stopifnot(identical(z[component=="abundance"],x[component=="abundance"]),
    all(z[component=="composition",ratio]<=1))
  z
})
project <- function(coefs,tx,geographic=TRUE) {
  answer <- matrix(NA_real_,nrow(f),length(tx),dimnames=list(NULL,tx))
  for(taxon in tx) {
    components <- lapply(c("abundance","composition"),function(comp) {
      lookup <- matrix(NA_real_,18,ncol(f))
      for(j in seq_len(ncol(f))) {
        z <- coefs[taxon_group==taxon & component==comp & pressure_class==colnames(f)[j]]
        if(geographic) {
          stopifnot(nrow(z)==18L,!anyDuplicated(z$aez))
          lookup[,j] <- z$ratio[match(zones,z$aez)]
        } else {
          stopifnot(nrow(z)==1L)
          lookup[,j] <- z$ratio
        }
      }
      terms <- f*lookup[az,,drop=FALSE]
      terms[f<=1e-12] <- 0
      value <- rowSums(terms)
      if(comp=="composition" && all(coefs[component==comp,ratio]<=1))
        stopifnot(all(value<=1+1e-10))
      value
    })
    answer[,taxon] <- components[[1]]*components[[2]]
  }
  stopifnot(all(is.finite(answer)))
  answer
}
project_all <- function(x) list(
  Global_pooled=project(x$Global_pooled,"Pooled_all_taxa",FALSE),
  Global_taxon=project(x$Global_taxon,taxa,FALSE),
  Threshold_8=project(x$Threshold_8,taxa),
  Threshold_5=project(x$Threshold_5,taxa))
original <- project_all(inputs)
capped <- project_all(capped_inputs)
for(m in names(original)) stopifnot(all(capped[[m]]<=original[[m]]+1e-12))
for(m in c("Global_taxon","Threshold_8","Threshold_5")) {
  cached_name <- switch(m,Global_taxon="Global_taxon",Threshold_8="AEZ8",Threshold_5="AEZ5")
  stopifnot(max(abs(original[[m]]-cache$uncapped[[cached_name]][mask,taxa,drop=FALSE]))<1e-10,
            max(abs(capped[[m]]-cache$legacy[[cached_name]][mask,taxa,drop=FALSE]))<1e-10)
}
stopifnot(max(abs(original$Global_pooled-cache$uncapped$Global_pooled[mask,,drop=FALSE]))<1e-10,
          max(abs(capped$Global_pooled-cache$surfaces$Global_pooled[mask,,drop=FALSE]))<1e-10)
average <- function(x,keep=rep(TRUE,length(weights))) {
  stopifnot(length(x)==length(weights),!anyNA(keep),sum(keep)>0,all(is.finite(x[keep])))
  sum(x[keep]*weights[keep])/sum(weights[keep])
}
make_tables <- function(tile) {
  headline <- list(Global=as.numeric(tile$Global_pooled),
    `AEZ 8-study`=rowMeans(tile$Threshold_8),`AEZ 5-study`=rowMeans(tile$Threshold_5))
  global <- data.table(`Coefficient Source`=c("Global coefficients","AEZ coefficients, 8-study threshold",
    "AEZ coefficients, 5-study threshold"),`Global BII`=vapply(headline,average,numeric(1)))
  taxon <- rbindlist(lapply(c("Global_taxon","Threshold_8","Threshold_5"),function(m) {
    z <- as.data.table(as.list(vapply(taxa,function(t) average(tile[[m]][,t]),numeric(1))))
    z[,`Coefficient Source`:=switch(m,Global_taxon="Global",Threshold_8="AEZ 8-study",Threshold_5="AEZ 5-study")]
    setcolorder(z,c("Coefficient Source",taxa));z
  }))
  continental <- rbindlist(lapply(names(headline),function(m) {
    z <- as.data.table(as.list(setNames(vapply(continents,function(cn)
      average(headline[[m]],region %in% cn),numeric(1)),c("NA","SA","Africa","Europe","Asia","Oceania"))))
    z[,`Coefficient Source`:=m]
    setcolorder(z,c("Coefficient Source","NA","SA","Africa","Europe","Asia","Oceania"));z
  }))
  aez <- data.table(AEZ=zones)
  for(m in names(headline)) aez[[switch(m,Global="Global Coefficients",`AEZ 8-study`="AEZ 8-study Coefficients",
    `AEZ 5-study`="AEZ 5-study Coefficients")]] <- vapply(1:18,function(i) average(headline[[m]],az==i),numeric(1))
  area <- vapply(1:18,function(i) sum(weights[az==i]),numeric(1))
  for(j in 2:4) stopifnot(abs(sum(aez[[j]]*area)/sum(area)-global[[2]][j-1])<1e-10)
  list(global_bii=global,taxon_specific_global_bii=taxon,continent_bii=continental,aez_bii=aez)
}
original_tables <- make_tables(original)
capped_tables <- make_tables(capped)
for(n in names(capped_tables)) {
  # Preserve the literal NA (North America) header rather than treating it as missing.
  saved <- fread(file.path(uncapped_dir,paste0(n,".csv")),na.strings=NULL)
  base <- original_tables[[n]]
  if(!identical(names(saved),names(base)))
    stop(n, ": saved columns [",paste(names(saved),collapse=", "),"] differ from projected columns [",
      paste(names(base),collapse=", "),"]")
  stopifnot(identical(names(saved),names(base)),identical(saved[[1]],base[[1]]),
    max(abs(as.matrix(saved[,-1])-as.matrix(base[,-1])))<1e-10)
  fwrite(capped_tables[[n]],file.path(out,paste0(n,".csv")))
  # Capped minus the saved original: a negative delta means lower capped BII.
  delta <- copy(saved)
  for(j in 2:ncol(delta)) {
    delta[[j]] <- capped_tables[[n]][[j]]-saved[[j]]
    delta[[j]][abs(delta[[j]])<1e-12] <- 0
  }
  stopifnot(all(as.matrix(delta[,-1])<=1e-10))
  fwrite(delta,file.path(delta_dir,paste0(n,"_delta.csv")))
  pp <- copy(delta)
  for(j in 2:ncol(pp)) pp[[j]] <- 100*pp[[j]]
  fwrite(pp,file.path(delta_dir,paste0(n,"_delta_pp.csv")))
}
base_global <- fread(file.path(uncapped_dir,"global_bii.csv"))
comparison <- data.table(`Coefficient Source`=base_global[[1]],
  `Original BII`=base_global[[2]],`Composition-capped BII`=capped_tables$global_bii[[2]])
comparison[,`:=`(`Delta (capped minus original)`=`Composition-capped BII`-`Original BII`,
  `Delta (percentage points)`=100*(`Composition-capped BII`-`Original BII`),
  `Relative change`=(`Composition-capped BII`-`Original BII`)/`Original BII`)]
fwrite(comparison,file.path(delta_dir,"global_bii_comparison.csv"))
audit <- rbindlist(lapply(names(inputs),function(m) {
  x <- inputs[[m]]
  data.table(method=m,aez=if("aez" %in% names(x)) x$aez else NA_character_,
    scope=x$scope,geography=x$geography,taxon_group=x$taxon_group,component=x$component,
    pressure_class=x$pressure_class,original_ratio=x$ratio,capped_ratio=capped_inputs[[m]]$ratio,
    changed=x$ratio!=capped_inputs[[m]]$ratio,estimable=x$estimable)
}))
fwrite(audit,file.path(out,"coefficient_cap_audit.csv"))
impact <- rbindlist(lapply(names(original),function(m) rbindlist(lapply(colnames(original[[m]]),function(t) {
  difference <- original[[m]][,t]-capped[[m]][,t]
  data.table(method=m,taxon_group=t,tiles_changed=sum(difference>1e-12),
    share_land_area_changed=sum(weights[difference>1e-12])/sum(weights),
    original_bii=average(original[[m]][,t]),capped_bii=average(capped[[m]][,t]),
    delta_pp=-100*average(difference))
}))))
fwrite(impact,file.path(out,"tile_impact_by_method_taxon.csv"))
for(n in c("tile_counts_and_area.csv","coefficient_estimability_audit.csv")) {
  stopifnot(file.copy(file.path(uncapped_dir,n),file.path(out,n),overwrite=TRUE))
}
input_paths <- c(file.path(tmp_dir,"meeting_followup/projection_cache.rds"),
  file.path(output_dir,"06_meeting_followup/selected_coefficients_5_vs_8.csv"),
  file.path(output_dir,"06_meeting_followup/candidate_response_inference.csv"),
  file.path(uncapped_dir,paste0(names(capped_tables),".csv")),
  "run_composition_cap_test.R")
fwrite(data.table(path=input_paths,md5=unname(tools::md5sum(input_paths))),file.path(out,"input_manifest.csv"))
writeLines(c("All checks passed.",
  "Uncapped reprojection reproduces cached tile surfaces and every original table to 1e-10.",
  "Only composition response ratios above 1 change; abundance rows are identical.",
  "Composition coefficients and resulting tile composition sums are at most 1.",
  "Every capped taxon/tile BII is at most its uncapped value. BII itself is not capped.",
  "Same 247,616 tiles, land fractions, areas, taxon weights and coefficient selections.",
  "Area-weighted AEZ means recover global means in both runs.",
  "All four delta layouts are capped minus saved original. _pp files multiply by 100.",
  "Negative delta means capped BII is lower. Differences below 1e-12 on the 0-1 scale are numerical zero.",
  "Original outputs are read only. No model refitting or confidence-interval recapping.",
  "The original full numerical convention retains nonestimable coefficients."),file.path(out,"validation.txt"))
print(comparison)
print(audit[,.(coefficients=.N,composition_coefficients=sum(component=="composition"),
  capped_coefficients=sum(changed)),by=method])
