# Full-tile 2015 averages in the requested global, taxon, continent and AEZ layouts.
# R_LIBS_USER="$PWD/predicts_modeling/.Rlib" Rscript predicts_modeling/run_2015_bii_tables.R
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])
setwd(dirname(normalizePath(script)))
if(dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(data.table)
setDTthreads(2)
source("code/01_config.R")
out <- file.path(output_dir, "08_2015_bii_tables")
dir.create(out,recursive=TRUE,showWarnings=FALSE)
cache <- readRDS(file.path(tmp_dir, "meeting_followup/projection_cache.rds"))
selected <- fread(file.path(output_dir, "06_meeting_followup/selected_coefficients_5_vs_8.csv"))
inference <- fread(file.path(output_dir, "06_meeting_followup/candidate_response_inference.csv"))
taxa <- c("Birds","Mammals","Reptiles","Amphibians","Plants","Invertebrates")
continents <- c("North America","South America","Africa","Europe","Asia","Oceania")
zones <- paste0("AEZ",1:18)
mask <- cache$shared_geography
stopifnot(sum(mask)==247616L,all(is.finite(cache$weights[mask])),all(cache$weights[mask]>0))
# Project from the saved numerical response coefficients, retaining all tiles.
# This deliberately reproduces the full-grid convention in the supplied values.
# Estimability flags are exported separately rather than used to remove cells.
project <- function(coefs,tx,geographic=TRUE) {
  f <- cache$fractions[mask,,drop=FALSE]
  az <- cache$aezi[mask]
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
      rowSums(terms)
    })
    answer[,taxon] <- components[[1]]*components[[2]]
  }
  stopifnot(all(is.finite(answer)))
  answer
}
tile <- list(
  Global_pooled=project(inference[scope=="pooled"],"Pooled_all_taxa",FALSE),
  Global_taxon=project(inference[scope=="global"],taxa,FALSE),
  Threshold_8=project(selected[threshold==8],taxa),
  Threshold_5=project(selected[threshold==5],taxa))
for(m in c("Global_taxon","Threshold_8","Threshold_5")) {
  cached_name <- switch(m,Global_taxon="Global_taxon",Threshold_8="AEZ8",Threshold_5="AEZ5")
  stopifnot(max(abs(tile[[m]]-cache$uncapped[[cached_name]][mask,taxa,drop=FALSE]))<1e-10)
}
stopifnot(max(abs(tile$Global_pooled-cache$uncapped$Global_pooled[mask,,drop=FALSE]))<1e-10)
weights <- cache$weights[mask]
region <- cache$continent[mask]
az <- cache$aezi[mask]
headline <- list(Global=as.numeric(tile$Global_pooled),
  `AEZ 8-study`=rowMeans(tile$Threshold_8),`AEZ 5-study`=rowMeans(tile$Threshold_5))
average <- function(x,keep=rep(TRUE,length(weights))) {
  stopifnot(length(x)==length(weights),!anyNA(keep),sum(keep)>0,all(is.finite(x[keep])))
  sum(x[keep]*weights[keep])/sum(weights[keep])
}
global <- data.table(`Coefficient Source`=c("Global coefficients","AEZ coefficients, 8-study threshold",
  "AEZ coefficients, 5-study threshold"),`Global BII`=vapply(headline,average,numeric(1)))
taxon <- rbindlist(lapply(c("Global_taxon","Threshold_8","Threshold_5"),function(m) {
  z <- as.data.table(as.list(vapply(taxa,function(t) average(tile[[m]][,t]),numeric(1))))
  z[,`Coefficient Source`:=switch(m,Global_taxon="Global",Threshold_8="AEZ 8-study",Threshold_5="AEZ 5-study")]
  setcolorder(z,c("Coefficient Source",taxa));z
}))
continental <- rbindlist(lapply(names(headline),function(m) {
  z<-as.data.table(as.list(setNames(vapply(continents,function(cn)
    average(headline[[m]],region %in% cn),numeric(1)),c("NA","SA","Africa","Europe","Asia","Oceania"))))
  z[,`Coefficient Source`:=m];setcolorder(z,c("Coefficient Source","NA","SA","Africa","Europe","Asia","Oceania"));z
}))
aez <- data.table(AEZ=zones)
for(m in names(headline)) aez[[switch(m,Global="Global Coefficients",`AEZ 8-study`="AEZ 8-study Coefficients",
  `AEZ 5-study`="AEZ 5-study Coefficients")]] <- vapply(seq_along(zones),function(i) average(headline[[m]],az==i),numeric(1))
tables <- list(global_bii=global,taxon_specific_global_bii=taxon,continent_bii=continental,aez_bii=aez)
for(n in names(tables)) fwrite(tables[[n]],file.path(out,paste0(n,".csv")))
# Coverage here is 100% of the 2015 full numerical domain, with no 2030 mask.
coverage <- rbindlist(lapply(c("Global",continents,zones),function(r) {
  keep <- if(r=="Global") rep(TRUE,length(weights)) else if(r %in% zones) az==match(r,zones) else region %in% r
  data.table(region=r,tiles=sum(keep),land_area_km2=sum(weights[keep]))
}))
fwrite(coverage,file.path(out,"tile_counts_and_area.csv"))
audit <- rbindlist(lapply(c("Global_taxon","AEZ8","AEZ5"),function(m) {
  v <- cache$surfaces[[m]][mask,taxa,drop=FALSE]
  data.table(method=m,taxon_group=c(taxa,"All six taxa"),
    share_area_with_unavailable_audited_prediction=c(vapply(taxa,function(t)
      sum(weights[!is.finite(v[,t])])/sum(weights),numeric(1)),
      sum(weights[rowSums(is.finite(v))<length(taxa)])/sum(weights)))
}))
fwrite(audit,file.path(out,"coefficient_estimability_audit.csv"))
# Zone means recover each global mean with zone land-area weights.
area <- coverage[region %in% zones,land_area_km2]
for(j in 2:4) stopifnot(abs(sum(aez[[j]]*area)/sum(area)-global[[2]][j-1])<1e-10)
writeLines(c("All checks passed.",
  "Fresh 2015 projections reproduce the uncapped sensitivity surfaces to 1e-10.",
  "Area-weighted AEZ means recover the global means.",
  "All 247,616 AEZ-covered 2015 LUH2 terrestrial tiles are included; no estimability or 2030 mask is used.",
  "Global pooled coefficients are used for aggregate geography tables; global taxon-interaction coefficients are used for the taxon-specific global row.",
  "Full numerical predictions include coefficients flagged as nonestimable in the existing audit."),file.path(out,"validation.txt"))
status <- system2("python3","code/create_2015_bii_tables.py")
if(status!=0) stop("Table report generation failed")
print(global)
print(taxon)
print(continental)
print(aez)
