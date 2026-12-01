# Import only the reusable readers; never execute the production projections.
for (expr in parse(file.path(code_dir,"05_project_luh2.R"))) {
  if (is.call(expr) && identical(expr[[1]],as.name("<-")) &&
      as.character(expr[[2]]) %in% c("luh2_layer","read_luh2_fractions","make_context_rasters")) eval(expr)
}
selected <- fread(file.path(followup_dir,"selected_coefficients_5_vs_8.csv"))
inference <- fread(file.path(followup_dir,"candidate_response_inference.csv"))
taxa <- sort(unique(selected$taxon_group))
landuses <- projection_pressure_classes
message("Reading LUH2 2015 and the shared geographic grid")
luh <- read_luh2_fractions(2015L)
template <- luh$fractions[[1]]
context <- make_context_rasters(template)
fractions <- values(luh$fractions,mat=TRUE)
weights <- values(terra::sds(luh2_static_path)[["carea"]]*luh$land_fraction,mat=FALSE)
aezi <- values(context$aez,mat=FALSE)
continent_code <- values(context$continent,mat=FALSE)
continent <- context$continent_lookup$continent[match(continent_code,context$continent_lookup$continent_code)]
base <- is.finite(weights)&weights>0&rowSums(is.finite(fractions))==length(landuses)
shared_geography <- base & is.finite(aezi)
stopifnot(max(abs(rowSums(fractions[base,,drop=FALSE])-1))<1e-7)

project_coefficients <- function(z, value_col="inference_ratio", taxon_names=taxa, geography=TRUE,
                                 cap_similarity=TRUE) {
  out <- matrix(NA_real_,nrow(fractions),length(taxon_names),dimnames=list(NULL,taxon_names))
  for (taxon in taxon_names) {
    components <- lapply(c("abundance","composition"),function(comp) {
      coefficients <- matrix(NA_real_,18,length(landuses))
      for(j in seq_along(landuses)) {
        zz <- z[taxon_group==taxon & component==comp & pressure_class==landuses[j]]
        if(geography) coefficients[,j] <- zz[[value_col]][match(aez_groups$aez,zz$aez)]
        else {
          stopifnot(nrow(zz)==1)
          coefficients[,j] <- zz[[value_col]]
        }
      }
      if (comp == "composition" && cap_similarity) coefficients <- pmin(coefficients, 1)
      if(geography) cell_coef <- coefficients[aezi,,drop=FALSE]
      else cell_coef <- coefficients[rep(1L,nrow(fractions)),,drop=FALSE]
      # No estimate is required for a genuinely absent land use.
      term <- fractions * cell_coef
      term[is.finite(fractions)&fractions<=1e-12] <- 0
      ans <- rowSums(term)
      ans[!base] <- NA_real_
      ans
    })
    out[,taxon] <- components[[1]] * components[[2]]
  }
  out
}
surfaces <- list(
  AEZ8=project_coefficients(selected[threshold==8]),
  AEZ5=project_coefficients(selected[threshold==5]),
  Global_taxon=project_coefficients(inference[scope=="global"],geography=FALSE),
  Global_pooled=project_coefficients(inference[scope=="pooled"],taxon_names="Pooled_all_taxa",geography=FALSE),
  Tutorial=project_coefficients(inference[scope=="tutorial"],taxon_names="Pooled_all_taxa",geography=FALSE))
legacy <- list(
  AEZ8=project_coefficients(selected[threshold==8],value_col="ratio"),
  AEZ5=project_coefficients(selected[threshold==5],value_col="ratio"),
  Global_taxon=project_coefficients(inference[scope=="global"],value_col="ratio",geography=FALSE))
uncapped <- list(
  AEZ8=project_coefficients(selected[threshold==8],value_col="ratio",cap_similarity=FALSE),
  AEZ5=project_coefficients(selected[threshold==5],value_col="ratio",cap_similarity=FALSE),
  Global_taxon=project_coefficients(inference[scope=="global"],value_col="ratio",geography=FALSE,cap_similarity=FALSE),
  Global_pooled=project_coefficients(inference[scope=="pooled"],taxon_names="Pooled_all_taxa",
                                     geography=FALSE,cap_similarity=FALSE))

# NHM v2.1.1 is a separately calibrated benchmark, not a projection of our model.
# Aggregate its nine 5-arc-minute cells to a LUH2 cell with native cell-area weights.
nhm_path <- file.path(repo_root,"00_biodiversity_data/bii/v2_1_1/extracted/bii-2015_v2-1-1.tif")
nhm <- rast(nhm_path)/100
nr <- as.numeric(terra::global(nhm,range,na.rm=TRUE)[1,])
stopifnot(nr[1]>=0,nr[2]<=1.000001)
native_area <- cellSize(nhm,unit="km")
nhm_weights <- ifel(is.na(nhm),NA,native_area)
nhm_coarse <- aggregate(nhm*nhm_weights,fact=3,fun="sum",na.rm=TRUE)/
  aggregate(nhm_weights,fact=3,fun="sum",na.rm=TRUE)
stopifnot(compareGeom(nhm_coarse,template,stopOnError=FALSE))
nhm_values <- values(nhm_coarse,mat=FALSE)

regional_summary <- function(value, mask, method, comparison, taxon_set) {
  # Coverage denominator is the full AEZ-covered LUH2 terrestrial area in EACH region.
  # Report broader pooled-native rows separately below.
  continent_names <- c("Africa","Asia","Europe","North America","South America","Oceania")
  region_masks <- c(list(Global=rep(TRUE,length(base))),setNames(lapply(continent_names,function(n) !is.na(continent)&continent==n),continent_names),
    list(Americas=!is.na(continent)&continent %in% c("North America","South America")))
  rbindlist(lapply(names(region_masks),function(region) {
    reg <- region_masks[[region]]
    denominator <- if(comparison=="All LUH2 land") base else shared_geography
    keep <- mask & reg & is.finite(value)
    area <- sum(weights[keep])
    data.table(method,comparison,taxon_set,region,year=2015,
      bii=if(area>0) weighted.mean(value[keep],weights[keep]) else NA_real_,
      bii_capped=if(area>0) weighted.mean(pmin(1,pmax(0,value[keep])),weights[keep]) else NA_real_,
      area_km2=area,coverage=area/sum(weights[denominator & reg]),cells=sum(keep))
  }))
}
summaries <- list()
common_masks <- list()
for (taxon_set in c("Six taxa","Birds, invertebrates, plants")) {
  tx <- if(taxon_set=="Six taxa") taxa else c("Birds","Invertebrates","Plants")
  means <- lapply(surfaces,function(m) if(ncol(m)==1) as.numeric(m) else rowMeans(m[,tx,drop=FALSE]))
  common <- shared_geography & Reduce(`&`,lapply(means,is.finite)) & is.finite(nhm_values)
  common_masks[[taxon_set]] <- common
  for(method in names(means)) summaries[[length(summaries)+1L]] <- regional_summary(
    means[[method]],common,method,"Common area including NHM",taxon_set)
  summaries[[length(summaries)+1L]] <- regional_summary(nhm_values,common,"NHM_v2.1.1","Common area including NHM",taxon_set)
  for(method in names(means)) summaries[[length(summaries)+1L]] <- regional_summary(
    means[[method]],shared_geography,method,"All supported AEZ land",taxon_set)
}
for(method in names(legacy)) summaries[[length(summaries)+1L]] <- regional_summary(
  rowMeans(legacy[[method]]),shared_geography,method,"Legacy numerical (includes nonestimable coefficients)","Six taxa")
for(method in c("Global_pooled","Tutorial")) summaries[[length(summaries)+1L]] <- regional_summary(
  as.numeric(surfaces[[method]]),base,method,"All LUH2 land","Pooled")
summaries[[length(summaries)+1L]] <- regional_summary(nhm_values,shared_geography,"NHM_v2.1.1","All supported AEZ land","Published aggregate")
summary <- rbindlist(summaries)
save_followup(summary,"bii_2015_comparisons")

# Verify the old eight-study numerical projection before interpreting differences.
previous <- fread(file.path(projection_dir,"global_bii_summary.csv"))[
  year==2015 & taxon_group=="Overall_equal_taxa",bii_unbounded]
reproduced <- summary[method=="AEZ8" & comparison=="Legacy numerical (includes nonestimable coefficients)" & region=="Global",bii]
stopifnot(length(previous)==1L,length(reproduced)==1L,abs(previous-reproduced)<1e-7)

# Native-resolution NHM area summary has a different mask and is labelled separately.
country_vector <- vect(country_shapefile_path)
cn <- c("Africa","Asia","Europe","North America","South America","Oceania")
country_vector$region_code <- match(as.character(country_vector$CONTINENT),cn)
native_cont <- rasterize(country_vector,nhm,field="region_code",touches=TRUE)
nv <- values(nhm,mat=FALSE); nw <- values(native_area,mat=FALSE); nc <- values(native_cont,mat=FALSE)
native_rows <- rbindlist(lapply(c("Global",cn,"Americas"),function(region) {
  ok <- is.finite(nv)&is.finite(nw)&nw>0
  if(region=="Americas") ok<-ok & nc %in% match(c("North America","South America"),cn)
  else if(region!="Global") ok<-ok & nc %in% match(region,cn)
  data.table(method="NHM_v2.1.1",region,year=2015,bii=weighted.mean(nv[ok],nw[ok]),
    area_km2=sum(nw[ok]),cells=sum(ok),weighting="Native NHM cell area; its own raster mask")
}))
save_followup(native_rows,"nhm_v211_native_summary")

bte <- fread(file.path(repo_root,"00_biodiversity_data/bii/1970_to_2050_projections/long_data.csv"))
codes <- data.table(area_code=c("global","001-002","001-142","001-150","001-019","001-009"),
                    region=c("Global","Africa","Asia","Europe","Americas","Oceania"))
bte <- merge(bte[variable=="bii"&year==2015],codes,by="area_code")
save_followup(bte,"nhm_bte_2015_all_scenarios")
save_followup(bte[,.(bii_min=min(value,na.rm=TRUE),bii_max=max(value,na.rm=TRUE),
  scenario_spread_pp=100*(max(value,na.rm=TRUE)-min(value,na.rm=TRUE))),by=region],"nhm_bte_scenario_spread")

for(method in names(surfaces)) {
  v <- if(ncol(surfaces[[method]])==1) as.numeric(surfaces[[method]]) else rowMeans(surfaces[[method]])
  r <- template; values(r)<-v
  writeRaster(r,file.path(followup_dir,paste0("bii_2015_",method,".tif")),overwrite=TRUE)
}
cache <- list(summary=summary,surfaces=surfaces,legacy=legacy,uncapped=uncapped,weights=weights,aezi=aezi,
  continent=continent,nhm=nhm_values,base=base,shared_geography=shared_geography,
  common_masks=common_masks,fractions=fractions)
saveRDS(cache,file.path(followup_cache,"projection_cache.rds"))
print(summary[region=="Global",.(method,comparison,taxon_set,bii,coverage)])
message("Projected all specifications and checked reproduction of the legacy eight-study result")
