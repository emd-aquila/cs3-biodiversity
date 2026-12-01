# Core requested comparison uses only our models and LUH2, without an external
# benchmark raster determining the mask.
cache <- readRDS(file.path(followup_cache,"projection_cache.rds"))
tx <- c("Amphibians","Birds","Invertebrates","Mammals","Plants","Reptiles")
means <- lapply(cache$surfaces,function(x) if(ncol(x)==1) as.numeric(x) else rowMeans(x[,tx,drop=FALSE]))
common <- cache$shared_geography & Reduce(`&`,lapply(means,is.finite))
regions <- c("Global","Africa","Asia","Europe","North America","South America","Oceania","Americas")
rows <- rbindlist(lapply(regions,function(region) {
  reg <- if(region=="Global") rep(TRUE,length(common)) else if(region=="Americas")
    cache$continent %in% c("North America","South America") else cache$continent %in% region
  rbindlist(lapply(names(means),function(method) {
    original_value <- if(method %in% names(cache$legacy)) rowMeans(cache$legacy[[method]]) else means[[method]]
    all <- reg & cache$shared_geography & is.finite(original_value)
    paired <- reg & common
    data.table(region,method,year=2015,
      full_grid_numerical_bii=weighted.mean(original_value[all],cache$weights[all]),
      full_grid_uses_nonestimable_coefficients=method %in% names(cache$legacy),
      common_estimable_area_bii=weighted.mean(means[[method]][paired],cache$weights[paired]),
      common_area_coverage=sum(cache$weights[paired])/sum(cache$weights[reg & cache$shared_geography]),
      common_area_km2=sum(cache$weights[paired]))
  }))
}))
save_followup(rows,"bii_2015_core_comparison")
print(rows[region=="Global"])
