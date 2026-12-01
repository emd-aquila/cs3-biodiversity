inference<-fread(file.path(followup_dir,"global_response_coefficients.csv"))
published<-as.data.table(jsonlite::fromJSON(file.path(input_dir,"literature/newbold2016_jaccard_api.json"))$result$records)
published[,`:=`(newbold_composition=as.numeric(JaccardAB),
  pressure_class=c(Primary="primary_minimal",Secondary="secondary",Cropland="cropland",Pasture="pasture",Urban="urban")[LandUse])]
ours<-inference[scope=="pooled"&component=="composition",.(pressure_class,
  our_composition=ratio,our_lower95=cluster_lower95,our_upper95=cluster_upper95)]
cmp<-merge(published[,.(pressure_class,newbold_composition)],ours,by="pressure_class")
cmp[,`:=`(difference=our_composition-newbold_composition,
  caveat="Balanced Bray / primary-minimal versus asymmetric Jaccard / all primary; descriptive comparison")]
save_followup(cmp,"newbold2016_composition_comparison")

bte<-fread(file.path(repo_root,"00_biodiversity_data/bii/1970_to_2050_projections/long_data.csv"))
codes<-data.table(area_code=c("global","001-002","001-142","001-150","001-019","001-009"),
  region=c("Global","Africa","Asia","Europe","Americas","Oceania"))
bte<-merge(bte[variable=="bii"&year==2015],codes,by="area_code")
stopifnot(bte[region=="Global",.N]==5)
save_followup(bte,"nhm_bte_2015_all_scenarios")
spread<-bte[,.(bii_min=min(value,na.rm=TRUE),bii_max=max(value,na.rm=TRUE),
  scenario_spread_pp=100*(max(value,na.rm=TRUE)-min(value,na.rm=TRUE))),by=region]
save_followup(spread,"nhm_bte_scenario_spread")
nhm<-fread(file.path(followup_dir,"nhm_v211_native_summary.csv"))
benchmark<-data.table(
  source=c("Newbold et al. 2016","Hill et al. 2018 preprint","Tudge et al. 2025","NHM BTE 2021","NHM v2.1.1 2024"),
  estimate_year=c(2005L,2015L,2015L,2015L,2015L),
  bii=c(.846,.785,.6993,bte[region=="Global"&scenario=="ssp2rcp4p5messageglobiom",value],nhm[region=="Global",bii]),
  scope=c("Global","Global","Energy-crop-suitable land only","Global","Global native raster, recomputed"),
  land_data=c("Downscaled LUH1-era 2005 harmonized land use","LUH2, detailed re-curated classes",
    "LUH2 v2h 2015","0.25-degree multi-pressure projections; portal does not specify exact LUH release",
    "Independent NHM product; not verified as the same LUH2 input"),
  weighting=c("Spatial summaries in equal-area projection","Net-primary-productivity weighting",
    "Selected suitable-area mean; not a full-world mean","Cell-area weighted","Native 5-arc-minute cell-area weighted"),
  comparability=c("Historical context; different year, inputs and similarity","Same target year and LUH2 family; different weighting and model",
    "Do not compare 69.93% with an unrestricted global mean","Useful same-year aggregate benchmark; deprecated release",
    "Separate model generation; common-mask raster comparison also supplied"),
  url=c("https://doi.org/10.1126/science.aaf2201","https://doi.org/10.1101/311787",
    "https://doi.org/10.1111/1365-2664.14695","https://data.nhm.ac.uk/dataset/bii-bte",
    "https://data.nhm.ac.uk/dataset/bii-developed-by-nhm-v2-1-1-limited-release"))
save_followup(benchmark,"published_bii_benchmarks")

core<-fread(file.path(followup_dir,"bii_2015_core_comparison.csv"))
regions<-c("Global","Africa","Americas","Asia","Europe","Oceania")
table<-dcast(core[region %in% regions],region~method,value.var="full_grid_numerical_bii")
table<-merge(table,bte[scenario=="ssp2rcp4p5messageglobiom",.(region,NHM_BTE=value)],by="region",all.x=TRUE)
table<-merge(table,nhm[,.(region,NHM_v211_native=bii)],by="region",all.x=TRUE)
table<-table[match(regions,region)]
save_followup(table,"continental_bii_context_table")

# Direct global coefficient comparison, rather than a claim of exact paper replication.
global_table<-dcast(inference[scope %in% c("pooled","tutorial")],pressure_class~scope+component,value.var="ratio")
save_followup(global_table,"pooled_vs_published_tutorial_coefficients")
