# Scientific invariants and independent regression checks for the new analyses.
script<-sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
setwd(dirname(dirname(normalizePath(script))))
source("code/00_libraries.R");source("code/01_config.R");source("code/02_helpers.R")
source("code/uncertainty_helpers.R");source("code/meeting_helpers.R")
followup_dir<-file.path(output_dir,"06_meeting_followup")
setDTthreads(2)
checks<-character()
pass<-function(x) {checks<<-c(checks,x);message("PASS: ",x)}

# Check the actual saved cohorts, support and output rows at the GTAP boundaries.
bands <- setNames(rep(c("tropical", "temperate", "boreal"), each=6L), paste0("AEZ", 1:18))
site <- as.data.table(readRDS(prepared_site_path))
pairs <- as.data.table(readRDS(composition_pairs_path))
selected <- fread(file.path(followup_dir, "selected_coefficients_5_vs_8.csv"))
for (tab in list(site, pairs, selected)) {
  expected <- unname(bands[as.character(tab$aez)])
  stopifnot(!anyNA(expected), identical(as.character(tab$aez_group), expected))
}
stopifnot(setequal(selected$aez, names(bands)))
ref_studies <- site[pressure_class == reference_pressure_class, unique(study_id)]
for (part in c("abundance", "composition")) {
  data <- if (part == "abundance") site[study_id %chin% ref_studies] else pairs
  counts <- data[, .(n=uniqueN(study_id)), by=.(aez_group, pressure_class)]
  rows <- counts[selected[component == part], on=.(aez_group, pressure_class)]
  rows[is.na(n), n := 0L]
  stopifnot(all(rows$climate_studies == rows$n))
  rows <- rows[pressure_class != reference_pressure_class]
  expected <- with(rows, ifelse(local_studies >= threshold, "aez",
                    ifelse(n >= threshold, "aez_group", "global")))
  stopifnot(identical(rows$scope, expected))
}
pass("All 18 AEZs follow GTAP climate bands, and independent study counts reproduce five- and eight-study coefficient selection for both components")

# Smallest enclosing bucket, including exact thresholds, overflow and missingness.
test<-data.table(ratio=1,cluster_lower95=1,
  cluster_upper95=c(1.25,1.50,2,3,6,6.01,Inf,NA),
  estimable=TRUE,regular=TRUE,cluster_df=10)
got<-ci_buckets(test)$bucket
stopifnot(identical(got,c("<=25%","25-50%","50-100%","100-200%","200-500%",">500%",">500%","Unavailable")))
pass("CI bucket boundaries select the smallest enclosing bucket; infinity is retained")

for(component in c("abundance","composition")) for(tutorial in c(FALSE,TRUE)) {
  beta<-c(.6,.1,-.15);target<-c(1,1,0);reference<-c(1,0,1)
  analytic<-response_gradient(target,reference,beta,component,tutorial)$gradient
  numerical<-vapply(seq_along(beta),function(j) {
    up<-down<-beta;up[j]<-up[j]+1e-6;down[j]<-down[j]-1e-6
    (log(response_gradient(target,reference,up,component,tutorial)$value)-
      log(response_gradient(target,reference,down,component,tutorial)$value))/2e-6
  },numeric(1))
  stopifnot(max(abs(analytic-numerical))<1e-7)
}
pass("Log-ratio delta-method gradients agree with numerical derivatives")

x<-seq(0,1,length.out=101)
stopifnot(max(abs(inverse_adjusted_logit(adjusted_logit(x))-x))<1e-12,
  max(abs((plogis(car::logit(x,adjust=.001,percents=FALSE))-.001)/.998-x))<1e-12)
stopifnot(balanced_bray_similarity(c(a=10,b=10),c(a=10,b=0))==1,
  balanced_bray_similarity(c(a=10),c(b=10))==0,
  balanced_bray_similarity(c(a=10,b=10),c(a=10,b=10))==1)
pass("Both similarity transformations round-trip, and balanced-Bray boundary examples agree")

coef<-fread(file.path(followup_dir,"global_response_coefficients.csv"))
stopifnot(coef[scope=="pooled",.N]==14,all(coef[scope=="pooled",estimable&regular]),
  all(coef[pressure_class=="primary_minimal",ratio]==1))
for(comp in c("abundance","composition")) {
  m<-readRDS(file.path(tmp_dir,"meeting_followup",paste0("pooled_",comp,".rds")))
  stopifnot(!any(c("aez","aez_group","taxon_group") %in% all.vars(lme4::nobars(formula(m)))))
}
pass("The pooled global models have one response set and no geography/taxon terms")

core<-fread(file.path(followup_dir,"bii_2015_core_comparison.csv"))
stopifnot(all(core[,uniqueN(common_area_km2),by=region]$V1==1L),
  all(core$common_area_coverage>0 & core$common_area_coverage<=1))
old<-fread(file.path(projection_dir,"global_bii_summary.csv"))[year==2015&taxon_group=="Overall_equal_taxa",bii_unbounded]
stopifnot(abs(core[region=="Global"&method=="AEZ8",full_grid_numerical_bii]-old)<1e-10)
pass("All controlled comparisons share a regional mask and reproduce the previous BII")

new<-fread(file.path(followup_dir,"selected_coefficients_5_vs_8.csv"))[threshold==8&pressure_class!="primary_minimal"]
old<-fread(file.path(output_dir,"05_uncertainty/coefficient_uncertainty.csv"))
q<-merge(new,old,by=c("aez","key"),suffixes=c("_new","_old"))
stopifnot(nrow(q)==1296,all(q$estimable==q$ratio_estimable),
  max(abs(log(q$cluster_upper95_new/q$cluster_upper95_old)),na.rm=TRUE)<1e-5)
pass("Eight-study confidence intervals reproduce the independent prior uncertainty audit")

eco<-fread(file.path(followup_dir,"gtap_tropical_non_tropical_contrasts.csv"))
stopifnot(nrow(eco)==72,all(is.finite(eco[is.finite(tropical_over_non_tropical),df])),
  all(eco[is.finite(tropical_over_non_tropical),lower95<=tropical_over_non_tropical & upper95>=tropical_over_non_tropical]))
pass("Tropical contrasts have valid uncertainty for every estimable comparison")

bte<-fread(file.path(followup_dir,"nhm_bte_2015_all_scenarios.csv"))
stopifnot(bte[region=="Global",.N]==5)
pass("All five published NHM 2015 scenarios include the global benchmark")
writeLines(c("# Validation", "",paste0("- PASS: ",checks)),file.path(followup_dir,"validation.md"))
