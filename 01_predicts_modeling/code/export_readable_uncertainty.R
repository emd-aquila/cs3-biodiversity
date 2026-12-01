# Publish readable scientific tables and figures from the completed audit.
# Run from the repository root; no models are refitted.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
setwd(dirname(dirname(normalizePath(script))))
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(data.table)
library(ggplot2)
source("code/01_config.R")
root <- file.path(output_dir, "05_uncertainty")
out <- file.path(root,"readable")
dir.create(file.path(out,"figures"),recursive=TRUE,showWarnings=FALSE)
u <- fread(file.path(root,"coefficient_uncertainty.csv"))
u[, aez_number := as.integer(sub("AEZ","",aez))]
setorder(u,aez_number,pressure_class,taxon_group,component)
valid <- u[ratio_estimable & regular_transform]
stopifnot(nrow(valid)>0,all(valid$cluster_lower95>0),
          all(valid$cluster_lower95<=valid$published_ratio),
          all(valid$published_ratio<=valid$cluster_upper95))
tidy <- valid[, .(aez,from_land_use="primary_minimal",to_land_use=pressure_class,
  taxon=taxon_group,component,
  point_estimate=round(published_ratio,6),ci95_lower=round(cluster_lower95,6),
  ci95_upper=round(cluster_upper95,6),estimate_source=scope,source_geography=geography,
  low_information=!reliable_df,no_target_studies_in_source_geography=extrapolated_taxon_target)]
for(cmp in c("abundance","composition")) {
  z <- tidy[component==cmp, !"component"]
  fwrite(z,file.path(out,paste0(cmp,"_estimates_95ci.csv")),na="")
}
wide <- dcast(tidy,aez+from_land_use+to_land_use+taxon~component,
  value.var=c("point_estimate","ci95_lower","ci95_upper","estimate_source","source_geography",
              "low_information","no_target_studies_in_source_geography"))
identifiers <- c("aez","from_land_use","to_land_use","taxon")
ordered <- c(identifiers,unlist(lapply(c("abundance","composition"),function(cmp)
  paste0(c("point_estimate","ci95_lower","ci95_upper","estimate_source","source_geography",
           "low_information","no_target_studies_in_source_geography"),"_",cmp))))
setcolorder(wide,ordered)
wide[, sort_aez:=as.integer(sub("AEZ","",aez))]
setorder(wide,sort_aez,to_land_use,taxon);wide[,sort_aez:=NULL]
wide[, composition_status:=fifelse(is.na(point_estimate_composition),"not_estimable","estimable")]
stopifnot(nrow(wide)==612,sum(is.na(wide$point_estimate_composition))==18,
          !anyNA(wide$point_estimate_abundance))
fwrite(wide,file.path(out,"aez_landuse_taxon_estimates_95ci.csv"),na="")

taxa <- c("Amphibians","Birds","Invertebrates","Mammals","Plants","Reptiles")
lands <- c("primary_other","secondary","plantation","cropland","pasture","urban")
land_labels <- c("Other primary","Secondary","Plantation","Cropland","Pasture","Urban")
plot_data <- copy(u)
plot_data[, `:=`(Target=factor(pressure_class,levels=lands,labels=land_labels),
  Component=factor(component,levels=c("abundance","composition"),labels=c("Abundance","Composition")),
  Taxon=factor(taxon_group,levels=rev(taxa)),
  Source=factor(scope,levels=c("aez","aez_group","global"),labels=c("AEZ","Climate group","Global")),
  Information=factor(fifelse(reliable_df,"Standard","Very low effective df"),
                     levels=c("Standard","Very low effective df")))]
for(zone in paste0("AEZ",1:18)) {
  z <- plot_data[aez==zone]
  ok <- z[ratio_estimable & regular_transform]
  bad <- z[!ratio_estimable | !regular_transform]
  # Identical x limits across AEZs within each component; all intervals shown.
  bounds <- data.table(Component=factor(rep(c("Abundance","Composition"),each=2),
    levels=c("Abundance","Composition")),x=c(.05,6,.25,3.2),Taxon=factor("Amphibians",levels=rev(taxa)))
  p <- ggplot(ok,aes(y=Taxon,x=published_ratio,color=Source))+
    geom_blank(data=bounds,aes(x=x,y=Taxon),inherit.aes=FALSE)+
    geom_vline(xintercept=1,linetype="dashed",color="#64748b",linewidth=.4)+
    geom_segment(aes(x=cluster_lower95,xend=cluster_upper95,yend=Taxon),linewidth=.6)+
    geom_point(aes(shape=Information),size=2.2,stroke=.8)+
    geom_text(data=bad,aes(x=1,y=Taxon,label="Not estimable"),inherit.aes=FALSE,
              color="#64748b",size=2.6,hjust=.5)+
    facet_grid(Target~Component,scales="free_x")+
    scale_x_log10(breaks=c(.05,.1,.25,.5,1,2,3,6),labels=scales::label_number())+
    scale_y_discrete(drop=FALSE)+
    scale_color_manual(values=c("AEZ"="#087f8c","Climate group"="#a75a0a","Global"="#7652a0"),drop=FALSE)+
    scale_shape_manual(values=c("Standard"=16,"Very low effective df"=1),drop=FALSE)+
    labs(title=paste0(zone,": primary-minimal to other land uses"),
      subtitle="Points: estimates. Lines: pointwise 95% study-clustered confidence intervals.",
      x="Relative response (log scale; reference = 1)",y=NULL,
      color="Estimate source",shape=NULL,
      caption="Intervals are not adjusted for multiple comparisons. Hollow points flag very low effective information.\nSource/taxon extrapolation flags and numerical bounds are in the CSVs. See README for definitions.")+
    theme_minimal(base_size=10)+
    theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),
      strip.text=element_text(face="bold",size=10),legend.position="bottom",legend.box="vertical",
      plot.title=element_text(face="bold",size=15),plot.subtitle=element_text(size=10),
      plot.caption=element_text(hjust=0,size=8),panel.spacing=grid::unit(.6,"lines"),
      axis.text=element_text(color="#334155"))
  ggsave(file.path(out,"figures",paste0(zone,"_confidence_intervals.png")),p,
    width=10.5,height=13.5,units="in",dpi=160,bg="white")
}

readme <- c("# Readable coefficient estimates and 95% confidence intervals", "",
  "Source: the completed study-clustered uncertainty analysis. No models were changed or refitted for this export.", "",
  "## CSVs", "",
  "- `aez_landuse_taxon_estimates_95ci.csv`: 612 AEZ × target-land-use × taxon rows, with abundance and composition side by side. Rows with neither component estimable are omitted. Eighteen urban-mammal rows have estimable abundance but non-estimable composition; their composition estimates/intervals are blank and `composition_status` says `not_estimable`.",
  "- `abundance_estimates_95ci.csv`: 612 estimable abundance coefficients. No non-estimable rows or blank confidence intervals.",
  "- `composition_estimates_95ci.csv`: 594 estimable composition coefficients. No non-estimable rows or blank confidence intervals.", "",
  "Every transition starts at `primary_minimal`; the six targets include `primary_other`. Each coefficient is a ratio to the model-predicted primary-minimal response, not an observed temporal conversion effect. Numbers are rounded to six decimal places; the original audit CSV retains full precision.", "",
  "## How to read the columns", "",
  "`point_estimate`, `ci95_lower`, and `ci95_upper` are the coefficient and its approximate pointwise 95% study-clustered confidence bounds. In the combined table, component names are appended to each column. These intervals include uncertainty in the reference prediction and its covariance with the target prediction. They are not prediction intervals for a new site or confidence intervals for BII.", "",
  "`estimate_source`: `aez` = AEZ-interaction model; `aez_group` = climate-group-interaction model; `global` = global model. `source_geography` identifies the AEZ or group from which that estimate comes. Pooled estimates repeat across AEZs where selected and are not independent replications.", "",
  "`low_information=TRUE` flags fewer than four effective degrees of freedom for the ratio interval or target-minus-reference contrast. This is a cautious reporting convention. These estimates are still mathematically estimable and remain in the export; their uncertainty warrants particular caution.", "",
  "`no_target_studies_in_source_geography=TRUE` means the selected geography has no observations of that target land use/taxon. An estimable prediction can still be supplied by the shared model effects. This flag is not the same as non-estimability.", "",
  "If an interval includes one, it does not resolve the direction at the pointwise confidence level. Excluding one is not by itself a multiple-comparison-adjusted significance claim. The full audit's `holm_p` and `robust_direction` provide that assessment. None of the above-one responses passed the conservative family-wide check.", "",
  "## Figures", "",
  "Open `index.html` for an AEZ selector, table links and all 18 figures. Each PNG shows both components, six target land uses and six taxa. Colors show coefficient source; hollow points flag low information. Non-estimable combinations are labelled instead of drawn. Logarithmic axes retain all intervals without clipping. Axes are consistent across AEZs for a given component, but differ between abundance and composition.", "",
  "## Recreate", "",
  "From the repository root: `R_LIBS_USER=\"$PWD/predicts_modeling/.Rlib\" Rscript predicts_modeling/code/export_readable_uncertainty.R`.", "",
  "See the [uncertainty summary](../summary.md) for the inferential method, validation and limitations. The calculations are conditional on the existing models and fitted working covariance; they do not include model-selection uncertainty or joint propagation into BII maps.")
writeLines(readme,file.path(out,"README.md"))
html <- c('<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
 '<title>AEZ coefficient confidence intervals</title><style>body{font:16px system-ui;max-width:1100px;margin:32px auto;padding:0 20px;color:#203040}h1{font-size:27px}p{line-height:1.55}a{color:#087f8c}select{font:inherit;padding:8px}img{width:100%;height:auto}nav{display:flex;gap:20px;flex-wrap:wrap}aside{background:#f0f5f6;padding:12px 18px;margin:20px 0}</style>',
 '<h1>Coefficient estimates and 95% confidence intervals</h1>',
 '<p>Primary-minimal vegetation is the reference. Browse all estimable abundance and composition responses by AEZ. Non-estimable combinations are labelled in the figures.</p>',
 '<nav><a href="aez_landuse_taxon_estimates_95ci.csv">Combined CSV</a><a href="abundance_estimates_95ci.csv">Abundance CSV</a><a href="composition_estimates_95ci.csv">Composition CSV</a><a href="README.md">Definitions</a></nav>',
 '<aside>These are approximate pointwise, study-clustered 95% intervals. They are not corrected for multiple comparisons. Hollow points flag very low effective information. Colors identify the source of the estimate.</aside>',
 '<label for="zone">Choose AEZ: </label><select id="zone" onchange="document.getElementById(\'figure\').src=\'figures/\'+this.value+\'_confidence_intervals.png\';document.getElementById(\'figure\').alt=this.value+\' confidence intervals\';document.getElementById(\'download\').href=\'figures/\'+this.value+\'_confidence_intervals.png\'">',
 paste0('<option value="AEZ',1:18,'">AEZ',1:18,'</option>'),
 '</select> <a id="download" href="figures/AEZ1_confidence_intervals.png">Open figure</a>',
 '<img id="figure" src="figures/AEZ1_confidence_intervals.png" alt="AEZ1 confidence intervals">',
 '<p>Each CSV contains the point estimate, lower and upper 95% bounds, model source and information flags. See the definitions file for details and limitations.</p></html>')
writeLines(html,file.path(out,"index.html"))
# Round-trip checks: no lost valid coefficients, exact keys and bounded rounding.
a<-fread(file.path(out,"abundance_estimates_95ci.csv"));c<-fread(file.path(out,"composition_estimates_95ci.csv"))
stopifnot(nrow(a)==612,nrow(c)==594,!anyNA(a$ci95_lower),!anyNA(c$ci95_lower))
for(cmp in c("abundance","composition")) {
  z<-if(cmp=="abundance") a else c
  original<-valid[component==cmp,.(aez,to_land_use=pressure_class,taxon=taxon_group,
    original_estimate=published_ratio,original_lower=cluster_lower95,original_upper=cluster_upper95)]
  check<-merge(z,original,by=c("aez","to_land_use","taxon"))
  stopifnot(nrow(check)==nrow(z),max(abs(check$point_estimate-check$original_estimate))<=5.01e-7,
    max(abs(check$ci95_lower-check$original_lower))<=5.01e-7,
    max(abs(check$ci95_upper-check$original_upper))<=5.01e-7)
}
cat("Verified: combined 612 rows; abundance 612; composition 594; 18 AEZ figures.\n")
