figure_dir <- file.path(analysis_dir,"figures")
dir.create(figure_dir,recursive=TRUE,showWarnings=FALSE)
theme_set(theme_minimal(base_size=13)+theme(legend.position="top",
  plot.title=element_text(face="bold"),panel.grid.minor=element_blank(),
  plot.caption=element_text(hjust=0,size=10)))
save_figure <- function(p,name,width=12,height=8) ggsave(file.path(figure_dir,paste0(name,".png")),
  p,width=width,height=height,dpi=170,bg="white",limitsize=FALSE)
colours <- c(Global_taxon="#3D596A",AEZ8="#007E87",AEZ5="#D17C21")
method_labels <- c(Global_taxon="Global (taxon-specific)",AEZ8="AEZ: 8-study threshold",AEZ5="AEZ: 5-study threshold")
samples <- as.data.table(readRDS(file.path(analysis_cache,"diagnostic_plot_sample.rds")))
fit <- fread(file.path(analysis_dir,"model_fit_metrics.csv"))
zone <- fread(file.path(analysis_dir,"fit_metrics_by_aez.csv"))
scope_labels <- c(global="Global",aez_group="Climate-group",aez="Detailed AEZ")
for(component_name in c("abundance","composition")) for(scope_name in names(scope_labels)) {
  d <- copy(samples[component==component_name & scope==scope_name])
  d[,aez:=factor(aez,levels=aez_groups$aez)]
  absent <- zone[component==component_name & scope==scope_name & n_observations==0,
    .(aez=factor(aez,levels=aez_groups$aez))]
  if(nrow(absent)) absent[,label:="No fitted data"]
  zm <- zone[component==component_name & scope==scope_name]
  facet_labels <- setNames(paste0(zm$aez,"\nn=",format(zm$n_observations,big.mark=",",trim=TRUE),
    "; studies=",zm$n_studies),zm$aez)
  subtitle <- if(component_name=="abundance") "Square-root study-scaled abundance" else "Adjusted-logit balanced Bray-Curtis similarity"
  caption <- "Up to 1,500 randomly sampled observations per AEZ; all metrics use the full data. These are in-sample fits."
  for(kind in c("fixed","conditional")) {
    title <- paste(scope_labels[scope_name],component_name,"fit by AEZ")
    panel_labels <- setNames(paste0(facet_labels[zm$aez],"\nWithin-AEZ SSE R² = ",
      ifelse(is.finite(zm[[paste0(kind,"_r2_sse")]]),
        sprintf("%.3f",zm[[paste0(kind,"_r2_sse")]]),"unavailable")),zm$aez)
    fm <- fit[scope==scope_name & component==component_name]
    model_note <- sprintf("Whole-model Nakagawa R²: marginal %.3f; conditional %.3f",
      fm$r2_marginal,fm$r2_conditional)
    p <- ggplot(d,aes(x=.data[[kind]],y=observed))+geom_point(alpha=.12,size=.5,colour="#007E87")+
      geom_abline(intercept=0,slope=1,colour="#AA5034",linewidth=.45)+
      facet_wrap(~aez,ncol=3,drop=FALSE,labeller=labeller(aez=panel_labels))+
      labs(title=title,subtitle=paste(subtitle,"|",if(kind=="fixed") "Fixed effects only" else "Fixed + fitted random effects", "\n",model_note),
        x="Fitted response",y="Observed response",caption=paste(caption,
          "\nPanel R² = 1 − SSE / within-AEZ SST; negative values mean worse than that AEZ's observed mean."))
    if(nrow(absent)) p<-p+geom_text(data=absent,aes(x=Inf,y=Inf,label=label),
      inherit.aes=FALSE,hjust=1.1,vjust=1.5,size=3)
    save_figure(p,paste(scope_name,component_name,kind,"observed_fitted_by_aez",sep="_"),12,15)
  }
  # Readable paired views for one AEZ at a time; same sample and full-data metrics.
  if(scope_name=="aez") for(zone_name in aez_groups$aez) {
    zz <- zm[aez==zone_name]
    paired_data <- melt(d[aez==zone_name],id.vars="observed",
      measure.vars=c("fixed","conditional"),variable.name="prediction",value.name="fitted")
    paired_labels <- setNames(paste0(c("Fixed effects only","Fixed + fitted random effects"),
      "\nWithin-AEZ SSE R² = ",vapply(c(zz$fixed_r2_sse,zz$conditional_r2_sse),
        function(x) if(is.finite(x)) sprintf("%.3f",x) else "unavailable",character(1))),
      c("fixed","conditional"))
    # Scaffold keeps both panels visible when the AEZ has no fitted observations.
    scaffold <- data.table(prediction=factor(c("fixed","conditional"),levels=c("fixed","conditional")),
      label="No fitted observations")
    p <- ggplot(paired_data,aes(fitted,observed))+
      geom_blank(data=scaffold,aes(x=0,y=0),inherit.aes=FALSE)+
      geom_point(alpha=.2,size=.8,colour="#007E87")+
      geom_abline(intercept=0,slope=1,colour="#AA5034",linewidth=.5)+
      facet_wrap(~prediction,ncol=2,labeller=labeller(prediction=paired_labels))+
      coord_equal()+theme(panel.spacing.x=grid::unit(1.5,"lines"))+
      labs(title=paste(zone_name,component_name,"— detailed AEZ model"),
        subtitle=paste0(subtitle,"\nn = ",format(zz$n_observations,big.mark=",",trim=TRUE),
          "; studies = ",zz$n_studies," | ",model_note),
        x="Fitted response",y="Observed response",caption=paste(caption,
          "\nDiagonal: perfect agreement. Panel R² uses this AEZ's mean as its benchmark; it is not Nakagawa R²."))
    if(zz$n_observations==0) p <- p+geom_text(data=scaffold,
      aes(x=0,y=0,label=label),inherit.aes=FALSE,vjust=-1)
    save_figure(p,paste0("detail_",zone_name,"_",component_name),11,6)
  }
  # Avoid fitting an unstable local smoother in tiny or clustered AEZ samples.
  # A degree-one trend requires less support and is adequate for visual bias checks.
  smooth_zones <- d[,.(n=.N,distinct_fitted=uniqueN(signif(conditional,6))),by=aez][n>=30 & distinct_fitted>=20,aez]
  smooth_data <- d[aez %in% smooth_zones]
  p <- ggplot(d,aes(conditional,standardized_residual))+geom_point(alpha=.12,size=.5,colour="#3D596A")+
    geom_hline(yintercept=0,colour="#AA5034",linewidth=.45)+
    geom_smooth(data=smooth_data,method="loess",method.args=list(degree=1),formula=y~x,
      se=FALSE,colour="#D17C21",linewidth=.6)+
    facet_wrap(~aez,ncol=3,drop=FALSE,labeller=labeller(aez=facet_labels))+
    labs(title=paste(scope_labels[scope_name],component_name,"residuals by AEZ"),subtitle=subtitle,
      x="Fitted response including random effects",y="Residual / model residual SD",caption=caption)
  if(nrow(absent)) p<-p+geom_text(data=absent,aes(x=Inf,y=Inf,label=label),
    inherit.aes=FALSE,hjust=1.1,vjust=1.5,size=3)
  save_figure(p,paste(scope_name,component_name,"residuals_by_aez",sep="_"),12,15)
  p <- ggplot(d,aes(sample=standardized_residual))+stat_qq(alpha=.3,size=.5,colour="#3D596A")+
    stat_qq_line(colour="#AA5034",linewidth=.45)+
    facet_wrap(~aez,ncol=3,drop=FALSE,labeller=labeller(aez=facet_labels))+
    labs(title=paste(scope_labels[scope_name],component_name,"normal Q-Q by AEZ"),subtitle=subtitle,
      x="Theoretical normal quantile",y="Residual / model residual SD",caption=caption)
  if(nrow(absent)) p<-p+geom_text(data=absent,aes(x=Inf,y=Inf,label=label),
    inherit.aes=FALSE,hjust=1.1,vjust=1.5,size=3)
  save_figure(p,paste(scope_name,component_name,"qq_by_aez",sep="_"),12,15)
}
# Full-data quantiles avoid distorting the pooled Q-Q by the AEZ plotting sample.
for(component_name in c("abundance","composition")) {
  bundle <- readRDS(model_bundle_path)
  qq <- rbindlist(lapply(names(bundle),function(sc) {
    m<-bundle[[sc]][[component_name]]
    probs<-(seq_len(2000)-.5)/2000
    data.table(scope=sc,theoretical=qnorm(probs),
      empirical=as.numeric(quantile(residuals(m)/sigma(m),probs=probs)))
  }))
  p<-ggplot(qq,aes(theoretical,empirical))+geom_point(size=.6,colour="#007E87")+
    geom_abline(intercept=0,slope=1,colour="#AA5034")+facet_wrap(~scope,ncol=3)+
    labs(title=paste("Normal Q-Q:",component_name),x="Standard normal quantile",y="Residual / model residual SD",
      caption="2,000 quantiles calculated from all residuals; deviations reveal non-normal tails.")
  save_figure(p,paste0(component_name,"_qq_overview"),12,4.5)
  rm(bundle);gc()
}
rr <- melt(fit[scope!="null"],id.vars=c("scope","component"),
  measure.vars=c("r2_marginal","r2_conditional"),variable.name="r2_type",value.name="r2")
p <- ggplot(rr,aes(scope,r2,fill=r2_type))+geom_col(position="dodge")+
  geom_text(aes(label=sprintf("%.3f",r2)),position=position_dodge(.9),vjust=-.3,size=3.5)+
  facet_wrap(~component)+scale_y_continuous(limits=c(0,.8))+
  scale_fill_manual(values=c(r2_marginal="#007E87",r2_conditional="#3D596A"),
    labels=c("Marginal: fixed effects","Conditional: fixed + random"))+
  labs(title="Study/site effects account for much of the explained variance",x=NULL,y="Nakagawa R²",fill=NULL,
    caption="Calculated on each model's transformed response. These statistics do not validate spatial or future projections.")
save_figure(p,"r2_comparison",11,5)
bii <- fread(file.path(analysis_dir,"bii_summary_all.csv"))
paired <- bii[mask=="Common across methods and years"]
paired[,method:=factor(method,levels=names(colours))]
for(cohort_name in c("Overall_equal_six_taxa","Overall_equal_three_supported_taxa")) for(aggregation_name in c("AEZ","Continent")) {
  z <- copy(paired[aggregation==aggregation_name & taxon_group==cohort_name])
  levels_region <- if(aggregation_name=="AEZ") aez_groups$aez else
    c("Africa","Asia","Europe","North America","South America","Oceania")
  z[,region:=factor(region,levels=rev(levels_region))]
  p <- ggplot(z,aes(100*bii,region,colour=method))+geom_point(position=position_dodge(width=.5),size=2.5,na.rm=TRUE)+
    facet_wrap(~year)+scale_colour_manual(values=colours,labels=method_labels)+
    labs(title=paste("BII by",if(aggregation_name=="AEZ") "AEZ" else "continent"),
      subtitle=paste(if(cohort_name=="Overall_equal_six_taxa") "Six taxa" else "Birds, invertebrates and plants",
        "| Same estimable cells in both years and all three methods"),
      x="BII (% of reference)",y=NULL,colour=NULL,
      caption="Area weighted with 2015 land area. 2030: SSP2-4.5. Missing points indicate no common estimable area; see coverage table.")
  save_figure(p,paste0("bii_by_",tolower(aggregation_name),
    if(cohort_name=="Overall_equal_six_taxa") "" else "_three_taxa"),12,if(aggregation_name=="AEZ") 9 else 5.5)
}
z<-copy(paired[aggregation=="Global" & !startsWith(taxon_group,"Overall_")])
p<-ggplot(z,aes(100*bii,taxon_group,colour=method))+geom_point(position=position_dodge(width=.5),size=2.5)+
  facet_wrap(~year)+scale_colour_manual(values=colours,labels=method_labels)+
  labs(title="Taxon-specific global BII",subtitle="Each taxon uses its own common estimable area across methods and years",
    x="BII (% of reference)",y=NULL,colour=NULL,
    caption="Taxon masks differ: use the exported coverage figures when comparing taxa. 2030: SSP2-4.5.")
save_figure(p,"bii_global_by_taxon",12,5.5)
all_gaps <- fread(file.path(analysis_dir,"aez_vs_global_differences.csv"))[aggregation=="AEZ"]
for(cohort_name in c("Overall_equal_six_taxa","Overall_equal_three_supported_taxa")) {
gap <- copy(all_gaps[taxon_group==cohort_name])
gap[,region:=factor(region,levels=rev(aez_groups$aez))]
gap[,method:=factor(method,levels=c("AEZ8","AEZ5"))]
p<-ggplot(gap,aes(difference_pp,region,colour=method))+geom_vline(xintercept=0,colour="grey60")+
  geom_point(position=position_dodge(.4),size=2.6,na.rm=TRUE)+facet_wrap(~year)+
  scale_colour_manual(values=colours[c("AEZ8","AEZ5")],labels=method_labels[c("AEZ8","AEZ5")])+
  labs(title="Where do AEZ-specific coefficients change BII most?",
    subtitle=if(cohort_name=="Overall_equal_six_taxa") "Six taxa: 11.9% common land coverage" else "Birds, invertebrates and plants: complete AEZ land coverage",
    x="AEZ method minus global method (percentage points)",
    y=NULL,colour=NULL,caption="Same cells, land use and taxon weights. A larger gap shows sensitivity to method, not greater predictive accuracy.")
save_figure(p,paste0("aez_method_gaps",if(cohort_name=="Overall_equal_six_taxa") "" else "_three_taxa"),12,9)
}
coverage <- unique(paired[taxon_group=="Overall_equal_six_taxa" & aggregation=="AEZ",.(region,area_coverage)])
coverage[,region:=factor(region,levels=rev(aez_groups$aez))]
p<-ggplot(coverage,aes(100*area_coverage,region))+geom_col(fill="#3D596A")+
  geom_text(aes(label=sprintf("%.1f%%",100*area_coverage)),hjust=-.15,size=3.5)+
  scale_x_continuous(limits=c(0,115),breaks=c(0,25,50,75,100))+
  labs(title="How much AEZ land supports the six-taxon comparison?",x="Common estimable terrestrial area (%)",y=NULL,
    caption="Coverage denominator: AEZ-covered LUH2 land, held to the same geography across 2015 and 2030.")
save_figure(p,"aez_common_area_coverage",8,9)
message("Diagnostic and BII comparison figures written")
