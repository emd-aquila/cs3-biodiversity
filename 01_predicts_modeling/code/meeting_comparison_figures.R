core<-fread(file.path(followup_dir,"bii_2015_core_comparison.csv"))
regions<-c("Global","Africa","Asia","Europe","North America","South America","Oceania")
methods<-c("AEZ8","AEZ5","Global_taxon","Global_pooled")
method_labels<-c("AEZ: 8 studies\nEqual six taxa","AEZ: 5 studies\nEqual six taxa",
  "Global by taxon\nEqual six taxa","Global pooled\nSingle response set")
z<-core[region %in% regions & method %in% methods]
z[,`:=`(region=factor(region,levels=rev(regions)),method=factor(method,levels=methods,labels=method_labels))]
coverage<-unique(z[,.(region,common_area_coverage)])
region_labels<-setNames(paste0(as.character(coverage$region)," (",sprintf("%.1f",100*coverage$common_area_coverage),"%)"),as.character(coverage$region))
p<-ggplot(z,aes(method,region,fill=100*common_estimable_area_bii))+
  geom_tile(width=.98,height=.95)+geom_text(aes(label=sprintf("%.2f%%",100*common_estimable_area_bii)),size=4.5)+
  scale_fill_gradient(low="#E8F0F2",high="#86C7C0",name="BII (%)")+
  scale_y_discrete(labels=region_labels)+
  labs(title="2015 BII: compare coefficient choices on the same land",
    subtitle="LUH2 2015 | each row uses the intersection of estimable cells across models",
    x=NULL,y=NULL,caption="Parentheses show the retained share of each region's original AEZ-covered land area.\nThese subset estimates exclude nonestimable coefficients; they are not full-region BII estimates.")+
  theme_minimal(base_size=12)+theme(panel.grid=element_blank(),axis.text.x=element_text(size=11),
    plot.title=element_text(face="bold"),plot.caption=element_text(hjust=0),legend.position="bottom")
ggsave(file.path(followup_dir,"bii_2015_comparison_table.png"),p,width=11,height=6,dpi=180)

s<-fread(file.path(followup_dir,"selected_coefficients_5_vs_8.csv"))[pressure_class!="primary_minimal"]
s[,`:=`(aez=factor(aez,levels=paste0("AEZ",18:1)),
  pressure_class=factor(pressure_class,levels=c("primary_other","secondary","plantation","cropland","pasture","urban"),
    labels=c("Other\nprimary","Secondary","Plantation","Cropland","Pasture","Urban")))]
limit<-max(abs(log2(s$inference_ratio)),na.rm=TRUE)
for(comp in c("abundance","composition")) for(th in c(8L,5L)) {
  z<-s[component==comp & threshold==th]
  p<-ggplot(z,aes(pressure_class,aez,fill=log2(inference_ratio)))+
    geom_tile()+geom_point(data=z[scope=="aez"&is.finite(inference_ratio)],shape=16,size=.65)+
    geom_hline(yintercept=c(6.5,12.5),colour="#333333",linewidth=.3)+
    facet_wrap(~taxon_group,ncol=3)+
    scale_fill_gradient2(low="#C06437",mid="#F7F7F7",high="#338496",midpoint=0,
      limits=c(-limit,limit),na.value="#A7A7A7",name="log2(response)")+
    labs(title=paste0("Selected AEZ ",comp," responses: ",th,"-study threshold"),x=NULL,y=NULL,
      subtitle="Dot = direct AEZ coefficient; no dot = pooled fallback. Grey = nonestimable.",
      caption="Ratio to primary-minimal vegetation. Lines mark the climate groups used for fallback: tropical (AEZ1–6), temperate (AEZ7–12) and boreal (AEZ13–18).")+
    theme_minimal(base_size=11)+theme(panel.grid=element_blank(),axis.text.x=element_text(size=9),
      strip.text=element_text(face="bold"),plot.title=element_text(face="bold"),plot.caption=element_text(hjust=0))
  ggsave(file.path(followup_dir,paste0("aez_",comp,"_",th,".png")),p,width=14,height=11,dpi=170)
}
