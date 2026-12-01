counts <- fread(file.path(followup_dir,"ci_bucket_counts.csv"))
buckets <- c("<=25%","25-50%","50-100%","100-200%","200-500%",">500%","Unavailable")
grid <- CJ(threshold=c(8L,5L),component=c("abundance","composition"),bucket=buckets,
           counting=c("Unique selected estimates","All AEZ entries"))
counts <- merge(grid,counts,by=c("threshold","component","bucket","counting"),all.x=TRUE)
counts[is.na(n),`:=`(n=0L,low_df=0L,percent=0)]
counts[,bucket:=factor(bucket,levels=buckets)]
counts[,threshold_label:=factor(paste(threshold,"studies"),levels=c("8 studies","5 studies"))]
counts[,component:=factor(component,levels=c("abundance","composition"),
  labels=c("Abundance","Compositional similarity"))]
for(view in c("Unique selected estimates","All AEZ entries")) {
  z <- counts[counting==view]
  p <- ggplot(z,aes(bucket,n,fill=threshold_label))+
    geom_col(position=position_dodge(.8),width=.7)+
    geom_text(aes(label=n),position=position_dodge(.8),vjust=-.35,size=3.8)+
    facet_wrap(~component,ncol=1,scales="free_y")+
    scale_fill_manual(values=c("8 studies"="#147D92","5 studies"="#D37B32"))+
    scale_y_continuous(expand=expansion(mult=c(0,.13)))+
    labs(title="How far do the 95% confidence intervals extend?",
      x="Maximum departure of either CI endpoint from the coefficient (%)",y="Number of coefficients",fill="AEZ support threshold")+
    theme_minimal(base_size=13)+theme(legend.position="top",panel.grid.major.x=element_blank(),
      plot.title=element_text(face="bold"),strip.text=element_text(face="bold",hjust=0),
      plot.caption=element_text(hjust=0,size=10),plot.margin=margin(12,18,12,12))
  filename <- if(view=="Unique selected estimates") "ci_buckets_unique.png" else "ci_buckets_all_aez.png"
  ggsave(file.path(followup_dir,filename),p,width=10.5,height=8,dpi=180)
}
# A compact wide table is easier to reuse in meeting notes than plot labels.
save_followup(dcast(counts,counting+component+bucket~threshold,value.var="n"),"ci_bucket_table")

# Preserve the old eight-study inference: this checks the new plotting input
# against the independently produced uncertainty audit, not against itself.
new <- fread(file.path(followup_dir,"selected_coefficients_5_vs_8.csv"))[threshold==8 & pressure_class!="primary_minimal"]
old <- fread(file.path(output_dir,"05_uncertainty/coefficient_uncertainty.csv"))
check <- merge(new,old,by=c("key","aez"),suffixes=c("_new","_old"))
stopifnot(nrow(check)==1296,all(check$estimable==check$ratio_estimable),
  max(abs(log(check$cluster_upper95_new/check$cluster_upper95_old)),na.rm=TRUE)<1e-5)
stopifnot(all(counts[counting=="All AEZ entries",.(n=sum(n)),by=.(threshold,component)]$n==648))
message("CI histograms written; eight-study intervals agree with the previous audit.")
