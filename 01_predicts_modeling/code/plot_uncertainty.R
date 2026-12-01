script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
setwd(dirname(dirname(normalizePath(script))))
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
library(data.table)
source("code/01_config.R")
out <- file.path(output_dir, "05_uncertainty")
u <- fread(file.path(out, "unique_response_uncertainty.csv"))
keys <- c("abundance|global|global|urban|Birds",
  "abundance|aez|AEZ6|cropland|Reptiles",
  "abundance|aez_group|temperate|cropland|Invertebrates",
  "composition|global|global|urban|Plants",
  "composition|aez|AEZ10|cropland|Amphibians",
  "composition|aez|AEZ10|plantation|Plants")
z <- u[match(keys,key)]
stopifnot(identical(z$key, keys))
labels <- c("Abundance: global urban birds", "Abundance: AEZ6 cropland reptiles",
  "Abundance: temperate cropland invertebrates", "Composition: global urban plants",
  "Composition: AEZ10 cropland amphibians", "Composition: AEZ10 plantation plants")
png(file.path(out, "confidence_examples.png"),width=1700,height=850,res=160)
par(mar=c(6,22,4,2),family="sans",bg="white")
y <- rev(seq_len(nrow(z)))
plot(NA,xlim=c(.3,3.6),ylim=c(.5,6.8),log="x",yaxt="n",xaxt="n",ylab="",
  xlab="",bty="n")
axis(1,at=c(.3,.5,.75,1,1.5,2,3),labels=c("0.3","0.5","0.75","1","1.5","2","3"))
axis(2,at=y,labels=labels,las=1,tick=FALSE,cex.axis=.9)
abline(v=1,lty=2,col="#64748b",lwd=1.5)
col <- ifelse(z$robust_direction=="below_one","#087f8c","#334155")
segments(z$cluster_lower95,y,z$cluster_upper95,y,col=col,lwd=3)
points(z$published_ratio,y,pch=19,col=col,cex=1.25)
title("Selected estimates and study-clustered 95% confidence intervals",adj=0,cex.main=1.05)
mtext("Relative response (primary-minimal = 1)",side=1,line=2.5)
mtext("Pointwise 95% intervals. Teal marks supported declines after the Holm adjustment and study sensitivity checks.",side=1,line=4.4,cex=.73)
dev.off()
