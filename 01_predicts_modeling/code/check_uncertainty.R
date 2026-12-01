# Numerical validation of GLS compression against direct package calculations.
library(lme4)
library(data.table)
library(clubSandwich)
library(estimability)
source("predicts_modeling/code/uncertainty_helpers.R")
set.seed(9023)
d <- data.table(study_id=rep(seq_len(30), each=12),
                block_id=rep(seq_len(90),each=4), x=rnorm(360))
d[, y := .4 + .7*x + rnorm(30)[study_id] + .5*rnorm(90)[block_id] + rnorm(.N)]
m <- lmer(y ~ x + (1|study_id) + (1|block_id), d, REML=FALSE)
c <- compress_study_gls(m)
# Reference calculation explicitly whitens every observation with the fitted
# marginal covariance, then applies CR2. This avoids relying on invariance to
# the alternative symmetric adjustment used by vcovCR.lmerMod.
vars <- as.data.frame(VarCorr(m))
full <- lapply(split(seq_len(nrow(d)),d$study_id),function(i) {
  V <- diag(vars$vcov[vars$grp=="Residual"],length(i)) +
    vars$vcov[vars$grp=="block_id"]*outer(d$block_id[i],d$block_id[i],"==") +
    vars$vcov[vars$grp=="study_id"]
  e<-eigen(V,symmetric=TRUE)
  W<-e$vectors %*% (t(e$vectors)/sqrt(e$values))
  list(X=W %*% getME(m,"X")[i,],y=W %*% d$y[i])
})
Zfull<-do.call(rbind,lapply(full,`[[`,"X"))
yfull<-unlist(lapply(full,`[[`,"y"))
full_fit<-lm(yfull~Zfull-1)
full_cluster<-rep(names(full),each=12)
v1 <- vcovCR(full_fit, cluster=full_cluster, type="CR2")
v2 <- vcovCR(c$fit, cluster=c$cluster, type="CR2")
stopifnot(max(abs(unname(v1)-unname(v2))) < 1e-8)
L <- matrix(c(-.2,1),nrow=1)
t1 <- linear_contrast(full_fit,vcov=v1,contrasts=L,p_values=TRUE)
t2 <- linear_contrast(c$fit,vcov=v2,contrasts=L,p_values=TRUE)
stopifnot(max(abs(as.matrix(t1[,sapply(t1,is.numeric)])-as.matrix(t2[,sapply(t2,is.numeric)])))<1e-6)
# Check nonlinear log-ratio derivatives against finite differences.
for (component in c("abundance","composition")) {
  a <- c(1,.5); b <- c(1,0); beta <- c(.6,.2)
  g <- ratio_gradient(a,b,beta,component)
  numeric <- sapply(seq_along(beta),function(j) {
    hi<-lo<-beta;hi[j]<-hi[j]+1e-6;lo[j]<-lo[j]-1e-6
    (log(ratio_gradient(a,b,hi,component)$value)-log(ratio_gradient(a,b,lo,component)$value))/2e-6
  })
  stopifnot(max(abs(g$gradient-numeric))<1e-7)
}
# Sparse-cell estimability must not silently treat missing interactions as zero.
f <- expand.grid(land=c("primary","urban"), taxon=c("a","b"))
X <- model.matrix(~land*taxon,f)
nb <- nonest.basis(X[-4,])
stopifnot(!is.estble(X[4,],nb),all(is.estble(X[-4,],nb)))
cat("PASS: compression reproduces full-observation whitened GLS CR2 covariance, contrasts, df and p-values.\n")
cat("PASS: nonlinear gradients and sparse-cell estimability checks.\n")
