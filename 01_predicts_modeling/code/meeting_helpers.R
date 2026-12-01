save_followup <- function(x, name) write_csv(x, file.path(followup_dir, paste0(name, ".csv")))

# Both inverse maps are explicit. The existing pipeline uses (s+a)/(1+2a);
# the published tutorial uses car::logit, i.e. a+(1-2a)*s.
response_gradient <- function(target, reference, beta, component, tutorial = FALSE) {
  if (component == "abundance") return(ratio_gradient(target, reference, beta, component))
  a <- sum(target * beta); b <- sum(reference * beta)
  mult <- if (tutorial) 1 / .998 else 1.002
  offset <- if (tutorial) -.001 / .998 else -.001
  fa <- mult * plogis(a) + offset; fb <- mult * plogis(b) + offset
  list(value = fa / fb,
       gradient = mult * plogis(a) * (1-plogis(a)) / fa * target -
         mult * plogis(b) * (1-plogis(b)) / fb * reference,
       regular = fa > 0 && fa < 1 && fb > 0 && fb < 1,
       target_eta = a, reference_eta = b)
}

design_for_job <- function(m, job, scope) {
  frame <- model.frame(m)
  new <- as.data.frame(job[, .(pressure_class)])
  if ("taxon_group" %in% names(frame)) new$taxon_group <- job$taxon_group
  if (scope %in% c("aez", "aez_group")) new[[scope]] <- job$geography
  if ("log10_geographic_distance" %in% names(frame)) new$log10_geographic_distance <- 0
  for (n in intersect(names(new), names(frame))) if (is.factor(frame[[n]]))
    new[[n]] <- factor(new[[n]], levels = levels(frame[[n]]))
  ref <- new
  ref$pressure_class <- factor("primary_minimal", levels = levels(frame$pressure_class))
  full_target <- prediction_design(m, new); full_ref <- prediction_design(m, ref)
  nullspace <- prediction_nullspace(m)
  kept <- names(fixef(m))
  list(target = full_target[, kept, drop = FALSE], reference = full_ref[, kept, drop = FALSE],
       estimable = is.estble(full_target, nullspace, tol=1e-8) & is.estble(full_ref, nullspace, tol=1e-8))
}

infer_job <- function(m, job, component, scope, covariance = NULL) {
  job <- copy(job)
  d <- design_for_job(m, job, scope)
  g <- lapply(seq_len(nrow(job)), function(i)
    response_gradient(d$target[i,], d$reference[i,], fixef(m), component, scope == "tutorial"))
  G <- do.call(rbind, lapply(g, `[[`, "gradient"))
  job[, `:=`(ratio = vapply(g, `[[`, numeric(1), "value"),
             estimable = d$estimable,
             regular = vapply(g, `[[`, logical(1), "regular"),
             cluster_lower95 = NA_real_, cluster_upper95 = NA_real_, cluster_df = NA_real_,
             cluster_se_log_ratio = NA_real_)]
  valid <- which(job$estimable & job$regular & job$pressure_class != "primary_minimal")
  if (is.null(covariance)) {
    comp <- compress_study_gls(m)
    covariance <- list(comp = comp, robust = vcovCR(comp$fit, cluster=comp$cluster, type="CR2"))
  }
  if (length(valid)) {
    tests <- linear_contrast(covariance$comp$fit, vcov=covariance$robust,
      contrasts=G[valid,,drop=FALSE], p_values=FALSE)
    df <- if (!is.null(tests$df)) tests$df else tests$df_Satt
    # Log-domain endpoints are retained so overflow is distinguishable from missing inference.
    log_lower <- log(job$ratio[valid]) - qt(.975, df) * tests$SE
    log_upper <- log(job$ratio[valid]) + qt(.975, df) * tests$SE
    job[valid, `:=`(cluster_lower95 = exp(log_lower), cluster_upper95 = exp(log_upper),
      cluster_df = df, cluster_se_log_ratio = tests$SE)]
  }
  job[pressure_class == "primary_minimal" & estimable & regular,
      `:=`(ratio=1, cluster_lower95=1, cluster_upper95=1)]
  job[, inference_ratio := fifelse(estimable & regular, ratio, NA_real_)]
  list(results = job, gradients = G, covariance = covariance)
}

ci_buckets <- function(x) {
  x <- copy(x)
  x[, radius_pct := 100 * pmax(abs(cluster_lower95 / ratio - 1),
                              abs(cluster_upper95 / ratio - 1))]
  # Right-closed cut assigns exact boundaries to the smallest enclosing bucket.
  x[, bucket := as.character(cut(radius_pct,
    breaks=c(-Inf,25,50,100,200,500,Inf),
    labels=c("<=25%","25-50%","50-100%","100-200%","200-500%",">500%"), right=TRUE))]
  x[is.infinite(radius_pct) & !is.na(radius_pct), bucket := ">500%"]
  x[!estimable | !regular | is.na(radius_pct) | !is.finite(ratio) | ratio == 0,
    bucket := "Unavailable"]
  x[, very_low_df := is.finite(cluster_df) & cluster_df < 4]
  x
}
