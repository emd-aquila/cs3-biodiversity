# Exact study-level GLS sufficient statistics for a model with a study
# intercept and one nested block/target intercept. This compression avoids
# dense covariance matrices for studies with hundreds of thousands of pairs.
compress_study_gls <- function(model) {
  X <- lme4::getME(model, "X")
  frame <- model.frame(model)
  y <- model.response(frame)
  vc <- as.data.frame(lme4::VarCorr(model))
  stopifnot(nrow(vc) == 3L, all(is.na(vc$var2)))
  nested <- setdiff(vc$grp, c("study_id", "Residual"))
  stopifnot(length(nested) == 1L)
  nested_ids <- as.character(frame[[nested]])
  study_ids <- as.character(frame$study_id)
  stopifnot(all(vapply(split(study_ids, nested_ids), function(z) length(unique(z)) == 1L, logical(1))))
  residual_var <- vc$vcov[vc$grp == "Residual"]
  nested_var <- vc$vcov[vc$grp == nested]
  study_var <- vc$vcov[vc$grp == "study_id"]
  indexes <- split(seq_len(nrow(X)), study_ids)
  compressed <- lapply(indexes, function(idx) {
    x <- X[idx, , drop=FALSE]
    xy <- cbind(x, y[idx])
    group <- match(nested_ids[idx], unique(nested_ids[idx]))
    n <- tabulate(group)
    group_sum <- rowsum(xy, group, reorder=FALSE)
    # inverse of residual + nested-intercept covariance
    Dinv_xy <- xy / residual_var -
      (group_sum * (nested_var / (residual_var * (residual_var + n * nested_var))))[group, , drop=FALSE]
    Dinv_one <- 1 / (residual_var + n[group] * nested_var)
    # Sherman-Morrison update for the study intercept
    Vinv_xy <- Dinv_xy - outer(Dinv_one, colSums(Dinv_xy)) *
      study_var / (1 + study_var * sum(Dinv_one))
    A <- crossprod(x, Vinv_xy[, seq_len(ncol(x)), drop=FALSE])
    A <- (A + t(A)) / 2
    b <- drop(crossprod(x, Vinv_xy[, ncol(xy)]))
    e <- eigen(A, symmetric=TRUE)
    keep <- e$values > max(e$values) * 1e-10
    stopifnot(min(e$values) > -max(e$values) * 1e-8, any(keep))
    Q <- e$vectors[, keep, drop=FALSE]
    d <- e$values[keep]
    list(X = sqrt(d) * t(Q), y = drop(crossprod(Q, b)) / sqrt(d), A=A, b=b)
  })
  Z <- do.call(rbind, lapply(compressed, `[[`, "X"))
  response <- unlist(lapply(compressed, `[[`, "y"), use.names=FALSE)
  cluster <- rep(names(compressed), vapply(compressed, function(z) nrow(z$X), integer(1)))
  # No intercept is added: it is already a column in Z.
  fit <- lm(response ~ Z - 1)
  # Keep lm's matrix names internally; contrasts are supplied in column order.
  beta_error <- max(abs(unname(coef(fit)) - unname(lme4::fixef(model))))
  covariance_error <- max(abs(solve(crossprod(Z)) - as.matrix(vcov(model))))
  stopifnot(beta_error < 1e-6, covariance_error < 1e-5)
  list(fit=fit, cluster=cluster, Z=Z, response=response,
       beta_error=beta_error, covariance_error=covariance_error,
       stats=compressed)
}

prediction_design <- function(model, newdata) {
  X <- lme4::getME(model, "X")
  terms <- delete.response(terms(lme4::nobars(formula(model))))
  model.matrix(terms, newdata, contrasts.arg=attr(X, "contrasts"))
}

prediction_nullspace <- function(model) {
  frame <- as.data.table(model.frame(model))
  cols <- all.vars(delete.response(terms(lme4::nobars(formula(model)))))
  # Duplicate design rows add no rank information.
  unique_frame <- unique(frame[, ..cols])
  if ("log10_geographic_distance" %in% cols) {
    categories <- setdiff(cols,"log10_geographic_distance")
    unique_frame <- unique_frame[, .SD[unique(c(which.min(log10_geographic_distance),
                                              which.max(log10_geographic_distance)))], by=categories]
  }
  full <- prediction_design(model, as.data.frame(unique_frame))
  estimability::nonest.basis(full)
}

inverse_similarity <- function(eta) pmin(1, pmax(0, plogis(eta) * 1.002 - .001))

ratio_gradient <- function(target, reference, beta, component) {
  a <- sum(target * beta); b <- sum(reference * beta)
  if (component == "abundance") {
    valid <- a > 0 && b > 0
    value <- a^2 / b^2
    gradient <- 2 * target/a - 2 * reference/b
  } else {
    fa <- inverse_similarity(a); fb <- inverse_similarity(b)
    valid <- fa > 0 && fa < 1 && fb > 0 && fb < 1
    value <- fa/fb
    gradient <- 1.002*plogis(a)*(1-plogis(a))/fa*target -
      1.002*plogis(b)*(1-plogis(b))/fb*reference
  }
  list(value=value, gradient=gradient, regular=valid, target_eta=a, reference_eta=b)
}

markdown_table <- function(x) c(
  paste0("| ", paste(names(x), collapse=" | "), " |"),
  paste0("| ", paste(rep("---", ncol(x)), collapse=" | "), " |"),
  apply(as.data.frame(x), 1, function(z) paste0("| ", paste(trimws(z), collapse=" | "), " |")))
