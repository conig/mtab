# Two independent extraction contracts. Model-level inline lookups need
# only one summary row, never coefficient estimates or intervals.
model_info <- function(m, i, label, source_name) UseMethod("model_info")

#' @export
model_info.default <- function(m, i, label, source_name) {
  stop("Not a supported fitted model: ", label, call. = FALSE)
}

# Multivariate lm coefficients don't belong in a univariate table.
#' @export
model_info.mlm <- model_info.default

#' @export
model_info.lm <- function(m, i, label, source_name) {
  info_row(m, i, label, source_name, "lm", sm = summary(m))
}

#' @export
model_info.glm <- function(m, i, label, source_name) {
  info_row(m, i, label, source_name, "glm", converged = isTRUE(m$converged))
}

#' @export
model_info.lmerMod <- function(m, i, label, source_name) {
  lme4_info(m, i, label, source_name, "lmerMod")
}

#' @export
model_info.glmerMod <- function(m, i, label, source_name) {
  lme4_info(m, i, label, source_name, "glmerMod")
}

#' @export
model_info.glmmTMB <- function(m, i, label, source_name) {
  require_engine("glmmTMB")
  info_row(
    m,
    i,
    label,
    source_name,
    "glmmTMB",
    flist = glmmTMB::getME(m, "flist"),
    converged = mixed_convergence(m)
  )
}

lme4_info <- function(m, i, label, source_name, kind) {
  require_engine("lme4")
  info_row(
    m,
    i,
    label,
    source_name,
    kind,
    flist = lme4::getME(m, "flist"),
    converged = mixed_convergence(m)
  )
}

require_engine <- function(engine) {
  if (!requireNamespace(engine, quietly = TRUE)) {
    stop("Install ", engine, " to extract this fit.")
  }
}

info_row <- function(
  m,
  i,
  label,
  source_name,
  kind,
  sm = NULL,
  flist = NULL,
  converged = NA
) {
  fam <- stats::family(m)
  data.frame(
    model_id = i,
    label = label,
    source_name = source_name,
    kind = kind,
    family = fam$family,
    link = fam$link,
    effect = effect_label(fam$family, fam$link, kind),
    n = stats::nobs(m),
    r_squared = if (is.null(sm)) NA_real_ else sm$r.squared,
    adj_r_squared = if (is.null(sm)) NA_real_ else sm$adj.r.squared,
    aic = stats::AIC(m),
    bic = stats::BIC(m),
    groups = I(list(fitted_groups(m, flist))),
    converged = converged
  )
}

# Engine grouping vectors are aligned with the fitted frame, including subset
# and na.action. Count observed IDs, not declared (possibly unused) levels.
fitted_groups <- function(m, flist) {
  if (!length(flist)) {
    return(integer())
  }
  used <- stats::complete.cases(stats::model.response(stats::model.frame(m)))
  vapply(flist, function(f) length(unique(f[used & !is.na(f)])), integer(1))
}


fit_terms <- function(m, i, ci_method, ci_level) UseMethod("fit_terms")

#' @export
fit_terms.lm <- function(m, i, ci_method, ci_level) {
  beta <- stats::coef(m)
  p <- if (
    identical(class(m), "lm") &&
      (is.null(ci_method) || identical(ci_method, "wald"))
  ) {
    native_wald(stats::coef(summary(m)), beta, ci_level, stats::df.residual(m))
  }
  if (is.null(p)) {
    p <- parameter_summary(m, ci_method, ci_level)
  }
  term_rows(m, i, ci_level, p, beta)
}

#' @export
fit_terms.glm <- function(m, i, ci_method, ci_level) {
  beta <- stats::coef(m)
  p <- if (is_quasi_glm("glm", stats::family(m)$family)) {
    quasi_parameters(m, ci_level, ci_method)
  } else if (
    identical(class(m), c("glm", "lm")) && identical(ci_method, "wald")
  ) {
    # NULL can request profile intervals for glm; don't substitute Wald.
    native_wald(stats::coef(summary(m)), beta, ci_level, stats::df.residual(m))
  }
  if (is.null(p)) {
    p <- parameter_summary(m, ci_method, ci_level)
  }
  term_rows(m, i, ci_level, p, beta)
}

#' @export
fit_terms.merMod <- function(m, i, ci_method, ci_level) {
  term_rows(
    m,
    i,
    ci_level,
    parameter_summary(m, ci_method, ci_level),
    lme4::fixef(m, add.dropped = TRUE)
  )
}

#' @export
fit_terms.glmmTMB <- function(m, i, ci_method, ci_level) {
  beta <- glmmTMB::fixef(m)$cond
  p <- if (
    identical(class(m), "glmmTMB") &&
      !isTRUE(m$modelInfo$REML) &&
      is.null(m$modelInfo$map) &&
      (is.null(ci_method) || identical(ci_method, "wald"))
  ) {
    native_wald(summary(m)$coefficients$cond, beta, ci_level, Inf)
  }
  if (is.null(p)) {
    p <- parameter_summary(m, ci_method, ci_level, component = "conditional")
    if ("Component" %in% names(p)) {
      p <- p[p$Component == "conditional", , drop = FALSE]
    }
  }
  term_rows(m, i, ci_level, p, beta)
}

# For ordinary fits the native coefficient matrix already holds every field
# except the Wald limits. Defer to parameters for nonstandard/aliased rows
# and names it normalizes, rather than changing the saved lookup keys.
native_wald <- function(coefs, beta, level, df) {
  # Some engine versions or nonstandard fits have no usable summary matrix.
  coefs <- tryCatch(coefs, error = function(e) NULL)
  if (
    !is.matrix(coefs) ||
      !length(beta) ||
      !identical(rownames(coefs), names(beta)) ||
      any(grepl("`", names(beta), fixed = TRUE)) ||
      !all(is.finite(coefs))
  ) {
    return(NULL)
  }
  cols <- colnames(coefs)
  if (identical(cols, c("Estimate", "Std. Error", "z value", "Pr(>|z|)"))) {
    stat <- "z"
    critical <- stats::qnorm((1 + level) / 2)
  } else if (
    identical(cols, c("Estimate", "Std. Error", "t value", "Pr(>|t|)")) &&
      is.finite(df) &&
      df > 0
  ) {
    stat <- "t"
    critical <- stats::qt((1 + level) / 2, df)
  } else {
    return(NULL)
  }
  margin <- critical * coefs[, 2]
  p <- data.frame(
    Parameter = rownames(coefs),
    Coefficient = coefs[, 1],
    SE = coefs[, 2],
    CI_low = coefs[, 1] - margin,
    CI_high = coefs[, 1] + margin,
    p = coefs[, 4]
  )
  p[[stat]] <- coefs[, 3]
  p
}

parameter_summary <- function(m, ci_method, ci_level, ...) {
  as.data.frame(parameters::model_parameters(
    m,
    ci = ci_level,
    ci_method = ci_method,
    effects = "fixed",
    ...
  ))
}

term_rows <- function(m, i, ci_level, p, beta) {
  stat <- intersect(c("t", "z"), names(p))
  # Distinguish aliased coefficients from terms absent from a model.
  dropped <- setdiff(names(beta)[is.na(beta)], p$Parameter)
  reported <- seq_len(nrow(p))
  if (length(dropped)) {
    p <- p[c(reported, rep(NA_integer_, length(dropped))), , drop = FALSE]
    p$Parameter[is.na(p$Parameter)] <- dropped
  }
  data.frame(
    model_id = i,
    component = "conditional",
    term = p$Parameter,
    factor_metadata(m, p$Parameter),
    reported = seq_len(nrow(p)) %in% reported,
    scale = "link",
    estimate = p$Coefficient,
    std_error = p$SE,
    conf_low = p$CI_low,
    conf_high = p$CI_high,
    ci_level = ci_level,
    statistic_type = if (length(stat)) stat[1] else NA_character_,
    statistic = if (length(stat)) p[[stat[1]]] else NA_real_,
    p_value = if (is.null(p$p)) NA_real_ else p$p
  )
}
