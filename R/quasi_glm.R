# A quasi fit estimates dispersion. Use the same t tests as summary.glm
# and construct intervals on the link scale before any OR/IRR formatting.
quasi_parameters <- function(model, ci_level, ci_method) {
  if (!is.null(ci_method) && !identical(ci_method, "wald")) {
    stop("For quasi GLMs, use ci_method = 'wald' or NULL.", call. = FALSE)
  }
  coefs <- stats::coef(summary(model))
  df <- stats::df.residual(model)
  critical <- if (df > 0) stats::qt((1 + ci_level) / 2, df) else NA_real_
  margin <- critical * coefs[, 2]
  data.frame(
    Parameter = rownames(coefs),
    Coefficient = coefs[, 1],
    SE = coefs[, 2],
    CI_low = coefs[, 1] - margin,
    CI_high = coefs[, 1] + margin,
    t = coefs[, 3],
    p = coefs[, 4]
  )
}
