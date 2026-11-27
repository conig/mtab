#' Extract numeric results for an ordered sequence of regression models
#'
#' @param ... One or more fitted models, optionally named, or one list of fits.
#'   Supports lm, glm, lmerMod, glmerMod and glmmTMB. Only conditional
#'   fixed effects are reported. Supported scales are Gaussian identity,
#'   binomial logit, Poisson log and negative-binomial log (glmmTMB).
#'   Base glm fits also support quasibinomial logit (OR) and quasipoisson
#'   log (IRR). For these, AIC and BIC are unavailable, and verified
#'   nested fits are compared by an F test using the larger fit's dispersion.
#'   Bare fit symbols are also saved as lookup keys for inline reporting,
#'   independently of table labels. For a supplied list, use its element
#'   names or one-based positions; no original object names are inferred.
#' @param ci_method Confidence interval method passed to parameters for
#'   non-quasi fits. For quasi GLMs, NULL or "wald" gives t-based Wald
#'   intervals using the estimated dispersion.
#' @param ci_level Confidence level, between zero and one.
#' @param compare Compare each model with its predecessor? Unsupported or
#'   unverifiable comparisons retain both models and record a reason.
#' @return A model_sequence list of three data frames: terms (estimates, SEs
#'   and intervals on the linear predictor scale, plus factor grouping metadata
#'   when identifiable from the fitted design), models (labels, family,
#'   link, sample size, named counts of observed conditional grouping levels,
#'   AIC, BIC, ordinary and adjusted R-squared for lm, and logical
#'   convergence; NA means unknown), and comparisons (model IDs, method,
#'   change statistic, degrees of freedom (df; plus df_residual for an F test),
#'   p-value and omission reason).
#'   Delta R-squared is a proportion. No fitted models are retained.
#' @examples
#' a <- lm(mpg ~ wt, mtcars)
#' s <- model_sequence(Weight = a, Power = update(a, . ~ . + hp))
#' s$comparisons
#' h_tab(s)
#' @export
model_sequence <- function(
  ...,
  ci_method = NULL,
  ci_level = 0.95,
  compare = TRUE
) {
  inputs <- list(...)
  if (length(inputs) == 1L && identical(class(inputs[[1L]]), "list")) {
    inputs <- inputs[[1L]]
    source_names <- rep(NA_character_, length(inputs))
  } else {
    exprs <- as.list(substitute(list(...)))[-1L]
    source_names <- vapply(
      exprs,
      function(e) {
        if (is.symbol(e)) as.character(e) else NA_character_
      },
      character(1),
      USE.NAMES = FALSE
    )
  }
  fits <- normalize_models(inputs)
  stopifnot(
    is.numeric(ci_level),
    length(ci_level) == 1L,
    ci_level > 0,
    ci_level < 1,
    is.logical(compare),
    length(compare) == 1L,
    !is.na(compare)
  )
  models <- lapply(seq_along(fits), function(i) {
    model_info(fits[[i]], i, names(fits)[i], source_names[i])
  })
  models <- do.call(rbind, models)
  terms <- lapply(seq_along(fits), function(i) {
    args <- list(
      model = fits[[i]],
      ci = ci_level,
      ci_method = ci_method,
      effects = "fixed"
    )
    if (models$kind[i] == "glmmTMB") {
      args$component <- "conditional"
    }
    p <- if (is_quasi_glm(models$kind[i], models$family[i])) {
      quasi_parameters(fits[[i]], ci_level, ci_method)
    } else {
      as.data.frame(do.call(parameters::model_parameters, args))
    }
    if ("Component" %in% names(p)) {
      p <- p[p$Component == "conditional", , drop = FALSE]
    }
    stat <- intersect(c("t", "z"), names(p))
    # Some engines omit aliased coefficients from the parameter summary.
    # Retain their IDs so a wide table can distinguish them from absent terms.
    beta <- switch(
      models$kind[i],
      glmmTMB = glmmTMB::fixef(fits[[i]])$cond,
      lmerMod = ,
      glmerMod = lme4::fixef(fits[[i]], add.dropped = TRUE),
      stats::coef(fits[[i]])
    )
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
      factor_metadata(fits[[i]], p$Parameter),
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
  })
  pairs <- empty_comparisons()
  if (compare && length(fits) > 1L) {
    pairs <- do.call(
      rbind,
      lapply(seq_along(fits)[-1], function(i) {
        compare_pair(fits[[i - 1L]], fits[[i]], models[c(i - 1L, i), ])
      })
    )
  }
  structure(
    list(terms = do.call(rbind, terms), models = models, comparisons = pairs),
    class = "model_sequence"
  )
}
