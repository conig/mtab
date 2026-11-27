#' Extract numeric results for an ordered sequence of regression models
#'
#' Extract once, then use the same numbers for a table, an inline result, or
#' a calculation. Fits are kept in the order supplied; they are not refitted.
#'
#' @param ... One or more fitted models, optionally named, or one list of fits.
#'   Names become table headings; unnamed fits are headed `Model 1`,
#'   `Model 2`, etc., by position. A directly supplied fit symbol can be
#'   used for inline lookup even if it has a different table heading. For
#'   a list, use its element names or positions instead.
#' @section Supported fits:
#'   Supports lm, glm, lmerMod, glmerMod and glmmTMB. Only conditional
#'   fixed effects are reported. Supported scales are Gaussian identity,
#'   binomial logit, Poisson log and negative-binomial log (glmmTMB).
#'   Base glm fits also support quasibinomial logit (OR) and quasipoisson
#'   log (IRR). For these, AIC and BIC are unavailable, and verified
#'   nested fits are compared by an F test using the larger fit's dispersion.
#' @param ci_method Confidence interval method. NULL preserves the model's
#'   default; supported Wald intervals use the fitted model's coefficient
#'   summary when possible. Other methods for non-quasi fits are passed to
#'   parameters. For quasi GLMs, NULL or "wald" gives t-based Wald
#'   intervals using the estimated dispersion.
#' @param ci_level Confidence level, between zero and one.
#' @param compare If `TRUE`, compare each model with its immediate predecessor.
#'   Supply nested fits from simpler to more complex on the same observations.
#'   Unsupported or unverifiable comparisons retain both fits' results and a
#'   reason instead of a statistic. Set `FALSE` to skip all comparisons.
#' @return A `model_sequence` list containing three data frames (no fitted
#'   models or rounding):
#'   * `terms`: coefficient names, link-scale estimates, standard errors and
#'     confidence limits, test statistics and p-values; factor coding when known.
#'   * `models`: one row per fit, with its ID, labels, family, link, sample
#'     and group counts, fit statistics and convergence status (`NA` if unknown).
#'   * `comparisons`: one row per requested adjacent pair. `statistic` is the
#'     change in ordinary R-squared (a proportion) for linear models, an F
#'     statistic for quasi GLMs, or a likelihood-ratio chi-square for other
#'     verified pairs. `df`, `df_residual` and `p_value` are filled where
#'     applicable; `reason` explains a refused comparison.
#' @seealso [h_tab()], [inline_term()], [inline_change()], [model_value()]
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
    fit_terms(fits[[i]], i, ci_method, ci_level)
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
