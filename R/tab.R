#' Format the coefficients of one model
#'
#' Use `tab()` for one fit when you only need coefficient rows. Estimates and
#' confidence limits are displayed as coefficients (`b`), odds ratios (OR),
#' or incidence rate ratios (IRR), according to the family and link.
#'
#' @param model One fitted regression model; see [model_sequence()] for
#'   supported classes, families and links.
#' @inheritParams model_sequence
#' @param transf Optional increasing transformation of the link-scale estimate
#'   and interval endpoints (never the SE). Defaults to exponentiation for
#'   ORs and IRRs and identity otherwise.
#' @param transf_name Display label for the transformed estimate.
#' @param replace Optional named character vector applied to the final term
#'   labels: names are regular expressions and values are replacements.
#'   For exact coefficient names, prefer `labels`.
#' @param columns Optional character vector of coefficient columns, in display
#'   order: `effect_ci` (display-scale estimate and CI), `estimate` (untransformed
#'   coefficient), `se` (untransformed SE), `statistic` (t or z), and `p`.
#'   NULL keeps the original columns. Term and model summaries are not selected.
#' @param factor_rows Group factor main effects under their variable names?
#'   For verified indicator coding, show level names and, if present, the
#'   zero-coded reference. Otherwise retain contrast coefficient names and
#'   do not invent a reference. If no reliable design or assignment is
#'   available, leave the rows ungrouped. Interactions stay as individual
#'   coefficients. Applies to tab() and stacked h_tab(), not wide tables.
#' @param labels Named display labels for original coefficients or factor headings.
#' @param omit Original coefficients to hide; with factor_rows enabled, a
#'   factor name hides its main-effect block, not its interactions.
#' @return A `data.table` with a `Term` column and formatted character columns.
#'   With `factor_rows = TRUE`, it also has class `h_tab` and row indentation.
#'   For unrounded values use [term_value()] or [model_sequence()].
#' @seealso [h_tab()] for a table with model headings or several fits.
#' @examples
#' m <- glm(am ~ wt, data = mtcars, family = binomial())
#' tab(m, ci_method = "wald", columns = c("effect_ci", "p"),
#'     labels = c(wt = "Weight (1,000 lb)"), omit = "(Intercept)")
#' @export
tab <- function(
  model,
  ci_method = NULL,
  transf = NULL,
  transf_name = NULL,
  replace = NULL,
  ci_level = 0.95,
  columns = NULL,
  factor_rows = FALSE,
  labels = NULL,
  omit = NULL
) {
  validate_display(labels, omit, factor_rows, columns)
  x <- model_sequence(model, ci_method = ci_method, ci_level = ci_level)
  if (nrow(x$models) != 1L) {
    stop("tab() takes one model; use h_tab() for several.")
  }
  out <- format_terms(x$terms, x$models$effect, transf, transf_name, columns)
  display <- present_terms(out, x$terms, labels, omit, factor_rows)
  out <- display$table
  if (factor_rows) {
    attr(out, "indent") <- indent_masks(display$depth)
    class(out) <- c("h_tab", class(out))
  }
  if (length(replace) && !identical(replace, FALSE)) {
    if (is.null(names(replace)) || any(!nzchar(names(replace)))) {
      stop("Supply named term replacements.")
    }
    for (i in seq_along(replace)) {
      out$Term <- gsub(names(replace)[i], replace[i], out$Term)
    }
  }
  out
}

format_terms <- function(terms, effect, transf, transf_name, columns) {
  if (!is.null(terms$reported)) {
    terms <- terms[terms$reported, , drop = FALSE]
  }
  stat <- terms$statistic_type[1]
  if (is.null(columns)) {
    columns <- c(
      "effect_ci",
      if (effect != "b" || !is.null(transf)) "estimate",
      "se",
      if (!is.na(stat)) "statistic",
      "p"
    )
  }
  out <- data.table::data.table(Term = terms$term)
  for (key in columns) {
    switch(
      key,
      effect_ci = {
        cell <- estimate_ci(terms, effect, transf, transf_name)
        out[[sprintf("%s [%s\\%% CI]", cell$label, cell$level)]] <- cell$text
      },
      estimate = {
        out[[if (effect == "b") "b" else paste0("ln", effect)]] <- number(
          terms$estimate
        )
      },
      se = {
        out$SE <- number(terms$std_error)
      },
      statistic = {
        if (is.na(stat)) {
          stop("No t or z statistic is available.", call. = FALSE)
        }
        out[[stat]] <- number(terms$statistic)
      },
      p = {
        out$p <- format_p(terms$p_value)
      }
    )
  }
  out
}

# Shared estimate and interval, on the requested display scale.
estimate_ci <- function(terms, effect, transf, transf_name) {
  custom <- !is.null(transf)
  if (!custom) {
    transf <- if (effect == "b") identity else exp
  }
  if (is.null(transf_name)) {
    transf_name <- if (custom && effect != "b") "estimate" else effect
  }
  est <- transf(terms$estimate)
  lo <- transf(terms$conf_low)
  hi <- transf(terms$conf_high)
  list(
    label = transf_name,
    level = format(100 * unique(terms$ci_level)),
    text = sprintf("%s [%s, %s]", number(est), number(lo), number(hi)),
    estimate = est,
    missing_ci = is.na(lo) | is.na(hi)
  )
}

# Presentation only: preserve the two-decimal estimates and APA p-values
# without requiring a document renderer for a plain data frame.
number <- function(x) {
  out <- formatC(
    0 + round(x * 100) / 100,
    format = "f",
    digits = 2,
    big.mark = ","
  )
  out[is.na(x)] <- ""
  out
}

format_p <- function(p) {
  out <- sub("^0", "", sprintf("%.3f", round(1000 * p) / 1000))
  out[which(p < .001)] <- "< .001"
  out[which(round(1000 * p) == 1000)] <- "> .999"
  out[is.na(p)] <- ""
  out
}
