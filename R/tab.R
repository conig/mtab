#' Format the coefficients of one model
#'
#' @param model One supported fitted model.
#' @inheritParams model_sequence
#' @param transf Optional increasing transformation of the link-scale estimate
#'   and interval endpoints (never the SE). Defaults to exponentiation for
#'   ORs and IRRs and identity otherwise.
#' @param transf_name Display label for the transformed estimate.
#' @param replace Optional named vector of regular-expression replacements for
#'   displayed term labels.
#' @return A data.table of formatted coefficients. Use model_sequence() for
#'   unrounded numeric values.
#' @export
tab <- function(model, ci_method = NULL, transf = NULL, transf_name = NULL,
                replace = NULL, ci_level = 0.95) {
  x <- model_sequence(model, ci_method = ci_method, ci_level = ci_level)
  if (nrow(x$models) != 1L) stop("tab() takes one model; use h_tab() for several.")
  out <- format_terms(x$terms, x$models$effect, transf, transf_name)
  if (length(replace) && !identical(replace, FALSE)) {
    if (is.null(names(replace)) || any(!nzchar(names(replace))))
      stop("Supply named term replacements.")
    for (i in seq_along(replace))
      out$Term <- gsub(names(replace)[i], replace[i], out$Term)
  }
  out
}

format_terms <- function(terms, effect, transf, transf_name) {
  custom <- !is.null(transf)
  if (is.null(transf)) transf <- if (effect == "b") identity else exp
  if (is.null(transf_name)) transf_name <- if (custom && effect != "b") "estimate" else effect
  out <- data.table::data.table(Term = terms$term)
  label <- sprintf("%s [%s\\%% CI]", transf_name, format(100 * unique(terms$ci_level)))
  out[[label]] <- sprintf("%s [%s, %s]", number(transf(terms$estimate)),
                          number(transf(terms$conf_low)), number(transf(terms$conf_high)))
  if (effect != "b" || custom)
    out[[if (effect == "b") "b" else paste0("ln", effect)]] <- number(terms$estimate)
  out$SE <- number(terms$std_error)
  stat <- terms$statistic_type[1]
  if (!is.na(stat)) out[[stat]] <- number(terms$statistic)
  out$p <- format_p(terms$p_value)
  out
}

# Presentation only: preserve the two-decimal estimates and APA p-values
# without requiring a document renderer for a plain data frame.
number <- function(x) {
  out <- formatC(0 + round(x * 100) / 100, format = "f", digits = 2, big.mark = ",")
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
