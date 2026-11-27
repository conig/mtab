#' Format a sequence of regression models as a hierarchical table
#'
#' @inheritParams model_sequence
#' @param ... Fitted models, a list of fits, or an existing model_sequence().
#' @inheritParams tab
#' @param conv_fail_label Suffix for model labels when convergence failed.
#'   Use NULL for no suffix.
#' @param convergence_label Alias for conv_fail_label.
#' @return An h_tab data.table with model headings followed by coefficients,
#'   and indent and convergence attributes for presentation.
#' @examples
#' m <- lm(mpg ~ wt, mtcars)
#' h_tab(Weight = m, Power = update(m, . ~ . + hp))
#' @export
h_tab <- function(..., ci_method = NULL, transf = NULL, transf_name = NULL,
                  conv_fail_label = "(DNC)", ci_level = 0.95, compare = TRUE,
                  convergence_label = conv_fail_label) {
  dots <- list(...)
  if (length(dots) == 1L && inherits(dots[[1]], "model_sequence")) {
    if (!missing(ci_method) || !missing(ci_level) || !missing(compare))
      stop("Set extraction and comparison options when creating model_sequence().")
    x <- dots[[1]]
  } else {
    x <- model_sequence(..., ci_method = ci_method, ci_level = ci_level, compare = compare)
  }
  blocks <- lapply(seq_len(nrow(x$models)), function(i) {
    m <- x$models[i, ]
    terms <- x$terms[x$terms$model_id == i, , drop = FALSE]
    block <- format_terms(terms, m$effect, transf, transf_name)
    header <- block[1L, ]
    for (col in names(header)) header[[col]] <- ""
    header$Term <- m$label
    if (isFALSE(m$converged) && !is.null(convergence_label))
      header$Term <- paste0(header$Term, convergence_label)

    cmp <- x$comparisons[x$comparisons$to == i, , drop = FALSE]
    comparison <- " "
    if (nrow(cmp)) {
      comparison <- if (!is.na(cmp$reason)) {
        paste("Not compared:", cmp$reason)
      } else if (cmp$method == "delta_r2") {
        paste0(number(100 * cmp$statistic), "%")
      } else {
        sprintf("$\\chi^2$(%s) = %s, $p$ = %s", cmp$df,
                number(cmp$statistic), format_p(cmp$p_value))
      }
    }
    if (m$kind == "lm") {
      header$R2 <- paste0(number(100 * m$r_squared), "%")
      header[["$\\triangle R^2$"]] <- comparison
    } else {
      header[["Likelihood Ratio Test"]] <- comparison
    }
    data.table::rbindlist(list(header, block), use.names = TRUE, fill = TRUE)
  })
  out <- data.table::rbindlist(blocks, use.names = TRUE, fill = TRUE)
  out[is.na(out)] <- " "
  attr(out, "indent") <- list(unlist(lapply(blocks, function(b) seq_len(nrow(b)) != 1L)))
  conv <- x$models$converged
  attr(out, "convergence") <- conv
  class(out) <- c("h_tab", class(out))
  out
}
