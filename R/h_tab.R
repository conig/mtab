#' Format a sequence of regression models as a hierarchical table
#'
#' @inheritParams model_sequence
#' @param ... Fitted models, a list of fits, or an existing model_sequence().
#' @inheritParams tab
#' @param conv_fail_label Suffix for model labels when convergence failed.
#'   Use NULL for no suffix.
#' @param convergence_label Alias for conv_fail_label.
#' @param labels Named character vector mapping original coefficient names to
#'   display labels. Matches are exact, not regular expressions. Give the full
#'   name for factor levels and interactions (e.g. `c("wt:hp" = "Weight by power")`).
#' @param omit Character vector of original coefficient names to hide before
#'   labeling. Hiding a main effect does not hide its interactions. Names absent
#'   from a fit are ignored for both options. Neither option changes the fits,
#'   model headings, comparisons, or numeric results. Use
#'   `unique(s$terms$term)` on a model_sequence object to see available names.
#' @param layout Either `"stacked"` (the default), or `"wide"` for one column
#'   per model. Wide tables align original coefficient names in first-appearance
#'   order and show estimates with CIs, followed by N, ordinary R-squared for
#'   lm fits and any requested comparisons. A dash denotes an absent term or
#'   inapplicable statistic; unavailable estimates or intervals are identified.
#'   Models must share an effect scale and have distinct column headings.
#' @return An h_tab data.table with model headings followed by coefficients,
#'   and indent and convergence attributes for presentation.
#' @examples
#' m <- lm(mpg ~ wt, mtcars)
#' h_tab(Weight = m, Power = update(m, . ~ . + hp))
#' h_tab(m, update(m, . ~ . + hp), labels = c(hp = "Horsepower"), omit = "wt")
#' h_tab(Weight = m, Power = update(m, . ~ . + hp), layout = "wide")
#' @export
h_tab <- function(..., ci_method = NULL, transf = NULL, transf_name = NULL,
                  conv_fail_label = "(DNC)", ci_level = 0.95, compare = TRUE,
                  convergence_label = conv_fail_label, labels = NULL, omit = NULL,
                  layout = c("stacked", "wide")) {
  layout <- match.arg(layout)
  if (!is.null(labels) &&
      (!is.character(labels) || !is.null(dim(labels)) || anyNA(labels) ||
       (length(labels) && is.null(names(labels))) || anyNA(names(labels)) ||
       any(!nzchar(names(labels))) || anyDuplicated(names(labels)))) {
    stop("labels must be a character vector with unique, non-empty coefficient names and no NAs.")
  }
  if (!is.null(omit) &&
      (!is.character(omit) || !is.null(dim(omit)) || anyNA(omit) || any(!nzchar(omit)))) {
    stop("omit must be a character vector of non-empty coefficient names.")
  }
  dots <- list(...)
  if (length(dots) == 1L && inherits(dots[[1]], "model_sequence")) {
    if (!missing(ci_method) || !missing(ci_level) || !missing(compare))
      stop("Set extraction and comparison options when creating model_sequence().")
    x <- dots[[1]]
  } else {
    x <- model_sequence(..., ci_method = ci_method, ci_level = ci_level, compare = compare)
  }
  headings <- x$models$label
  failed <- which(!x$models$converged)
  if (length(failed) && !is.null(convergence_label))
    headings[failed] <- paste0(headings[failed], convergence_label)
  if (layout == "wide")
    return(wide_table(x, headings, labels, omit, transf, transf_name))

  blocks <- lapply(seq_len(nrow(x$models)), function(i) {
    m <- x$models[i, ]
    terms <- x$terms[x$terms$model_id == i, , drop = FALSE]
    block <- format_terms(terms, m$effect, transf, transf_name)
    header <- block[1L, ]
    for (col in names(header)) header[[col]] <- ""
    header$Term <- headings[i]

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
    if (length(omit)) block <- block[!block$Term %in% omit, ]
    block$Term <- display_labels(block$Term, labels)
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

display_labels <- function(terms, labels) {
  idx <- match(terms, names(labels))
  hits <- !is.na(idx)
  if (any(hits)) terms[hits] <- unname(labels[idx[hits]])
  terms
}
