#' Format a sequence of regression models as a hierarchical table
#'
#' Use the default stacked layout to read down one model at a time. Use
#' `layout = "wide"` to follow the same coefficient across models.
#' Both layouts return a table, not a rendered document.
#'
#' @inheritParams model_sequence
#' @param ... Fitted models in reporting order, a list of fits, or one saved
#'   [model_sequence()]. When supplying a sequence, set `ci_method`,
#'   `ci_level`, and `compare` when creating it, not when formatting it.
#' @inheritParams tab
#' @param conv_fail_label Suffix for model labels when convergence failed.
#'   Use NULL for no suffix.
#' @param convergence_label Alias for conv_fail_label.
#' @param labels Named character vector mapping original coefficient names to
#'   display labels. Matches are exact, not regular expressions. Give the full
#'   name for factor levels and interactions (e.g. `c("wt:hp" = "Weight by power")`).
#' @param omit Character vector of original coefficient names to hide before
#'   labeling. Hiding a main effect does not hide its interactions. Names absent
#'   from a fit are ignored for both options. With factor_rows, a factor name
#'   labels its heading or omits the whole main-effect block. Neither option changes the fits,
#'   model headings, comparisons, or numeric results. Use
#'   `unique(s$terms$term)` on a model_sequence object to see available names.
#' @param model_stats Ordered model statistics for headings (stacked) or footer
#'   rows (wide): `nobs`, `groups`, `r2`, `adj_r2`, `aic`, `bic`, `comparison`.
#'   NULL preserves the layout's defaults; character(0) hides all summaries.
#'   Groups expand to one count per conditional random-effects grouping
#'   factor. Comparisons use only stored pairs, including any refusal reason.
#' @param group_labels Named character vector relabeling grouping factors,
#'   e.g. `c(Subject = "Participants")` when selecting `groups`.
#' @param layout Either `"stacked"` (the default), or `"wide"` for one column
#'   per model. Rows retain first-appearance order. Verified factor main
#'   effects align by factor, level and reference, not coefficient spelling.
#'   Other factor contrasts and interactions with the same coefficient name
#'   align only when their stored coding agrees. Unknown coding is kept
#'   model-specific; intercepts and ordinary numeric terms align by name.
#'   Use original coefficient names for labels and omission. Wide tables
#'   show estimates with CIs, followed by N, ordinary R-squared for
#'   lm fits and any requested comparisons. A dash denotes an absent term or
#'   inapplicable statistic; unavailable estimates or intervals are identified.
#'   Models must share an effect scale and have distinct column headings.
#' @return A `data.table` of class `h_tab`. In stacked layout, each model
#'   heading is followed by its coefficient rows. In wide layout, each model
#'   is a column and model statistics appear below the coefficients. The
#'   `indent` and `convergence` attributes hold presentation metadata.
#' @seealso [tab()] for coefficients alone; [apa_table.h_tab()] to pass an
#'   `h_tab` to papaja.
#' @examples
#' m <- lm(mpg ~ wt, mtcars)
#' h_tab(Weight = m, Power = update(m, . ~ . + hp))
#' h_tab(m, update(m, . ~ . + hp), labels = c(hp = "Horsepower"), omit = "wt")
#' s <- model_sequence(Weight = m, Power = update(m, . ~ . + hp))
#' h_tab(s, layout = "wide", model_stats = c("nobs", "r2", "comparison"))
#' @export
h_tab <- function(
  ...,
  ci_method = NULL,
  transf = NULL,
  transf_name = NULL,
  conv_fail_label = "(DNC)",
  ci_level = 0.95,
  compare = TRUE,
  convergence_label = conv_fail_label,
  labels = NULL,
  omit = NULL,
  layout = c("stacked", "wide"),
  columns = NULL,
  factor_rows = FALSE,
  model_stats = NULL,
  group_labels = NULL
) {
  layout <- match.arg(layout)
  validate_display(labels, omit, factor_rows, columns)
  if (layout == "wide" && (!is.null(columns) || factor_rows)) {
    stop(
      "columns and factor_rows apply to stacked tables, not wide layout.",
      call. = FALSE
    )
  }
  dots <- list(...)
  if (length(dots) == 1L && inherits(dots[[1]], "model_sequence")) {
    if (!missing(ci_method) || !missing(ci_level) || !missing(compare)) {
      stop(
        "Set extraction and comparison options when creating model_sequence()."
      )
    }
    x <- dots[[1]]
  } else {
    x <- model_sequence(
      ...,
      ci_method = ci_method,
      ci_level = ci_level,
      compare = compare
    )
  }
  headings <- x$models$label
  failed <- which(!x$models$converged)
  if (length(failed) && !is.null(convergence_label)) {
    headings[failed] <- paste0(headings[failed], convergence_label)
  }
  custom_stats <- !is.null(model_stats)
  if (layout == "wide" && !custom_stats) {
    model_stats <- c("nobs", if (any(x$models$kind == "lm")) "r2", "comparison")
  }
  if (is.null(model_stats) && !is.null(group_labels)) {
    stop("Select 'groups' in model_stats to use group_labels.", call. = FALSE)
  }
  cells <- if (!is.null(model_stats)) {
    stat_cells(x, model_stats, group_labels, !custom_stats)
  }
  if (layout == "wide") {
    return(wide_table(x, headings, labels, omit, transf, transf_name, cells))
  }

  blocks <- lapply(seq_len(nrow(x$models)), function(i) {
    m <- x$models[i, ]
    terms <- x$terms[x$terms$model_id == i, , drop = FALSE]
    block <- format_terms(terms, m$effect, transf, transf_name, columns)
    header <- block[1L, ]
    for (col in names(header)) {
      header[[col]] <- ""
    }
    header$Term <- headings[i]

    if (custom_stats) {
      if (any(names(cells) %in% names(header))) {
        stop(
          "Model statistic labels must differ from coefficient columns.",
          call. = FALSE
        )
      }
      for (title in names(cells)) {
        header[[title]] <- cells[[title]][i]
      }
    } else {
      cmp <- x$comparisons[x$comparisons$to == i, , drop = FALSE]
      # A refused/absent comparison still has a placeholder in the fit's
      # conventional column. A verified pair carries its own method.
      method <- if (nrow(cmp) && is.na(cmp$reason)) {
        cmp$method
      } else {
        comparison_method(m)
      }
      if (method == "delta_r2") {
        header$R2 <- paste0(number(100 * m$r_squared), "%")
      }
      header[[stacked_comparison_titles[[method]]]] <- if (nrow(cmp)) {
        comparison_cell(cmp, legacy_stacked = TRUE)
      } else {
        " "
      }
    }
    display <- present_terms(block, terms, labels, omit, factor_rows)
    list(
      table = data.table::rbindlist(
        list(header, display$table),
        use.names = TRUE,
        fill = TRUE
      ),
      depth = c(0L, display$depth + 1L)
    )
  })
  out <- data.table::rbindlist(
    lapply(blocks, `[[`, "table"),
    use.names = TRUE,
    fill = TRUE
  )
  if (!is.null(columns)) {
    # A semantic key can have several printed headings (e.g. t and z).
    # Keep those together, ahead of model statistics, even for mixed fits.
    selected <- lapply(seq_along(columns), function(j) {
      unique(vapply(blocks, function(b) names(b$table)[j + 1L], character(1)))
    })
    data.table::setcolorder(out, c("Term", unlist(selected, use.names = FALSE)))
  }
  if (custom_stats && length(cells)) {
    data.table::setcolorder(
      out,
      c(setdiff(names(out), names(cells)), names(cells))
    )
  }
  out[is.na(out)] <- " "
  attr(out, "indent") <- indent_masks(unlist(lapply(blocks, `[[`, "depth")))
  conv <- x$models$converged
  attr(out, "convergence") <- conv
  class(out) <- c("h_tab", class(out))
  out
}

display_labels <- function(terms, labels) {
  idx <- match(terms, names(labels))
  hits <- !is.na(idx)
  if (any(hits)) {
    terms[hits] <- unname(labels[idx[hits]])
  }
  terms
}

validate_display <- function(labels, omit, factor_rows, columns) {
  if (
    !is.null(labels) &&
      (!is.character(labels) ||
        !is.null(dim(labels)) ||
        anyNA(labels) ||
        (length(labels) && is.null(names(labels))) ||
        anyNA(names(labels)) ||
        any(!nzchar(names(labels))) ||
        anyDuplicated(names(labels)))
  ) {
    stop(
      "labels must be a character vector with unique, non-empty coefficient names and no NAs."
    )
  }
  if (
    !is.null(omit) &&
      (!is.character(omit) ||
        !is.null(dim(omit)) ||
        anyNA(omit) ||
        any(!nzchar(omit)))
  ) {
    stop("omit must be a character vector of non-empty coefficient names.")
  }
  if (
    !is.logical(factor_rows) || length(factor_rows) != 1L || is.na(factor_rows)
  ) {
    stop("factor_rows must be TRUE or FALSE.", call. = FALSE)
  }
  allowed <- c("effect_ci", "estimate", "se", "statistic", "p")
  if (
    !is.null(columns) &&
      (!is.character(columns) ||
        !is.null(dim(columns)) ||
        !length(columns) ||
        anyDuplicated(columns) ||
        !all(columns %in% allowed))
  ) {
    stop(
      "columns must contain distinct keys from: ",
      paste(allowed, collapse = ", "),
      call. = FALSE
    )
  }
}
