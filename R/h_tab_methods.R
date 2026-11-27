#' Send an mtab table to papaja with its row indentation
#'
#' Call [papaja::apa_table()] on an `h_tab` object. This method supplies
#' the stored indentation; papaja produces the output for the document.
#' You do not need papaja to create the underlying table.
#'
#' @param x A table from [h_tab()] or from [tab()] with `factor_rows = TRUE`.
#' @param caption,note Optional text above and below the table, respectively.
#' @param stub_indents List identifying the rows to indent at each level.
#'   `NULL` uses mtab's indentation. Supply your own list to override it.
#' @param added_stub_head Heading for an added row-name column, if shown.
#' @param col_spanners Named list of column ranges, e.g.
#'   `list("Models" = c(2, 3))` spans columns two through three.
#' @param midrules Row numbers after which to draw horizontal rules.
#' @param placement LaTeX table placement preference; `"tbp"` allows top,
#'   bottom or a separate page.
#' @param landscape Use landscape orientation where the output format supports it?
#' @param font_size Optional LaTeX font size such as `"small"`.
#' @param escape Escape special LaTeX characters? The default, `FALSE`, keeps
#'   mtab's math markup intact; take care with special characters in labels.
#' @param span_text_columns Span both columns in a two-column PDF document?
#' @param format.args Named list of formatting arguments for numeric values.
#'   Coefficient cells from mtab are already formatted text.
#' @param ... Additional table options forwarded to [papaja::apa_table()],
#'   such as `align`. Some layout options are specific to PDF output.
#' @return The result of [papaja::apa_table()]: table source marked for knitr
#'   to include as-is, rather than an mtab data table.
#' @examples
#' if (requireNamespace("papaja", quietly = TRUE)) {
#'   m <- lm(mpg ~ wt, data = mtcars)
#'   tbl <- h_tab(Weight = m, Power = update(m, . ~ . + hp))
#'   papaja::apa_table(tbl, caption = "Predictors of fuel economy")
#' }
#' @exportS3Method papaja::apa_table
#' @export apa_table.h_tab

apa_table.h_tab <-
  function(
    x,
    caption = NULL,
    note = NULL,
    stub_indents = NULL,
    added_stub_head = NULL,
    col_spanners = NULL,
    midrules = NULL,
    placement = "tbp",
    landscape = FALSE,
    font_size = NULL,
    escape = FALSE,
    span_text_columns = TRUE,
    format.args = NULL,
    ...
  ) {
    class(x) <- "data.frame"

    if (is.null(stub_indents)) {
      stub_indents <- attr(x, "indent")
    }

    papaja::apa_table(
      x,
      caption = caption,
      note = note,
      stub_indents = stub_indents,
      added_stub_head = added_stub_head,
      col_spanners = col_spanners,
      midrules = midrules,
      placement = placement,
      landscape = landscape,
      font_size = font_size,
      escape = escape,
      span_text_columns = span_text_columns,
      format.args = format.args,
      ...
    )
  }
