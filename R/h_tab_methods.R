#' apa_table.h_tab
#'
#' htab method for apa_table
#' @param x passed to papaja::apa_table
#' @param caption passed to papaja::apa_table
#' @param note passed to papaja::apa_table
#' @param stub_indents passed to papaja::apa_table
#' @param added_stub_head passed to papaja::apa_table
#' @param col_spanners passed to papaja::apa_table
#' @param midrules passed to papaja::apa_table
#' @param placement passed to papaja::apa_table
#' @param landscape passed to papaja::apa_table
#' @param font_size passed to papaja::apa_table
#' @param escape passed to papaja::apa_table
#' @param span_text_columns passed to papaja::apa_table
#' @param format.args passed to papaja::apa_table
#' @param ... passed to papaja::apa_table
#' @exportS3Method papaja::apa_table
#' @export apa_table.h_tab

apa_table.h_tab <-
  function(x,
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
           ...) {

  class(x) <- "data.frame"

  if(is.null(stub_indents)){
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
