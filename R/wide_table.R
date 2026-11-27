wide_table <- function(x, headings, labels, omit, transf, transf_name, cells) {
  m <- x$models
  t <- x$terms
  if (anyDuplicated(c("Term", headings)))
    stop("Wide tables need unique model headings distinct from 'Term'.", call. = FALSE)
  if (length(unique(m$effect)) != 1L)
    stop("Wide tables require one effect scale; use separate tables or layout = 'stacked'.",
         call. = FALSE)
  if (anyDuplicated(t[c("model_id", "term")]))
    stop("Multiple coefficients have the same term key within a model.", call. = FALSE)
  cell <- estimate_ci(t, m$effect[1], transf, transf_name)
  cell$text[cell$missing_ci] <- paste(number(cell$estimate[cell$missing_ci]), "[CI unavailable]")
  cell$text[is.na(cell$estimate)] <- "Unavailable"

  keys <- setdiff(unique(t$term), omit)
  stub <- display_labels(keys, labels)
  # Only append the effect/CI label to coefficients, not to fit statistics.
  if (length(keys)) stub <- sprintf("%s, %s [%s%% CI]", stub, cell$label, cell$level)
  dash <- "\u2014"
  out <- data.table::data.table(Term = c(stub, names(cells)))
  for (i in seq_len(nrow(m))) {
    rows <- which(t$model_id == m$model_id[i])
    pos <- rows[match(keys, t$term[rows])]
    values <- cell$text[pos]
    values[is.na(pos)] <- dash
    footer <- vapply(cells, `[[`, character(1), i, USE.NAMES = FALSE)
    out[[headings[i]]] <- c(values, footer)
  }
  attr(out, "indent") <- list(rep(FALSE, nrow(out)))
  attr(out, "convergence") <- m$converged
  class(out) <- c("h_tab", class(out))
  out
}
