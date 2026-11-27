wide_table <- function(x, headings, labels, omit, transf, transf_name) {
  m <- x$models
  t <- x$terms
  pairs <- x$comparisons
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
  comparison_labels <- c(delta_r2 = "\u0394R\u00b2", LRT = "Likelihood ratio test")
  methods <- intersect(names(comparison_labels), pairs$method)
  linear <- any(m$kind == "lm")
  dash <- "\u2014"
  out <- data.table::data.table(Term = c(stub, "N", if (linear) "R\u00b2",
    unname(comparison_labels[methods])))
  for (i in seq_len(nrow(m))) {
    rows <- which(t$model_id == m$model_id[i])
    pos <- rows[match(keys, t$term[rows])]
    values <- cell$text[pos]
    values[is.na(pos)] <- dash
    values <- c(values, as.character(m$n[i]))
    if (linear) {
      r2 <- if (m$kind[i] != "lm") dash else if (is.na(m$r_squared[i])) "Unavailable" else
        paste0(number(100 * m$r_squared[i]), "%")
      values <- c(values, r2)
    }
    cmp <- pairs[pairs$to == m$model_id[i], , drop = FALSE]
    for (method in methods) {
      values <- c(values, if (nrow(cmp) && cmp$method == method) wide_change(cmp) else dash)
    }
    out[[headings[i]]] <- values
  }
  attr(out, "indent") <- list(rep(FALSE, nrow(out)))
  attr(out, "convergence") <- m$converged
  class(out) <- c("h_tab", class(out))
  out
}

wide_change <- function(cmp) {
  if (!is.na(cmp$reason)) return(paste("Not compared:", cmp$reason))
  if (is.na(cmp$statistic)) return("Unavailable")
  if (cmp$method == "delta_r2") return(paste0(number(100 * cmp$statistic), "%"))
  format_lrt(cmp)
}
