wide_table <- function(x, headings, labels, omit, transf, transf_name, cells) {
  m <- x$models
  t <- x$terms
  if (anyDuplicated(c("Term", headings))) {
    stop(
      "Wide tables need unique model headings distinct from 'Term'.",
      call. = FALSE
    )
  }
  if (length(unique(m$effect)) != 1L) {
    stop(
      "Wide tables require one effect scale; use separate tables or layout = 'stacked'.",
      call. = FALSE
    )
  }
  if (anyDuplicated(t[c("model_id", "term")])) {
    stop(
      "Multiple coefficients have the same term key within a model.",
      call. = FALSE
    )
  }
  t <- t[!t$term %in% omit, , drop = FALSE]
  cell <- estimate_ci(t, m$effect[1], transf, transf_name)
  cell$text[cell$missing_ci] <- paste(
    number(cell$estimate[cell$missing_ci]),
    "[CI unavailable]"
  )
  cell$text[is.na(cell$estimate)] <- "Unavailable"

  plan <- wide_row_plan(t, m, labels)
  stub <- plan$labels
  # Only append the effect/CI label to coefficients, not to fit statistics.
  if (length(stub)) {
    stub <- sprintf("%s, %s [%s%% CI]", stub, cell$label, cell$level)
  }
  dash <- "\u2014"
  out <- data.table::data.table(Term = c(stub, names(cells)))
  for (i in seq_len(nrow(m))) {
    rows <- which(t$model_id == m$model_id[i])
    pos <- rows[match(seq_along(stub), plan$id[rows])]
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

# Use typed tuple fields, not pasted coefficient names, to avoid collisions
# with punctuation in factor levels and user-supplied labels.
wide_row_plan <- function(t, models, labels) {
  if (!nrow(t)) {
    return(list(id = integer(), labels = character()))
  }
  known <- !is.na(t$factor_level)
  if (length(known) != nrow(t)) {
    stop(
      "Recreate the model_sequence() to align wide-table contrasts.",
      call. = FALSE
    )
  }

  # Old saved sequences still identify indicator contrasts, but do not
  # establish the coding of their remaining terms.
  basis <- t$wide_basis
  if (is.null(basis)) {
    basis <- rep(list(FALSE), nrow(t))
  }
  basis_id <- integer(nrow(t))
  seen <- list()
  for (i in which(!known & lengths(basis) > 0L & t$term != "(Intercept)")) {
    spec <- basis[[i]]
    if (identical(spec, FALSE)) {
      basis_id[i] <- -t$model_id[i]
    } else {
      hit <- which(vapply(seen, identical, logical(1), y = spec))
      if (!length(hit)) {
        hit <- length(seen) + 1L
        seen[[hit]] <- spec
      }
      basis_id[i] <- hit
    }
  }
  identity <- data.frame(
    raw = ifelse(known, NA_character_, t$term),
    factor = t$factor_name,
    level = t$factor_level,
    reference = t$reference,
    basis = basis_id
  )
  rank <- data.table::frankv(identity, ties.method = "dense")
  id <- match(rank, unique(rank))
  if (anyDuplicated(data.frame(model = t$model_id, id = id))) {
    stop(
      "Duplicate contrast within a model; cannot align wide rows.",
      call. = FALSE
    )
  }
  # When alternatives exist, make the reason for separate rows visible.
  changed <- vapply(
    split(which(known), t$factor_name[known]),
    function(i) {
      length(unique(t$reference[i])) > 1L
    },
    logical(1)
  )
  ambiguous <- vapply(
    split(id, t$term),
    function(x) length(unique(x)) > 1L,
    logical(1)
  )
  rows <- split(seq_along(id), factor(id, levels = seq_len(max(id))))
  stub <- vapply(
    rows,
    function(rr) {
      i <- rr[1L]
      named <- unique(unname(labels[intersect(t$term[rr], names(labels))]))
      if (length(named) > 1L) {
        stop(
          "Conflicting display labels for the same factor contrast.",
          call. = FALSE
        )
      }
      title <- if (length(named)) named else t$term[i]
      collision <- any(ambiguous[t$term[rr]])
      if (known[i] && (changed[[t$factor_name[i]]] || collision)) {
        detail <- if (is.na(t$reference[i])) {
          paste(t$factor_level[i], "(no reference)")
        } else {
          paste(t$factor_level[i], "vs", t$reference[i])
        }
        if (length(named)) {
          paste0(title, " (", detail, ")")
        } else {
          paste0(t$factor_name[i], ": ", detail)
        }
      } else if (collision) {
        paste0(
          title,
          " (",
          paste(
            models$label[match(t$model_id[rr], models$model_id)],
            collapse = ", "
          ),
          ")"
        )
      } else {
        title
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
  list(id = id, labels = stub)
}
