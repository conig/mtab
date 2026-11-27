# Capture only coefficient-to-factor mappings, not the design matrix or fit.
# No interaction or arbitrary coefficient is classified by its printed name.
factor_metadata <- function(model, keys) {
  out <- data.frame(
    factor_name = rep(NA_character_, length(keys)),
    factor_level = NA_character_,
    reference = NA_character_
  )
  # NULL: no factor coding to compare. FALSE: unknown; keep model-local.
  # Otherwise keep the fitted basis (once per term) for non-indicator
  # contrasts and interactions. No individual observations are retained.
  out$wide_basis <- I(vector("list", length(keys)))
  lm_fit <- inherits(model, "lm")
  frame <- if (lm_fit) model$model else stats::model.frame(model)
  if (is.null(frame)) {
    if (length(model$contrasts)) {
      out$wide_basis[keys != "(Intercept)"] <- list(FALSE)
    }
    return(out)
  }
  tt <- stats::terms(model)
  vars <- vapply(
    as.list(attr(tt, "variables"))[-1L],
    function(v) {
      if (is.symbol(v)) {
        as.character(v)
      } else {
        paste(deparse(v, width.cutoff = 500L), collapse = "")
      }
    },
    character(1)
  )
  factors <- attr(tt, "factors")
  categorical <- vapply(
    vars,
    function(v) is.factor(frame[[v]]) || is.character(frame[[v]]),
    logical(1)
  )
  if (!length(factors) || !any(factors[categorical, , drop = FALSE] != 0)) {
    return(out)
  }
  out$wide_basis[keys != "(Intercept)"] <- list(FALSE)
  candidates <- which(attr(tt, "order") == 1L)
  # A direct factor column (including an evaluated factor transformation).
  sources <- vapply(
    candidates,
    function(j) {
      v <- vars[factors[, j] != 0]
      if (
        length(v) == 1L && (is.factor(frame[[v]]) || is.character(frame[[v]]))
      ) {
        v
      } else {
        NA_character_
      }
    },
    character(1)
  )
  # lm/glm do not usually retain x. Replay only stored contrast matrices or
  # standard contrast specifications on the saved model frame, never refit or
  # run an arbitrary contrast function that may have changed since fitting.
  X <- if (lm_fit) model[["x", exact = TRUE]]
  if (is.null(X)) {
    if (
      lm_fit &&
        (is.null(model$contrasts) ||
          !all(vapply(
            model$contrasts,
            function(z) {
              is.matrix(z) ||
                (is.character(z) &&
                  length(z) == 1L &&
                  z %in%
                    c(
                      "contr.treatment",
                      "contr.SAS",
                      "contr.sum",
                      "contr.helmert",
                      "contr.poly"
                    ))
            },
            logical(1)
          )))
    ) {
      return(out)
    }
    X <- tryCatch(stats::model.matrix(model), error = function(e) NULL)
    if (lm_fit && !identical(colnames(X), names(stats::coef(model)))) {
      return(out)
    }
  }
  assignment <- attr(X, "assign")
  if (is.null(X) || length(assignment) != ncol(X) || nrow(X) != nrow(frame)) {
    return(out)
  }
  # Factor columns with the same spelling may have different meanings even
  # inside interactions. Compare the whole basis, not one column in isolation.
  specs <- attr(X, "contrasts")
  for (j in seq_len(ncol(factors))) {
    cols <- which(assignment == j)
    rows <- stats::na.omit(match(colnames(X)[cols], keys))
    vs <- which(categorical & factors[, j] != 0)
    if (!length(vs)) {
      out$wide_basis[rows] <- list(NULL)
    } else if (is.null(attr(X, "col.dropped"))) {
      basis <- lapply(vs, function(v) {
        name <- vars[v]
        spec <- specs[[name]]
        standard <- is.character(spec) &&
          length(spec) == 1L &&
          spec %in%
            c(
              "contr.treatment",
              "contr.SAS",
              "contr.sum",
              "contr.helmert",
              "contr.poly"
            )
        if (!is.matrix(spec) && !standard) {
          return(NULL)
        }
        list(
          factor = name,
          levels = levels(as.factor(frame[[name]])),
          contrast = spec,
          coding = unname(factors[v, j])
        )
      })
      if (all(lengths(basis) > 0L)) {
        out$wide_basis[rows] <- list(list(
          basis = basis,
          intercept = attr(tt, "intercept"),
          columns = colnames(X)[cols]
        ))
      }
    }
  }
  for (k in which(!is.na(sources))) {
    j <- candidates[k]
    cols <- which(assignment == j)
    if (!length(cols)) {
      next
    }
    rows <- match(colnames(X)[cols], keys)
    found <- !is.na(rows)
    out$factor_name[rows[found]] <- sources[k]
    f <- as.factor(frame[[sources[k]]])
    first <- match(levels(f), as.character(f))
    if (anyNA(first) || anyNA(f) || !is.null(attr(X, "col.dropped"))) {
      next
    }
    coding <- as.matrix(X[first, cols, drop = FALSE])
    # Treatment coding: one indicator per non-reference level, zero for the
    # reference. No-intercept cell means can instead have one per level.
    if (
      !all(coding %in% 0:1) ||
        any(colSums(coding) != 1) ||
        any(rowSums(coding) > 1) ||
        sum(rowSums(coding) == 0) > 1 ||
        !all(vapply(
          seq_along(cols),
          function(h) {
            isTRUE(all(X[, cols[h]] == coding[as.integer(f), h]))
          },
          logical(1)
        ))
    ) {
      next
    }
    out$factor_level[rows[found]] <- levels(f)[max.col(t(coding))[found]]
    out$wide_basis[rows[found]] <- list(NULL)
    ref <- levels(f)[rowSums(coding) == 0]
    if (length(ref)) out$reference[rows[found]] <- ref
  }
  out
}

# Return the displayed rows and their depth relative to a model heading.
present_terms <- function(block, terms, labels, omit, factor_rows) {
  raw <- block$Term
  if (!factor_rows) {
    if (length(omit)) {
      block <- block[!raw %in% omit, ]
    }
    block$Term <- display_labels(block$Term, labels)
    return(list(table = block, depth = integer(nrow(block))))
  }
  if (is.null(terms$factor_name)) {
    stop("Recreate the model_sequence() to use factor_rows.", call. = FALSE)
  }
  meta <- terms[match(raw, terms$term), , drop = FALSE]
  group <- meta$factor_name
  keep <- !(raw %in% omit | group %in% omit)
  block <- block[keep, ]
  raw <- raw[keep]
  group <- group[keep]
  meta <- meta[keep, , drop = FALSE]
  text <- display_labels(raw, labels)
  if (all(is.na(group))) {
    block$Term <- text
    return(list(table = block, depth = integer(nrow(block))))
  }

  # Build the row plan before indexing the table. Synthetic rows carry no
  # estimate, test, or p-value; they never enter the numeric model_sequence.
  chunks <- lapply(which(is.na(group) | !duplicated(group)), function(i) {
    if (is.na(group[i])) {
      return(data.frame(row = i, text = text[i], depth = 0L))
    }
    members <- which(group == group[i])
    level <- meta$factor_level[members]
    named <- !is.na(level) & !(raw[members] %in% names(labels))
    text[members[named]] <- level[named]
    ref <- meta$reference[i]
    extra <- c(
      display_labels(group[i], labels),
      if (!is.na(ref)) paste0(ref, " (reference)")
    )
    data.frame(
      row = c(rep(NA_integer_, length(extra)), members),
      text = c(extra, text[members]),
      depth = c(0L, rep(1L, length(extra) - 1L + length(members)))
    )
  })
  plan <- do.call(rbind, chunks)
  result <- block[plan$row, ]
  synthetic <- is.na(plan$row)
  for (col in names(result)) {
    result[[col]][synthetic] <- ""
  }
  result$Term <- plan$text
  list(table = result, depth = plan$depth)
}

indent_masks <- function(depth) {
  masks <- list(depth >= 1L)
  if (any(depth >= 2L)) {
    masks[[2L]] <- depth >= 2L
  }
  masks
}
