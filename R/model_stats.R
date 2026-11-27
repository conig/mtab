model_info <- function(m, i, label, source_name) {
  kind <- model_kind(m)
  engine <- switch(
    kind,
    glmmTMB = "glmmTMB",
    glmerMod = "lme4",
    lmerMod = "lme4"
  )
  if (!is.null(engine) && !requireNamespace(engine, quietly = TRUE)) {
    stop("Install ", engine, " to extract this fit.")
  }
  fam <- stats::family(m)
  sm <- if (kind == "lm") summary(m)
  data.frame(
    model_id = i,
    label = label,
    source_name = source_name,
    kind = kind,
    family = fam$family,
    link = fam$link,
    effect = effect_label(fam$family, fam$link, kind),
    n = stats::nobs(m),
    r_squared = if (is.null(sm)) NA_real_ else sm$r.squared,
    adj_r_squared = if (is.null(sm)) NA_real_ else sm$adj.r.squared,
    aic = stats::AIC(m),
    bic = stats::BIC(m),
    groups = I(list(fitted_groups(m, kind))),
    converged = convergence(m, kind)
  )
}

# Engine grouping vectors are aligned with the fitted frame, including subset
# and na.action. Count observed IDs, not declared (possibly unused) levels.
fitted_groups <- function(m, kind) {
  flist <- switch(
    kind,
    glmmTMB = glmmTMB::getME(m, "flist"),
    lmerMod = ,
    glmerMod = lme4::getME(m, "flist")
  )
  if (!length(flist)) {
    return(integer())
  }
  used <- stats::complete.cases(stats::model.response(stats::model.frame(m)))
  vapply(flist, function(f) length(unique(f[used & !is.na(f)])), integer(1))
}

stat_fields <- c(
  nobs = "n",
  r2 = "r_squared",
  adj_r2 = "adj_r_squared",
  aic = "aic",
  bic = "bic"
)
stat_titles <- c(
  nobs = "Observations",
  r2 = "R\u00b2",
  adj_r2 = "Adjusted R\u00b2",
  aic = "AIC",
  bic = "BIC"
)
stat_keys <- c(names(stat_fields), "groups", "comparison")

require_model_field <- function(models, field) {
  if (!field %in% names(models)) {
    stop("Recreate the model_sequence() to access ", field, ".", call. = FALSE)
  }
}

format_model_stat <- function(value, key) {
  out <- if (key %in% c("groups", "nobs")) {
    as.character(value)
  } else if (key %in% c("r2", "adj_r2")) {
    paste0(number(100 * value), "%")
  } else {
    number(value)
  }
  out[is.na(value)] <- "Unavailable"
  out
}

# Named statistic vectors in requested order. Both layouts consume exactly
# these strings; groups and comparisons may expand to multiple headings.
stat_cells <- function(x, keys, group_labels, legacy_wide = FALSE) {
  m <- x$models
  if (
    !is.character(keys) ||
      !is.null(dim(keys)) ||
      anyDuplicated(keys) ||
      !all(keys %in% stat_keys)
  ) {
    stop(
      "model_stats must contain distinct keys from: ",
      paste(stat_keys, collapse = ", "),
      call. = FALSE
    )
  }
  groups <- NULL
  if ("groups" %in% keys) {
    require_model_field(m, "groups")
    groups <- unique(unlist(lapply(m$groups, names), use.names = FALSE))
  }
  if (
    !is.null(group_labels) &&
      (!is.character(group_labels) ||
        !is.null(dim(group_labels)) ||
        is.null(names(group_labels)) ||
        anyNA(group_labels) ||
        any(!nzchar(group_labels)) ||
        anyDuplicated(names(group_labels)) ||
        !all(names(group_labels) %in% groups))
  ) {
    stop(
      "group_labels must map fitted group names to non-empty labels with 'groups' selected.",
      call. = FALSE
    )
  }
  dash <- "\u2014"
  parts <- lapply(keys, function(key) {
    if (key == "groups") {
      titles <- paste("Groups:", groups)
      if (!length(groups)) {
        return(list())
      }
      titles[match(names(group_labels), groups)] <- unname(group_labels)
      return(stats::setNames(
        lapply(groups, function(g) {
          vapply(
            m$groups,
            function(v) {
              if (g %in% names(v)) as.character(v[[g]]) else dash
            },
            character(1)
          )
        }),
        titles
      ))
    }
    if (key == "comparison") {
      pairs <- x$comparisons
      headings <- c(
        delta_r2 = "\u0394R\u00b2",
        LRT = "Likelihood ratio test",
        F = "F test"
      )
      methods <- intersect(names(headings), pairs$method)
      return(stats::setNames(
        lapply(methods, function(method) {
          rows <- which(pairs$method == method)
          values <- rep(dash, nrow(m))
          values[match(pairs$to[rows], m$model_id)] <- vapply(
            rows,
            function(j) {
              comparison_cell(pairs[j, , drop = FALSE])
            },
            character(1)
          )
          values
        }),
        headings[methods]
      ))
    }
    field <- stat_fields[[key]]
    require_model_field(m, field)
    value <- format_model_stat(m[[field]], key)
    if (key %in% c("r2", "adj_r2")) {
      value[m$kind != "lm"] <- dash
    }
    title <- if (legacy_wide && key == "nobs") "N" else stat_titles[[key]]
    stats::setNames(list(value), title)
  })
  cells <- do.call(c, unname(parts))
  if (anyDuplicated(names(cells))) {
    stop("Model statistic labels must be unique.", call. = FALSE)
  }
  cells
}

comparison_cell <- function(cmp) {
  if (!is.na(cmp$reason)) {
    return(paste("Not compared:", cmp$reason))
  }
  if (is.na(cmp$statistic)) {
    return("Unavailable")
  }
  if (cmp$method == "delta_r2") {
    return(paste0(number(100 * cmp$statistic), "%"))
  }
  format_change(cmp)
}

#' Extract or format one model-level statistic
#'
#' @param x One supported fit, or a saved model_sequence(). A comparison
#'   requires a sequence with a verified adjacent pair.
#' @inheritParams inline_term
#' @param stat One of `nobs`, `groups`, `r2`, `adj_r2`, `aic`, `bic`, or
#'   `comparison`. R-squared measures are defined here for lm fits only.
#' @param group Original random-effects grouping factor name (a string);
#'   optional if there is just one. Counts are based on observed groups in
#'   the fitted data (conditional component for glmmTMB), not factor levels.
#' @return model_value() returns an unrounded numeric scalar. R-squared and
#'   its change are proportions; for an LRT or F test, comparison returns the
#'   test statistic. inline_model() formats the value for text: R-squared as a
#'   percentage, or the full comparison fragment as in inline_change().
#'   Unsupported or unavailable values raise an error.
#' @examples
#' m <- lm(mpg ~ wt, mtcars)
#' model_value(m, "nobs")
#' s <- model_sequence(m, Power = update(m, . ~ . + hp))
#' model_value(s, "adj_r2", model = Power)
#' inline_model(s, "comparison", model = Power, from = m)
#' @export
model_value <- function(x, stat, model = NULL, group = NULL, from = NULL) {
  selected_model_stat(
    x,
    stat,
    substitute(model),
    group,
    substitute(from),
    parent.frame(),
    FALSE
  )
}

#' @rdname model_value
#' @export
inline_model <- function(x, stat, model = NULL, group = NULL, from = NULL) {
  selected_model_stat(
    x,
    stat,
    substitute(model),
    group,
    substitute(from),
    parent.frame(),
    TRUE
  )
}

selected_model_stat <- function(x, stat, model, group, from, env, formatted) {
  if (!is_string(stat) || !stat %in% stat_keys) {
    stop(
      "stat must be one of: ",
      paste(stat_keys, collapse = ", "),
      call. = FALSE
    )
  }
  if (!is.null(group) && stat != "groups") {
    stop("group is only for stat = 'groups'.", call. = FALSE)
  }
  if (!is.null(from) && stat != "comparison") {
    stop("from is only for stat = 'comparison'.", call. = FALSE)
  }
  if (!inherits(x, "model_sequence")) {
    if (stat == "comparison") {
      stop("Supply a model_sequence() for comparisons.", call. = FALSE)
    }
    if (is.na(model_kind(x))) {
      stop("Supply one fitted model or a model_sequence().", call. = FALSE)
    }
    x <- list(models = model_info(x, 1L, "Model 1", NA_character_))
  }
  id <- resolve_model(x, model, env)
  if (stat == "comparison") {
    cmp <- stored_comparison(x, id, from, env)
    return(if (formatted) format_change(cmp) else cmp$statistic)
  }
  if (stat == "groups") {
    require_model_field(x$models, "groups")
    counts <- x$models$groups[[id]]
    if (!length(counts)) {
      stop("No fitted grouping factors for this model.", call. = FALSE)
    }
    if (is.null(group) && length(counts) == 1L) {
      group <- names(counts)[1]
    }
    if (!is_string(group) || !group %in% names(counts)) {
      stop(
        "Specify group by its original name: ",
        paste(names(counts), collapse = ", "),
        call. = FALSE
      )
    }
    value <- counts[[group]]
  } else {
    field <- stat_fields[[stat]]
    require_model_field(x$models, field)
    value <- x$models[[field]][id]
  }
  if (is.na(value)) {
    stop(stat, " unavailable for ", x$models$label[id], ".", call. = FALSE)
  }
  if (formatted) format_model_stat(value, stat) else value
}
