#' Report a coefficient inline or extract its unrounded value
#'
#' Use `inline_term()` for text such as an odds ratio and its confidence
#' interval. Use `term_value()` for arithmetic: its default is the
#' untransformed coefficient, not the ratio shown in the table.
#'
#' @param x One supported fitted model or a saved [model_sequence()].
#' @param term Exactly one original coefficient name, e.g. `"(Intercept)"` or
#'   `"wt:hp"`. Display labels and omitted table rows do not affect lookup.
#' @param model One-based model position, table label, or original fit symbol.
#'   Bare names first match saved keys without evaluating the object. If not a
#'   key, a variable containing a string or position can be used. Ambiguous
#'   names are errors; use a position instead. Optional for a single fit.
#' @param stat Numeric quantity to return: `"estimate"` (link scale),
#'   `"ratio"` (OR or IRR), `"std_error"`, `"conf_low"`, `"conf_high"`
#'   (link-scale limits), `"statistic"`, or `"p_value"`.
#' @inheritParams model_sequence
#' @details Confidence options are for direct fits only. When you supply a
#'   sequence, its original estimates and intervals are used even if the fit
#'   in your workspace has been replaced. Expression arguments such as
#'   `update(m0, . ~ . + hp)` have no source-name key.
#' @return `inline_term()` returns one character string containing the
#'   estimate and confidence interval on the default table scale (`b`, OR or
#'   IRR). `term_value()` returns one unrounded number on the scale selected
#'   by `stat`. Both signal an error if the requested value is unavailable.
#' @seealso [inline_change()] for an adjacent comparison; [model_value()] and
#'   [inline_model()] for a statistic from the whole model.
#' @examples
#' m0 <- lm(mpg ~ wt, mtcars)
#' m1 <- update(m0, . ~ . + hp)
#' s <- model_sequence(m0, Power = m1)
#' inline_term(m1, term = "wt")
#' inline_term(s, model = Power, term = "wt")
#' term_value(s, model = "m1", term = "hp")
#' odds <- glm(am ~ wt, mtcars, family = binomial())
#' term_value(odds, "wt", stat = "ratio", ci_method = "wald")
#' @export
inline_term <- function(
  x,
  term,
  model = NULL,
  ci_method = NULL,
  ci_level = 0.95
) {
  s <- inline_sequence(
    x,
    ci_method,
    ci_level,
    !missing(ci_method) || !missing(ci_level)
  )
  id <- resolve_model(s, substitute(model), parent.frame())
  r <- lookup_term(s, id, term)
  effect <- s$models$effect[id]
  values <- c(r$estimate, r$conf_low, r$conf_high)
  if (anyNA(values)) {
    stop("Estimate or interval unavailable for term: ", term, call. = FALSE)
  }
  values <- number(if (effect == "b") values else exp(values))
  sprintf(
    "%s = %s, %s%% CI [%s, %s]",
    effect,
    values[1],
    format(100 * r$ci_level),
    values[2],
    values[3]
  )
}

#' @rdname inline_term
#' @export
term_value <- function(
  x,
  term,
  model = NULL,
  stat = "estimate",
  ci_method = NULL,
  ci_level = 0.95
) {
  s <- inline_sequence(
    x,
    ci_method,
    ci_level,
    !missing(ci_method) || !missing(ci_level)
  )
  id <- resolve_model(s, substitute(model), parent.frame())
  r <- lookup_term(s, id, term)
  allowed <- c(
    "estimate",
    "ratio",
    "std_error",
    "conf_low",
    "conf_high",
    "statistic",
    "p_value"
  )
  if (!is_string(stat) || !stat %in% allowed) {
    stop(
      "stat must be one of: ",
      paste(allowed, collapse = ", "),
      call. = FALSE
    )
  }
  if (stat == "ratio") {
    if (!s$models$effect[id] %in% c("OR", "IRR")) {
      stop("No ratio for this model's effect scale.", call. = FALSE)
    }
    value <- exp(r$estimate)
  } else {
    value <- r[[stat]]
  }
  if (is.na(value)) {
    stop(stat, " unavailable for term: ", term, call. = FALSE)
  }
  unname(value)
}

#' Report the change from one model to the next
#'
#' Format the comparison already stored for two adjacent models. This does
#' not refit the models or test an arbitrary pair.
#'
#' @param x A [model_sequence()] created with comparisons enabled.
#' @param model The later fit in the pair. Select it by its table label,
#'   original fit symbol, or one-based position.
#' @param from Optional selector for the expected predecessor, using the same
#'   naming rules as `model`. A mismatch is an error, not a new comparison.
#' @return One character string in R Markdown math notation: the change in
#'   ordinary R-squared as a percentage, or a likelihood-ratio or F test with
#'   degrees of freedom and p-value. A missing or refused comparison raises
#'   an error; inspect `x$comparisons$reason` to see why a pair was refused.
#' @seealso [model_value()] with `stat = "comparison"` for the numeric statistic.
#' @examples
#' m0 <- lm(mpg ~ wt, mtcars)
#' m1 <- update(m0, . ~ . + hp)
#' s <- model_sequence(m0, Power = m1)
#' inline_change(s, model = Power, from = m0)
#' @export
inline_change <- function(x, model = NULL, from = NULL) {
  if (!inherits(x, "model_sequence")) {
    stop("Supply a model_sequence() for comparisons.")
  }
  id <- resolve_model(x, substitute(model), parent.frame())
  cmp <- stored_comparison(x, id, substitute(from), parent.frame())
  format_change(cmp)
}

stored_comparison <- function(x, id, from, env) {
  cmp <- x$comparisons[x$comparisons$to == id, , drop = FALSE]
  if (!nrow(cmp)) {
    stop("No stored comparison for ", x$models$label[id], ".", call. = FALSE)
  }
  if (!is.null(from) && resolve_model(x, from, env) != cmp$from) {
    stop(
      "Stored predecessor is ",
      x$models$label[cmp$from],
      ", not the requested model.",
      call. = FALSE
    )
  }
  if (!is.na(cmp$reason)) {
    stop("Not compared: ", cmp$reason, call. = FALSE)
  }
  if (is.na(cmp$statistic)) {
    stop("Comparison statistic unavailable.", call. = FALSE)
  }
  cmp
}

format_change <- function(cmp, legacy_stacked = FALSE) {
  if (cmp$method == "delta_r2") {
    return(sprintf("$\\Delta R^2$ = %s%%", number(100 * cmp$statistic)))
  }
  p <- format_p(cmp$p_value)
  # Keep the original stacked LRT spelling (including threshold p-values).
  threshold <- startsWith(p, "<") || startsWith(p, ">")
  op <- if (threshold && !(legacy_stacked && cmp$method == "LRT")) "" else "= "
  test <- if (cmp$method == "F") {
    sprintf("$F$(%s, %s)", cmp$df, cmp$df_residual)
  } else {
    sprintf("$\\chi^2$(%s)", cmp$df)
  }
  sprintf("%s = %s, $p$ %s%s", test, number(cmp$statistic), op, p)
}

inline_sequence <- function(x, ci_method, ci_level, has_options) {
  if (inherits(x, "model_sequence")) {
    if (has_options) {
      stop(
        "Set confidence options when creating model_sequence().",
        call. = FALSE
      )
    }
    return(x)
  }
  if (identical(class(x), "list")) {
    stop("Supply one fitted model or a model_sequence().", call. = FALSE)
  }
  model_sequence(x, ci_method = ci_method, ci_level = ci_level, compare = FALSE)
}

is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

resolve_model <- function(s, expr, env) {
  models <- s$models
  match_key <- function(key) {
    hits <- union(which(models$label == key), which(models$source_name == key))
    if (length(hits) > 1L) {
      stop(
        "Ambiguous model key '",
        key,
        "'; use a one-based position.",
        call. = FALSE
      )
    }
    hits
  }
  if (is.symbol(expr)) {
    key <- as.character(expr)
    hit <- match_key(key)
    if (length(hit)) {
      return(hit)
    }
    # Only evaluate a programmatic selector after ruling out a stored key.
    if (!exists(key, envir = env, inherits = TRUE)) {
      stop("Unknown model key: ", key, call. = FALSE)
    }
  }
  value <- eval(expr, env)
  if (is.null(value)) {
    if (nrow(models) == 1L) {
      return(1L)
    }
    stop("Specify model for a sequence with multiple fits.", call. = FALSE)
  }
  if (
    is.numeric(value) &&
      length(value) == 1L &&
      is.finite(value) &&
      value >= 1 &&
      value <= nrow(models) &&
      value == floor(value)
  ) {
    return(as.integer(value))
  }
  if (is_string(value)) {
    hit <- match_key(value)
    if (length(hit)) {
      return(hit)
    }
    stop("Unknown model key: ", value, call. = FALSE)
  }
  stop("Select a model by its saved name or one-based position.", call. = FALSE)
}

lookup_term <- function(s, id, term) {
  if (!is_string(term)) {
    stop("Supply one original coefficient name.", call. = FALSE)
  }
  r <- s$terms[s$terms$model_id == id & s$terms$term == term, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(
      "Expected one coefficient named '",
      term,
      "' in ",
      s$models$label[id],
      "; found ",
      nrow(r),
      ".",
      call. = FALSE
    )
  }
  r
}
