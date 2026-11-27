empty_comparisons <- function() {
  data.frame(
    from = integer(),
    to = integer(),
    method = character(),
    statistic = numeric(),
    df = numeric(),
    df_residual = numeric(),
    p_value = numeric(),
    reason = character()
  )
}

# Restrict comparisons to changes in conditional fixed effects. Refuse to
# infer nesting from formula labels, the number of coefficients, or nobs alone.
comparison_issue <- function(a, b, info) {
  if (
    length(unique(info$kind)) != 1L ||
      length(unique(info$family)) != 1L ||
      length(unique(info$link)) != 1L
  ) {
    return("different model types or families/links")
  }
  if (any(info$converged %in% FALSE)) {
    return("fit did not converge")
  }
  kind <- info$kind[1]
  if (kind != "lm" && anyNA(info$converged)) {
    return("convergence could not be verified")
  }
  # Without the saved frame, model.frame() may re-evaluate the original call
  # against data that changed after fitting.
  if (kind %in% c("lm", "glm") && (is.null(a$model) || is.null(b$model))) {
    return("original model frame unavailable")
  }
  fa <- stats::model.frame(a)
  fb <- stats::model.frame(b)
  if (
    !identical(row.names(fa), row.names(fb)) ||
      !identical(stats::model.response(fa), stats::model.response(fb))
  ) {
    return("different observations or responses")
  }
  if (
    !identical(stats::model.weights(fa), stats::model.weights(fb)) ||
      !identical(stats::model.offset(fa), stats::model.offset(fb))
  ) {
    return("different weights or offsets")
  }

  issue <- engine_comparison_issue(a, b)
  if (!is.null(issue)) {
    return(issue)
  }

  x <- stats::model.matrix(a)
  y <- stats::model.matrix(b)
  ry <- qr(y)$rank
  if (qr(x)$rank >= ry || qr(cbind(y, x))$rank != ry) {
    return("not nested in increasing order")
  }
  NULL
}

# Decide eligibility separately from the choice of statistic. An engine can
# support extraction without implicitly authorizing likelihood comparisons.
engine_comparison_issue <- function(a, b) UseMethod("engine_comparison_issue")

#' @export
engine_comparison_issue.default <- function(a, b) {
  "unsupported comparison for this model type"
}

#' @export
engine_comparison_issue.lm <- function(a, b) {
  if (
    !identical(
      attr(stats::terms(a), "intercept"),
      attr(stats::terms(b), "intercept")
    )
  ) {
    return("different R-squared baselines")
  }

  NULL
}

#' @export
engine_comparison_issue.glm <- function(a, b) NULL

#' @export
engine_comparison_issue.merMod <- function(a, b) {
  if (lme4::isREML(a) || lme4::isREML(b)) {
    return("refit both models with ML")
  }
  if (
    !identical(
      lme4::getME(a, "devcomp")$dims["nAGQ"],
      lme4::getME(b, "devcomp")$dims["nAGQ"]
    )
  ) {
    return("different likelihood approximations")
  }
  if (
    !identical(
      lme4::getME(a, c("Zt", "Lind", "cnms")),
      lme4::getME(b, c("Zt", "Lind", "cnms"))
    )
  ) {
    return("different random effects")
  }
  NULL
}

#' @export
engine_comparison_issue.glmmTMB <- function(a, b) {
  standard <- function(m) {
    !isTRUE(m$modelInfo$REML) &&
      is.null(m$modelInfo$map) &&
      is.null(m$modelInfo$priors) &&
      identical(stats::formula(m, component = "zi")[[2]], 0) &&
      identical(stats::formula(m, component = "disp")[[2]], 1)
  }
  if (!standard(a) || !standard(b)) {
    return("requires standard conditional ML fits")
  }
  if (
    !identical(a$modelInfo$reStruc, b$modelInfo$reStruc) ||
      !identical(glmmTMB::getME(a, "Z"), glmmTMB::getME(b, "Z"))
  ) {
    return("different random effects")
  }
  NULL
}

# Also supplies the default stacked column for a fit without a predecessor.
comparison_method <- function(info) {
  if (all(info$kind == "lm")) {
    return("delta_r2")
  }
  last <- nrow(info)
  if (is_quasi_glm(info$kind[last], info$family[last])) "F" else "LRT"
}

compare_pair <- function(a, b, info) {
  method <- comparison_method(info)
  row <- data.frame(
    from = info$model_id[1],
    to = info$model_id[2],
    method = method,
    statistic = NA_real_,
    df = NA_real_,
    df_residual = NA_real_,
    p_value = NA_real_,
    reason = NA_character_
  )
  tryCatch(
    {
      issue <- comparison_issue(a, b, info)
      if (!is.null(issue)) {
        row$reason <- issue
      } else if (method == "delta_r2") {
        row$statistic <- diff(info$r_squared)
      } else if (method == "F") {
        # Analysis of deviance with dispersion estimated from the larger fit.
        df2 <- stats::df.residual(b)
        df1 <- stats::df.residual(a) - df2
        dispersion <- summary(b)$dispersion
        if (df1 <= 0 || df2 <= 0 || !is.finite(dispersion) || dispersion <= 0) {
          stop(
            "F test needs residual degrees of freedom and positive estimated dispersion"
          )
        }
        f <- (stats::deviance(a) - stats::deviance(b)) / (df1 * dispersion)
        if (!is.finite(f) || f < 0) {
          stop("invalid deviance difference")
        }
        row$statistic <- f
        row$df <- df1
        row$df_residual <- df2
        row$p_value <- stats::pf(f, df1, df2, lower.tail = FALSE)
      } else {
        # Difference in maximised log likelihoods, not a row-number lookup in
        # a model-class-specific ANOVA print table.
        la <- stats::logLik(a)
        lb <- stats::logLik(b)
        df <- attr(lb, "df") - attr(la, "df")
        lr <- 2 * as.numeric(lb - la)
        if (!is.finite(lr) || lr < 0 || !is.finite(df) || df <= 0) {
          stop("invalid likelihood difference")
        }
        row$statistic <- lr
        row$df <- df
        row$p_value <- stats::pchisq(lr, df, lower.tail = FALSE)
      }
      row
    },
    error = function(e) {
      row$reason <- paste("cannot verify comparison:", conditionMessage(e))
      row
    }
  )
}
