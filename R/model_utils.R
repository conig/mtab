normalize_models <- function(models) {
  if (!length(models)) {
    stop("Supply at least one fitted model.", call. = FALSE)
  }
  labels <- names(models)
  if (is.null(labels)) {
    labels <- rep("", length(models))
  }
  labels[labels == ""] <- paste("Model", which(labels == ""))
  stats::setNames(models, labels)
}

mixed_convergence <- function(model) {
  value <- tryCatch(
    suppressMessages(suppressWarnings(
      performance::check_convergence(model)
    )),
    error = function(e) NA
  )
  if (is.logical(value) && length(value) == 1L) as.logical(value) else NA
}

is_quasi_glm <- function(kind, family) {
  kind == "glm" & family %in% c("quasibinomial", "quasipoisson")
}

effect_label <- function(family, link, kind) {
  if (is_quasi_glm(kind, family)) {
    if (family == "quasibinomial" && link == "logit") {
      return("OR")
    }
    if (family == "quasipoisson" && link == "log") return("IRR")
  }
  if (family == "binomial" && link == "logit") {
    return("OR")
  }
  if (family %in% c("poisson", "nbinom1", "nbinom2") && link == "log") {
    return("IRR")
  }
  if (family == "gaussian" && link == "identity") {
    return("b")
  }
  stop("Unsupported family/link: ", family, "/", link, call. = FALSE)
}
