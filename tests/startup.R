# R CMD check runs this in its own process, before any model fixtures are
# fitted. Test dependency loading rather than a machine-specific time limit.
before <- loadedNamespaces()
library(mtab)
on_demand <- c(
  "data.table",
  "parameters",
  "performance",
  "lme4",
  "glmmTMB",
  "papaja"
)
eager <- intersect(setdiff(loadedNamespaces(), before), on_demand)
if (length(eager)) {
  stop("library(mtab) eagerly loaded: ", paste(eager, collapse = ", "))
}
