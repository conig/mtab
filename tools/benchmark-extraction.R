# Run against an installed mtab: Rscript tools/benchmark-extraction.R
# Optional argument: an RDS list of fitted models to benchmark with Wald CIs.
# To compare revisions, use the same R library/dependencies, inputs and script;
# vary only the installed mtab. No model fitting is included in the timings.
library(mtab)

benchmark <- function(fits, ci_method = NULL) {
  last <- length(fits)
  sequence <- function() model_sequence(fits, ci_method = ci_method)
  s <- sequence()
  term <- tail(s$terms$term[s$terms$model_id == last & s$terms$reported], 1L)
  cases <- list(
    sequence = sequence,
    table_from_fits = function() h_tab(fits, ci_method = ci_method),
    table_from_sequence = function() h_tab(s),
    inline_from_fit = function() {
      inline_term(fits[[last]], term, ci_method = ci_method)
    },
    inline_from_sequence = function() inline_term(s, term, model = last)
  )
  vapply(
    names(cases),
    function(name) {
      f <- cases[[name]]
      invisible(f()) # warm dispatch and lazy-loaded namespaces
      n <- if (name == "inline_from_sequence") 100L else 3L
      times <- replicate(
        7L,
        system.time(
          for (i in seq_len(n)) {
            f()
          }
        )[["elapsed"]]
      )
      round(1000 * median(times) / n, 2)
    },
    numeric(1)
  )
}

set.seed(4)
d <- data.frame(
  y = rnorm(1200),
  x = rnorm(1200),
  v = rnorm(1200),
  w = rnorm(1200)
)
fits <- lapply(list(y ~ 1, y ~ x, y ~ x + v, y ~ x + v + w), lm, data = d)
cat("Median milliseconds per call (7 warm batches)\n")
print(benchmark(fits))
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  print(benchmark(readRDS(args[[1]]), ci_method = "wald"))
}
