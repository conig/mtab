# The previous coefficient backend is the reference: compare unrounded
# results, including the statistic type, not just rounded table cells.
expect_parameter_parity <- function(m, method = NULL, level = .9) {
  args <- list(model = m, ci_method = method, ci = level, effects = "fixed")
  if (inherits(m, "glmmTMB")) {
    args$component <- "conditional"
  }
  ref <- as.data.frame(do.call(parameters::model_parameters, args))
  got <- model_sequence(m, ci_method = method, ci_level = level)$terms
  got <- got[got$reported, ]
  stat <- intersect(c("t", "z"), names(ref))
  expect_identical(got$term, ref$Parameter)
  expect_identical(got$statistic_type, rep(stat, nrow(ref)))
  fields <- c(
    estimate = "Coefficient",
    std_error = "SE",
    conf_low = "CI_low",
    conf_high = "CI_high",
    statistic = stat,
    p_value = "p"
  )
  for (k in names(fields)) {
    expect_equal(got[[k]], ref[[fields[[k]]]], tolerance = 1e-12)
  }
}

test_that("ordinary t and z Wald intervals preserve coefficient inference", {
  m <- lm(mpg ~ wt * factor(cyl), mtcars, weights = 1 + hp)
  expect_parameter_parity(m)
  expect_parameter_parity(m, "wald", level = .99)
  expect_parameter_parity(glm(am ~ wt, binomial(), mtcars), "wald")
  expect_parameter_parity(glm(cyl ~ wt, poisson(), mtcars), "wald")
  expect_parameter_parity(glm(mpg ~ wt, gaussian(), mtcars), "wald")
})

test_that("defaults, special names and specialized CI methods are preserved", {
  m <- glm(am ~ wt, binomial(), mtcars)
  expect_parameter_parity(m) # default GLM profiles are not Wald intervals
  expect_parameter_parity(m, "profile")
  d <- mtcars
  d[["weight in tons"]] <- d$wt
  expect_parameter_parity(lm(mpg ~ `weight in tons`, d))
})

test_that("mixed-model Wald extraction reports only conditional coefficients", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    glmmTMB::Salamanders,
    ziformula = ~mined,
    family = glmmTMB::nbinom2
  )
  expect_parameter_parity(m)
  expect_parameter_parity(m, "wald", level = .99)
})
