test_that("subclasses use the most specific supported fit and mlm is refused", {
  fit <- glm(am ~ wt, mtcars, family = binomial())
  class(fit) <- c("annotated_fit", class(fit))
  seq <- model_sequence(fit, ci_method = "wald")
  expect_identical(seq$models$kind, "glm")
  expect_identical(seq$models$effect, "OR")
  expect_equal(seq$terms$estimate, unname(coef(fit)))

  multivariate <- lm(cbind(mpg, disp) ~ wt, mtcars)
  expect_error(
    model_sequence(fit, Multiple = multivariate),
    "Not a supported fitted model: Multiple"
  )
  expect_error(
    model_value(multivariate, "nobs"),
    "Not a supported fitted model"
  )
  expect_error(model_sequence(Bad = 42), "Not a supported fitted model: Bad")
})

test_that("model summaries do not require coefficient extraction", {
  local_mocked_bindings(fit_terms = function(...) {
    stop("coefficient extraction called")
  })
  fit <- glm(cyl ~ wt, mtcars, family = quasipoisson())
  expect_equal(model_value(fit, "nobs"), nobs(fit))
  expect_equal(inline_model(fit, "nobs"), as.character(nobs(fit)))
  expect_error(model_sequence(fit), "coefficient extraction called")
})
