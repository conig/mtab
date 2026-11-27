test_that("one fitted model is not mistaken for a list of fits", {
  m <- lm(mpg ~ wt, mtcars)
  expect_equal(h_tab(m)$Term, c("Model 1", names(coef(m))))
})

test_that("R2 reports ordinary R-squared and its change", {
  a <- lm(mpg ~ wt, mtcars)
  b <- update(a, . ~ . + hp)
  x <- h_tab(a, b)
  expect_equal(x$R2[1], sprintf("%.2f%%", 100 * summary(a)$r.squared))
  expect_equal(x[[ncol(x)]][4], sprintf("%.2f%%", 100 * (summary(b)$r.squared - summary(a)$r.squared)))
})

test_that("non-nested binomial fits are displayed but not tested", {
  a <- glm(am ~ wt, mtcars, family = binomial())
  b <- update(a, . ~ hp)
  expect_match(h_tab(a, b)[["Likelihood Ratio Test"]][4], "not nested")
})

test_that("the numeric result agrees with native summaries before formatting", {
  a <- glm(am ~ wt, mtcars, family = binomial())
  b <- update(a, . ~ . + hp)
  s <- model_sequence(list(Weight = a, Power = b), ci_method = "wald", ci_level = .9)
  expected <- anova(a, b, test = "LRT")[2, ]
  expect_equal(s$comparisons$statistic, expected$Deviance)
  expect_equal(s$comparisons$p_value, expected[["Pr(>Chi)"]])
  expect_equal(s$comparisons$df, expected$Df)
  expect_equal(s$terms$estimate[s$terms$model_id == 1], unname(coef(a)))
  expect_equal(s$terms$std_error[s$terms$model_id == 1], unname(coef(summary(a))[, 2]))
  expect_true(all(s$terms$ci_level == .9))
  tab <- h_tab(s)
  expect_equal(tab$Term[!attr(tab, "indent")[[1]]], c("Weight", "Power"))
  expect_equal(names(tab), c("Term", "OR [90\\% CI]", "lnOR", "SE", "z", "p",
                             "Likelihood Ratio Test"))
  expect_error(h_tab(a, typo = "*"), "typo")
  expect_equal(nrow(model_sequence(a, b, compare = FALSE)$comparisons), 0L)
})

test_that("equal sample sizes alone are not a comparable fitting basis", {
  a <- lm(mpg ~ wt, mtcars[-1, ])
  b <- lm(mpg ~ wt + hp, mtcars[-2, ])
  r <- model_sequence(a, b)$comparisons
  expect_match(r$reason, "observations")
  expect_true(is.na(r$statistic))
  a <- lm(mpg ~ wt, mtcars)
  b <- lm(mpg ~ wt + hp, mtcars, weights = cyl)
  expect_match(model_sequence(a, b)$comparisons$reason, "weights")
  b <- lm(mpg ~ wt + hp + offset(cyl), mtcars)
  expect_match(model_sequence(a, b)$comparisons$reason, "offset")
})

test_that("mixed-model tests require a common ML basis", {
  skip_if_not_installed("lme4")
  a <- lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy)
  b <- update(a, . ~ . + Days)
  expect_match(model_sequence(a, b)$comparisons$reason, "ML")
  a <- update(a, REML = FALSE)
  b <- update(b, REML = FALSE)
  expect_equal(model_sequence(a, b)$comparisons$statistic, anova(a, b)$Chisq[2])
})

test_that("refusals retain both tables for display", {
  a <- lm(mpg ~ wt, mtcars, model = FALSE)
  b <- lm(mpg ~ wt + hp, mtcars)
  x <- model_sequence(a, b)
  expect_match(x$comparisons$reason, "model frame")
  expect_equal(sum(!attr(h_tab(x), "indent")[[1]]), 2L)
})

test_that("zero-inflated models only expose conditional coefficients", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(count ~ mined + (1 | site), glmmTMB::Salamanders,
                         family = glmmTMB::nbinom2, ziformula = ~mined)
  x <- model_sequence(m)
  expect_equal(x$terms$estimate, unname(glmmTMB::fixef(m)$cond))
  expect_equal(x$terms$term, names(glmmTMB::fixef(m)$cond))
})
