skip_if_not_installed("glmmTMB")
skip_if_not_installed("lme4")
skip_if_not_installed("MASS")
library(glmmTMB)

test_that("Poisson glmmTMB succeeds", {
  m1 <- glmmTMB(y ~ Ed + (1|So), data = MASS::UScrime, family = "poisson")
  m2 <- glmmTMB(y ~ Ed + I(M.F/1000) + (1|So), data = MASS::UScrime, family = "poisson")
  pair <- model_sequence(m1, m2)$comparisons
  expect_equal(pair$statistic, anova(m1, m2)$Chisq[2])
  expect_equal(pair$df, anova(m1, m2)[["Chi Df"]][2])
  testthat::expect_no_error(mtab::h_tab(m1, m2))
})

test_that("Logistic glmmTMB succeeds", {

  m1 <- glmmTMB(incidence > 0 ~ size + (1|herd), data = lme4::cbpp, family = "binomial")
  m2 <- glmmTMB(incidence > 0 ~ size + period + (1|herd), data = lme4::cbpp, family = "binomial")
  testthat::expect_no_error(mtab::h_tab(m1, m2))
})

test_that("nbinom1 glmmTMB succeeds",{
  m1 <- glmmTMB(y ~ Ed + (1|So), data = MASS::UScrime, family = nbinom1())
  m2 <- glmmTMB(y ~ Ed + I(M.F/1000) + (1|So), data = MASS::UScrime, family = nbinom1())
  testthat::expect_no_error(mtab::h_tab(m1, m2))
})

test_that("nbinom2 glmmTMB succeeds",{
  m1 <- glmmTMB(y ~ Ed + (1|So), data = MASS::UScrime, family = nbinom2())
  m2 <- glmmTMB(y ~ Ed + I(M.F/1000) + (1|So), data = MASS::UScrime, family = nbinom2())
  testthat::expect_no_error(mtab::h_tab(m1, m2))
})
