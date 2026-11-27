test_that("quasi GLMs use native coefficient inference and the usual ratio scales", {
  d <- as.data.frame(Titanic)
  fits <- list(
    IRR = glm(Freq ~ Sex + Class, quasipoisson(), d),
    OR = glm(cbind(ncases, ncontrols) ~ agegp + alcgp, quasibinomial(), esoph)
  )
  for (effect in names(fits)) {
    m <- fits[[effect]]
    s <- model_sequence(m, ci_level = .90)
    t <- s$terms
    ref <- unname(coef(summary(m)))
    margin <- qt(.95, df.residual(m)) * ref[, 2]
    expect_identical(s$models$effect, effect)
    expect_equal(t$estimate, ref[, 1])
    expect_equal(t$std_error, ref[, 2])
    expect_true(all(t$statistic_type == "t"))
    expect_equal(t$statistic, ref[, 3])
    expect_equal(t$p_value, ref[, 4])
    expect_equal(t$conf_low, ref[, 1] - margin)
    expect_equal(t$conf_high, ref[, 1] + margin)
    expect_equal(term_value(m, t$term[2], stat = "ratio"), exp(ref[2, 1]))
    ci <- sprintf(
      "%.2f [%.2f, %.2f]",
      exp(ref[2, 1]),
      exp(t$conf_low[2]),
      exp(t$conf_high[2])
    )
    expect_equal(tab(m, ci_level = .90)[[2]][2], ci)
    expect_equal(
      inline_term(s, t$term[2]),
      paste(effect, "=", sub(" [", ", 90% CI [", ci, fixed = TRUE))
    )
    expect_true(all(is.na(s$models[c("aic", "bic")])))
    expect_error(model_value(s, "aic"), "unavailable")
    expect_error(inline_model(m, "bic"), "unavailable")
  }
})

test_that("both layouts and inline changes share the verified nested F test", {
  for (full in list(
    glm(Freq ~ Sex + Class, quasipoisson(), as.data.frame(Titanic)),
    glm(cbind(ncases, ncontrols) ~ agegp + alcgp, quasibinomial(), esoph)
  )) {
    small <- update(full, . ~ 1)
    ref <- anova(small, full, test = "F")[2, ]
    s <- model_sequence(small, full)
    cmp <- s$comparisons
    expect_identical(cmp$method, "F")
    expect_equal(cmp$df, ref$Df)
    expect_equal(cmp$df_residual, df.residual(full))
    expect_equal(cmp$statistic, ref$F)
    expect_equal(cmp$p_value, ref[["Pr(>F)"]])
    expect_equal(model_value(s, "comparison", model = full), ref$F)
    inline <- inline_change(s, model = full, from = small)
    expect_match(
      inline,
      sprintf("$F$(%d, %d)", ref$Df, df.residual(full)),
      fixed = TRUE
    )
    expect_equal(inline_model(s, "comparison", model = full), inline)
    stacked <- h_tab(s)
    expect_equal(stacked[["F test"]][stacked$Term == "Model 2"], inline)
    wide <- h_tab(
      s,
      layout = "wide",
      model_stats = c("comparison", "aic", "bic")
    )
    expect_equal(wide[["Model 2"]][wide$Term == "F test"], inline)
    expect_true(all(
      wide[["Model 2"]][wide$Term %in% c("AIC", "BIC")] == "Unavailable"
    ))
  }
})

test_that("quasi GLM support does not loosen comparison or link checks", {
  d <- as.data.frame(Titanic)
  a <- glm(Freq ~ Sex, quasipoisson(), d)
  b <- update(a, . ~ . + Class)
  for (other in list(
    update(b, subset = -1),
    update(b, weights = 1 + Freq),
    update(b, family = poisson()),
    update(a, . ~ Class)
  )) {
    s <- model_sequence(a, other)
    expect_false(is.na(s$comparisons$reason))
    expect_true(is.na(s$comparisons$statistic))
    expect_error(inline_change(s, model = 2), "Not compared")
  }
  expect_error(
    model_sequence(update(a, family = quasipoisson("sqrt"))),
    "Unsupported family/link"
  )
})

test_that("quasi fits without residual df retain estimates but not inference", {
  d <- data.frame(y = c(2, 4, 8), g = factor(1:3))
  small <- glm(y ~ 1, quasipoisson(), d)
  full <- update(small, . ~ g)
  s <- model_sequence(small, full, ci_method = "wald")
  expect_equal(term_value(s, "g2", model = full), unname(coef(full)["g2"]))
  expect_error(inline_term(s, "g2", model = full), "interval unavailable")
  expect_error(inline_change(s, model = full), "residual degrees of freedom")
  expect_error(model_sequence(small, ci_method = "profile"), "wald")
})
