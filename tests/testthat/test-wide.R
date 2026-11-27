test_that("wide aligns raw keys in first appearance order, not printed labels", {
  a <- lm(mpg ~ wt + am, mtcars)
  b <- update(a, . ~ am + hp + wt)
  s <- model_sequence(Weight = a, Power = b, ci_level = .90)
  original <- serialize(s, NULL)
  w <- h_tab(s, layout = "wide", omit = "am", labels = c(hp = "Size", wt = "Size"))
  stacked <- h_tab(s)
  expect_identical(names(w), c("Term", "Weight", "Power"))
  expect_identical(w$Term, c("(Intercept), b [90% CI]", rep("Size, b [90% CI]", 2),
                             "N", "R\u00b2", "\u0394R\u00b2"))
  expect_identical(w$Weight[1:2], stacked[[2]][stacked$Term %in% c("(Intercept)", "wt")][1:2])
  expect_identical(w$Weight[3], "\u2014")
  one <- tab(b, ci_level = .90)
  expect_identical(w$Power[1:3], one[[2]][match(c("(Intercept)", "wt", "hp"), one$Term)])
  expect_identical(w$Power[4:6], c("32", sprintf("%.2f%%", 100 * summary(b)$r.squared),
                                   sprintf("%.2f%%", 100 * diff(s$models$r_squared))))
  expect_identical(serialize(s, NULL), original)
  expect_equal(h_tab(list(Weight = a, Power = b), layout = "wide", ci_level = .90),
               h_tab(s, layout = "wide"))
})

test_that("unestimable, missing CI and absent are distinct", {
  d <- transform(mtcars, copy = wt)
  a <- lm(mpg ~ wt, d)
  b <- update(a, . ~ . + copy)
  s <- suppressMessages(model_sequence(a, b))
  s$terms$conf_low[s$terms$model_id == 2 & s$terms$term == "wt"] <- NA_real_
  w <- h_tab(s, layout = "wide")
  row <- startsWith(w$Term, "copy,")
  expect_identical(w[[2]][row], "\u2014")
  expect_identical(w[[3]][row], "Unavailable")
  expect_match(w[[3]][startsWith(w$Term, "wt,")], "CI unavailable")
  expect_false("copy" %in% h_tab(s)$Term)
  expect_match(tail(w[[3]], 1), "Not compared:")
})

test_that("wide uses one effect scale, preserves LRTs and handles hidden blocks", {
  a <- glm(am ~ wt, mtcars, family = binomial())
  b <- update(a, . ~ . + hp)
  s <- model_sequence(a, b, ci_method = "wald")
  w <- h_tab(s, layout = "wide", omit = unique(s$terms$term))
  expect_identical(w$Term, c("N", "Likelihood ratio test"))
  expect_identical(w[[3]][2], inline_change(s, b, from = a))
  s$models$converged[2] <- FALSE
  w <- h_tab(s, layout = "wide", conv_fail_label = "*")
  expect_identical(names(w)[3], "Model 2*")
  expect_true(any(startsWith(w$Term, "hp, OR [95% CI]")))
  expect_error(h_tab(a, lm(mpg ~ wt, mtcars), layout = "wide"), "effect scale")
  expect_error(h_tab(A = a, A = b, layout = "wide"), "unique")
  expect_identical(h_tab(a, layout = "wide", omit = names(coef(a)))$Term, "N")
  nc <- h_tab(a, b, layout = "wide", compare = FALSE, omit = names(coef(b)))
  expect_identical(nc$Term, "N")
})
