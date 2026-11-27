test_that("column keys select and order the same statistics across fits", {
  for (m in list(lm(mpg ~ wt, mtcars), glm(am ~ wt, mtcars, family = binomial()),
                 glm(cyl ~ wt, mtcars, family = poisson()))) {
    full <- tab(m)
    wanted <- c("p", "effect_ci", "se", "statistic")
    small <- tab(m, columns = wanted)
    stat <- if (inherits(m, "glm")) "z" else "t"
    expect_identical(names(small), c("Term", "p", names(full)[2], "SE", stat))
    for (col in names(small)) expect_identical(small[[col]], full[[col]])
    raw <- tab(m, columns = "estimate")
    expect_equal(raw[[2]], number(unname(coef(m))))
    expect_false(identical(names(raw)[2], names(full)[2]))
  }
  s <- model_sequence(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars))
  small <- h_tab(s, columns = "p")
  full <- h_tab(s)
  for (col in names(small)) expect_identical(small[[col]], full[[col]])
  for (bad in list(c("se","se"), "typo", NA_character_, character()))
    expect_error(h_tab(s, columns = bad), "columns")
  expect_error(h_tab(s, layout = "wide", columns = "se"), "stacked")
  expect_error(h_tab(s, layout = "wide", factor_rows = TRUE), "stacked")
  mix <- h_tab(lm(mpg ~ wt, mtcars), glm(am ~ wt, mtcars, family = binomial()),
               columns = c("statistic", "p"), compare = FALSE)
  expect_identical(names(mix)[1:4], c("Term", "t", "z", "p"))
})

test_that("factor rows follow fitted coding, not coefficient-name suffixes", {
  d <- transform(mtcars, cyl = factor(cyl))
  coding <- contr.treatment(levels(d$cyl), base = 2)[, 2:1]
  colnames(coding) <- c("foo", "bar")
  m <- lm(mpg ~ cyl * wt, d, contrasts = list(cyl = coding))
  s <- model_sequence(m)
  before <- serialize(s, NULL)
  x <- h_tab(s, labels = c(cyl = "Cylinders", cylfoo = "Eight"),
             columns = c("estimate", "p"), factor_rows = TRUE)
  expect_identical(x$Term, c("Model 1", "(Intercept)", "Cylinders", "6 (reference)",
                             "Eight", "4", "wt", "cylfoo:wt", "cylbar:wt"))
  expect_equal(x$b[5:6], number(unname(coef(m)[c("cylfoo","cylbar")])))
  expect_identical(x$b[3:4], c("", ""))
  expect_identical(x$p[3:4], c("", ""))
  expect_identical(which(attr(x,"indent")[[2]]), 4:6)
  expect_identical(serialize(s, NULL), before)
  expect_identical(term_value(s, term = "cylfoo"), unname(coef(m)["cylfoo"]))
  single <- tab(m, factor_rows = TRUE, columns = "se", omit = "cylbar")
  expect_identical(single$Term, c("(Intercept)", "cyl", "6 (reference)", "8",
                                  "wt", "cylfoo:wt", "cylbar:wt"))
  expect_identical(which(attr(single, "indent")[[1]]), 3:4)
  x <- h_tab(s, omit = "cyl", factor_rows = TRUE)
  expect_identical(x$Term, c("Model 1", "(Intercept)", "wt","cylfoo:wt","cylbar:wt"))
})

test_that("contrast and cell-means parameterizations do not invent a baseline", {
  d <- transform(mtcars, cyl = factor(cyl))
  for (code in list(contr.sum(3), contr.helmert(3), contr.poly(3))) {
    m <- lm(mpg ~ cyl, d, contrasts = list(cyl = code))
    x <- tab(m, factor_rows = TRUE)
    expect_identical(x$Term, c("(Intercept)", "cyl", names(coef(m))[-1]))
  }
  m <- lm(mpg ~ 0 + cyl, d)
  expect_identical(tab(m, factor_rows = TRUE)$Term, c("cyl","4","6","8"))
  m <- lm(mpg ~ wt + cyl, d, model = FALSE)
  expect_identical(tab(m, factor_rows = TRUE)$Term, names(coef(m)))
})

test_that("grouped mixed models use only conditional fixed effects", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(count ~ mined + (1|site), glmmTMB::Salamanders,
                        family = poisson())
  x <- h_tab(m, factor_rows = TRUE, columns = c("effect_ci", "p"))
  expect_identical(x$Term, c("Model 1","(Intercept)","mined","yes (reference)","no"))
  expect_identical(names(x), c("Term","IRR [95\\% CI]","p","Likelihood Ratio Test"))
})
