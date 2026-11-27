test_that("labeling and hiding terms changes only visible coefficient rows", {
  a <- lm(mpg ~ wt + am, mtcars)
  b <- update(a, . ~ . + hp + wt:hp)
  s <- model_sequence(wt = a, Interaction = b)
  before <- serialize(s, NULL)
  full <- h_tab(s)
  labels <- c(wt = "Weight", "wt:hp" = "Weight by horsepower")
  x <- h_tab(s, labels = labels, omit = c("am", "hp"))

  # Omission uses raw, whole coefficient names: hp is hidden but wt:hp remains.
  keep <- full$Term != "am" & full$Term != "hp"
  expect_identical(x$Term, c("wt", "(Intercept)", "Weight", "Interaction",
                             "(Intercept)", "Weight", "Weight by horsepower"))
  for (col in setdiff(names(full), "Term")) expect_identical(x[[col]], full[[col]][keep])
  expect_identical(attr(x, "indent")[[1]], attr(full, "indent")[[1]][keep])
  expect_identical(attr(x, "convergence"), attr(full, "convergence"))
  expect_identical(serialize(s, NULL), before)
})

test_that("all coefficients can be hidden without losing model headings", {
  a <- lm(mpg ~ 1, mtcars)
  b <- update(a, . ~ . + wt)
  x <- h_tab(a, b, omit = c("(Intercept)", "wt"))
  y <- h_tab(a, b)
  hdr <- !attr(y, "indent")[[1]]
  for (col in names(y)) expect_identical(x[[col]], y[[col]][hdr])
  expect_identical(attr(x, "indent"), list(c(FALSE, FALSE)))
})

test_that("labels are literal and never trigger another rename or omission", {
  m <- lm(mpg ~ wt + I(wt^2), mtcars)
  labels <- c(wt = "I(wt^2)", "I(wt^2)" = "Squared weight")
  x <- h_tab(m, labels = labels, omit = "I(wt^2)")
  expect_identical(x$Term, c("Model 1", "(Intercept)", "I(wt^2)"))
  expect_error(h_tab(m, labels = "Weight"), "labels")
  expect_error(h_tab(m, labels = c(wt = "Weight", wt = "Mass")), "labels")
  expect_error(h_tab(m, omit = TRUE), "omit")
})
