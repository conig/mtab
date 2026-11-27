test_that("releveling a factor splits a shared coefficient name by comparison", {
  d <- transform(mtcars, cyl = factor(cyl))
  a <- lm(mpg ~ cyl, d)
  d$cyl <- relevel(d$cyl, "6")
  b <- lm(mpg ~ cyl, d)
  s <- model_sequence(Four = a, Six = b, compare = FALSE)
  w <- h_tab(
    s,
    layout = "wide",
    omit = "(Intercept)",
    model_stats = character()
  )
  # Both fits call the coefficient cyl8, but it estimates two different differences.
  a8 <- tab(a)[[2]][tab(a)$Term == "cyl8"]
  b8 <- tab(b)[[2]][tab(b)$Term == "cyl8"]
  expect_identical(w$Six[w$Four == a8], "\u2014")
  expect_identical(w$Four[w$Six == b8], "\u2014")
  expect_match(w$Term[w$Four == a8], "8 vs 4")
  expect_match(w$Term[w$Six == b8], "8 vs 6")
})

test_that("matching treatment comparisons align across different raw coefficient names", {
  d <- transform(mtcars, cyl = factor(cyl))
  a <- lm(mpg ~ cyl, d)
  code <- contr.treatment(levels(d$cyl))[, 2:1]
  colnames(code) <- c("eight", "six")
  b <- lm(mpg ~ cyl + wt, d, contrasts = list(cyl = code))
  s <- model_sequence(a, b, compare = FALSE)
  before <- serialize(s, NULL)
  w <- h_tab(s, layout = "wide", labels = c(cyleight = "Eight cylinders"))
  row <- startsWith(w$Term, "Eight cylinders,")
  expect_identical(w[[2]][row], tab(a)[[2]][tab(a)$Term == "cyl8"])
  expect_identical(w[[3]][row], tab(b)[[2]][tab(b)$Term == "cyleight"])
  expect_identical(sum(startsWith(w$Term, "cyl6,")), 1L)
  expect_identical(serialize(s, NULL), before)
  filtered <- h_tab(s, layout = "wide", omit = "cyl8")
  expect_identical(
    filtered[[2]][startsWith(filtered$Term, "cyleight,")],
    "\u2014"
  )
})

test_that("sum and Helmert contrasts with the same names do not share rows", {
  d <- transform(mtcars, cyl = factor(cyl))
  a <- lm(mpg ~ cyl * wt, d, contrasts = list(cyl = contr.sum(3)))
  b <- lm(mpg ~ cyl * wt, d, contrasts = list(cyl = contr.helmert(3)))
  c <- update(a, . ~ . + hp)
  w <- h_tab(A = a, B = b, C = c, compare = FALSE, layout = "wide")
  for (k in c("cyl1", "cyl2:wt")) {
    row <- w$A == tab(a)[[2]][tab(a)$Term == k]
    expect_identical(w$B[row], "\u2014")
    expect_identical(w$C[row], tab(c)[[2]][tab(c)$Term == k])
  }
})

test_that("unknown coding and cell means are not treated as verified contrasts", {
  d <- transform(mtcars, cyl = factor(cyl))
  a <- lm(mpg ~ cyl, d)
  b <- lm(mpg ~ cyl - 1, d)
  unknown <- lm(mpg ~ cyl, d, model = FALSE)
  w <- h_tab(
    A = a,
    B = b,
    C = unknown,
    compare = FALSE,
    layout = "wide",
    labels = c(cyl8 = "Eight")
  )
  row <- w$A == tab(a)[[2]][tab(a)$Term == "cyl8"]
  expect_identical(w$B[row], "\u2014")
  expect_identical(w$C[row], "\u2014")
  expect_match(w$Term[row], "Eight.*8 vs 4")
  expect_true(any(grepl("8 (no reference)", w$Term, fixed = TRUE)))
})
