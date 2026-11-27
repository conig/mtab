
<!-- README.md is generated from README.Rmd. Please edit that file -->

# mtab

Show what each model in a regression sequence adds. `tab()` formats a
single fit; `h_tab()` stacks model headings and coefficients. Comparable
nested models show a change in R², a likelihood-ratio test, or an F test
for quasi-Poisson and quasi-binomial GLMs.

``` r
# install.packages("remotes")
remotes::install_github("conig/mtab")
```

``` r
library(mtab)
weight <- lm(mpg ~ wt, mtcars)
power <- update(weight, . ~ . + hp)
s <- model_sequence(Weight = weight, `Add horsepower` = power)
knitr::kable(h_tab(s), escape = FALSE)
```

| Term | b \[95% CI\] | SE | t | p | R2 | $\triangle R^2$ |
|:---|:---|:---|:---|:---|:---|:---|
| Weight |  |  |  |  | 75.28% |  |
| (Intercept) | 37.29 \[33.45, 41.12\] | 1.88 | 19.86 | \< .001 |  |  |
| wt | -5.34 \[-6.49, -4.20\] | 0.56 | -9.56 | \< .001 |  |  |
| Add horsepower |  |  |  |  | 82.68% | 7.40% |
| (Intercept) | 37.23 \[33.96, 40.50\] | 1.60 | 23.28 | \< .001 |  |  |
| wt | -3.88 \[-5.17, -2.58\] | 0.63 | -6.13 | \< .001 |  |  |
| hp | -0.03 \[-0.05, -0.01\] | 0.01 | -3.52 | .001 |  |  |

Existing calls such as `h_tab(weight, power)` still return a display
table. Use `s$terms`, `s$models`, and `s$comparisons` for unrounded
results. With papaja installed, `papaja::apa_table(h_tab(s))` uses the
table’s indentation automatically.

### Which function do I need?

| Task | Use |
|:---|:---|
| Show coefficients for one fit | `tab(weight)` |
| Extract unrounded results once | `s <- model_sequence(Weight = weight, Power = power)` |
| Compare fits side by side | `h_tab(s, layout = "wide")` |
| Report a coefficient and its CI in text | `inline_term(s, "wt", model = power)` |
| Get the unrounded coefficient | `term_value(s, "wt", model = power)` |
| Report the change between adjacent fits | `inline_change(s, model = power, from = weight)` |
| Get a model statistic as a number | `model_value(power, "r2")` |
| Report that statistic in text | `inline_model(power, "r2")` |
| Send the finished table to papaja | `papaja::apa_table(h_tab(s))` (dispatches to `apa_table.h_tab()`) |

See [What did the next model add?](vignettes/model-sequences.Rmd) for a
worked Titanic example, including a comparison mtab declines to report.
