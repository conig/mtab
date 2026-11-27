# mtab 0.1.0

* Faster coefficient extraction for ordinary linear models, base GLMs with
  explicit Wald intervals, and standard glmmTMB fits with Wald intervals.
  Default GLM profile intervals and specialized methods are unchanged. For
  multiple tables or inline reports, reuse a single `model_sequence()`.

* Base R quasi-Poisson (log) and quasi-binomial (logit) fits now work in
  tables and inline. They report IRRs or ORs with dispersion-adjusted,
  t-based intervals. Nested comparisons report an F test with both degrees
  of freedom; AIC and BIC are unavailable for these fits.

* Wide tables distinguish factor comparisons with different reference levels,
  even when the underlying R coefficient names are identical. Recreate older
  saved sequences to capture the coding of non-treatment contrasts and
  factor interactions for alignment.

* Select and order model-level summaries with `h_tab(model_stats = ...)`,
  including per-fit observation and grouping-factor counts. Use `model_value()`
  for unrounded numbers and `inline_model()` for manuscript-ready values.

* `columns` selects and orders coefficient statistics in `tab()` and stacked
  `h_tab()`. Set `factor_rows = TRUE` to group factor main effects and show
  verified reference levels. Both options leave the default tables unchanged.

* `h_tab(layout = "wide")` puts one model in each column. Coefficients align
  by their original names, with estimate and CI together and model statistics
  below. The default remains `layout = "stacked"`.

* `inline_term()` and `term_value()` report a coefficient from a fit or saved
  sequence; `inline_change()` reports a verified adjacent-model comparison.
  Select fits by their original symbol, explicit table label, or position.

* `h_tab(labels = ..., omit = ...)` can relabel coefficients and hide adjustment
  terms in the displayed table. Model comparisons and APA indentation are
  retained even when a model has no visible coefficients.
* `tab()` and `h_tab()` still return formatted data tables. For calculations,
  `model_sequence()` returns numeric terms, model summaries and comparisons;
  pass that result to `h_tab()` to format it without refitting or re-extracting.
* The linear-model R2 and change columns now use **ordinary** R-squared.
  Earlier versions labeled adjusted R-squared as R2. Both measures are
  available by name in the numeric result.
* Unverified or unsupported adjacent-model comparisons show a reason instead
  of a test. In particular, fit mixed models with ML rather than REML for
  fixed-effect comparisons. Use `compare = FALSE` for display only.
* Single fits, named fits and lists are accepted by `h_tab()`. The
  `convergence_label` alias and the existing `conv_fail_label` both work.
* papaja is now optional for plain tables, as are the fitting engines for
  model types you do not use. Install papaja for `papaja::apa_table()`.
