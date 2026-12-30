# multpois 0.4.0

* **Breaking change.** Refit saved models. Both fitting functions now return
  an `mp` object. Code that accessed Poisson coefficients, model slots,
  expanded rows or methods specific to `glm` or `glmerMod` needs updating.
* `glm.mp()` preserves each choice total for additive models, numeric
  predictors and reduced models as well as full factorial designs.
* `glmer.mp()` uses binomial `lme4::glmer()` for two categories and fits
  normalized multinomial probabilities with Gaussian random effects via
  RTMB for three or more. Inspect diagnostics before interpreting results.
  Estimates and tests can differ from 0.3.3.
* `summary.mp()` and `summary()` report category-specific coefficients and
  standard errors relative to the first level of the response factor.
  `fitted()` returns probabilities at zero random effects.
* `Anova.mp()` and `car::Anova()` now accept `test.statistic = "LR"` or
  `"Wald"` for Types II and III. The defaults remain likelihood-ratio
  tests for independent observations and joint Wald tests for mixed
  models. Type I uses sequential likelihood-ratio tests only.
* The pairwise functions compare distributions using the full fit.
  They accept both `X1 * X2` and `pairwise ~ X1 * X2`, support grouping
  with `by` or `pairwise ~ X1 | X2`, and use `at` to set predictor values.
  Adjustment covers all returned comparisons together. `N` counts the
  original analysis rows.
* Missing values in frequency weights follow the same `na.action` policy
  as missing responses and predictors.
* Pairwise comparisons require the exported `emmeans::linfct()` function.
  This release requires `emmeans` 1.11.0 or later and R 4.1.0 or later.
* Optional fitting arguments are now explicit. See `?glmer.mp` for optimizer
  settings. Pass these at fitting time. Pairwise functions forward additional
  options to `emmeans()`. Unsupported fitting arguments raise an error.

# multpois 0.3.3

Patch:

* Updated documentation only:
    o More detail on optimizer options for glmer.mp and glmer.mp.con
    o Improved examples for clarity
    o Minor writing improvements for clarity and consistency



# multpois 0.3.2

Patch:

* Added \donttest{} directives around slow-running examples involving the ws3
  and icecream data sets, and the glmer.mp.con() function.



# multpois 0.3.1

Patch:

* Updated data and examples to set the levels of responses with "yes", "no", and
  "maybe" categories so they show in that order. Same for the icecream data to
  sort by "vanilla", "chocolate", and "strawberry", and seasons to be "fall", 
  "winter", "spring", and "summer".



# multpois 0.3.0

Minor changes:

* Fixed glmer.mp and glmer.mp.con to use 'alt' factor as a random slope in mixed-
  effects models, which brought its results in line with further testing of 
  lme4::glmer family=binomial.
* Used factor() in glm.mp.con and glmer.mp.con to reset factor levels of composite 
  factors made for post hoc pairwise comparisons. This prevents warnings from the
  formerly unused factor levels being dropped automatically.
* Minor updates to documentation for functions.
* Minor updates to vignette for presentation and writing clarity.



# multpois 0.2.1

Minor changes:

* Fixed unwanted warnings in glmer.mp.con caused when random factors end up having
  fewer levels in the subsetted table than in the full table. The fix was to update
  any random factors' levels in the subset tables constructed dynamically for pairwise
  comparisons. Any post hoc pairwise comparison calculations remain unchanged.



# multpois 0.2.0

Minor changes:

* Fixed reference style in DESCRIPTION to not include the author inside parentheses.
* Added ellipses argument (...) in package functions to be passed through.
* Added check on ellipses argument (...) to ensure they are formulated correctly.
* Added check on data frame arguments to make sure they are, in fact, data frames.
* Updated some error messages for clarity.
* Added type I ANOVAs to Anova.mp and updated documentation.
* Added additional tests for the above.
* Updated function documentation for the above.
* Updated BugReports in DESCRIPTION to be https://github.com/wobbrock/multpois/issues



# multpois 0.1.0

Major changes: 

* Initial CRAN submission.
* Implemented Anova.mp, glm.mp, glm.mp.con, glmer.mp, glmer.mp.con.
* Added all documentation.
* Wrote and passed all unit tests.
