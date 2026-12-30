# multpois

*Jacob O. Wobbrock, University of Washington <wobbrock@uw.edu>*

**multpois** fits multinomial fixed- and mixed-effects models in R using
familiar `glm()` and `glmer()` formulas. It provides coefficient summaries,
`car::Anova()` tables and pairwise comparisons with adjusted p-values.

For example, do adults and children choose vanilla, chocolate and
strawberry in different proportions? Does that difference change with
the season?

Use `glm.mp()` for independent choices and `glmer.mp()` for repeated choices
by the same people. The mixed model supports random intercepts and slopes.
Each omnibus test examines a predictor across all response categories.

The name **multpois** is short for the **multinomial-Poisson transformation**.
For three or more categories, the package uses a simplified form of this
transformation that lets it fit the multinomial model directly.

## Installation

> **Version 0.4.0 preview.** The examples below use the GitHub version.
> [CRAN](https://CRAN.R-project.org/package=multpois) currently offers
> 0.3.3. If you upgrade to 0.4.0, refit your saved models.

Install the [CRAN release](https://CRAN.R-project.org/package=multpois)
and check its version.

```r
install.packages("multpois")
packageVersion("multpois")
```

The examples below require multpois 0.4.0 or later and R 4.1.0 or later.
For an earlier release, use `help(package = "multpois")` to see the
documentation for your installed version.

## One answer per person

Each row is a choice. Use an unordered factor for the response. In the
example data the first response level is `yes`, and the predictor factors
already use sum contrasts.

```r
library(multpois)
m <- glm.mp(Y ~ X1 * X2, data = bs3)
summary(m)
car::Anova(m)
glm.mp.con(m, X1 * X2, adjust = "holm")$contrasts
```

The four conditions give six pairs. Each row of the comparison table tests
whether the mix of `yes`, `no` and `maybe` differs between two conditions.
Holm's procedure adjusts the six p-values together.

In the test tables, **`N` is the number of observations used to fit the
model from which the statistical comparison was obtained.** All six
comparisons use the same model, so each reports `N = 60` even though the
two conditions in a pair contain 15 observations each.

Use `Y ~ X1 + X2` to omit the interaction. For conventional factorial Type III
tests on your own data, set `contrasts(df$X1) <- "contr.sum"` and likewise
for every other factor predictor before fitting.

## Repeated answers

In this example, each person chooses a flavor once per season. The term
`(1 | PId)` allows participants to differ in their flavor preferences.

```r
library(multpois)
m <- glmer.mp(Pref ~ Age * Season + (1 | PId), data = icecream)
summary.mp(m)
Anova.mp(m)
glmer.mp.con(m, pairwise ~ Age | Season, adjust = "holm")$contrasts
```

This asks four questions, one per season. Each compares the entire mix of
flavors for adults and children. Holm's procedure adjusts the four p-values
together. Each comparison reports `N = 160` because 40 participants
each made four choices. The example has a singular random-effects
covariance. Treat these tests as illustrative.

## Choosing the omnibus test

`Anova.mp()` and `car::Anova()` default to Type III. For Types II and III,
`glm.mp()` fits default to likelihood-ratio tests and `glmer.mp()` fits
default to Wald tests. Either fit accepts either choice in the ANOVA call.

```r
library(multpois)
m <- glm.mp(Y ~ X1 * X2, data = bs3)
car::Anova(m, type = 2, test.statistic = "Wald")

b <- glmer.mp(Y ~ X1 * X2 + (1 | PId), data = ws2)
Anova.mp(b, type = 3, test.statistic = "LR")
```

Likelihood-ratio tests fit additional models, which can take time with
random effects. Type I compares successive models in order and currently
supports only `"LR"`. The choice applies only to the omnibus table.

## Mathematical background

The [multinomial-Poisson transformation](https://doi.org/10.2307/2348134)
is also called the Poisson trick. Write a choice of chocolate as three
counts, `(0, 1, 0)`. Use the three flavor probabilities as the expected
counts. Because they sum to one, the Poisson likelihood for that answer
is the probability of choosing chocolate times a constant. Dropping that
constant leaves the estimates unchanged. This is why `glm.mp()` can use
the transformation without fitting a separate Poisson regression.

For repeated choices, `glmer.mp()` applies the same reasoning for every
possible set of participant preferences. The probabilities always sum to
one, so the constant stays the same. The model accounts for variation
in those preferences using a Laplace approximation via
[RTMB](https://cran.r-project.org/package=RTMB). For two categories, the
package uses binomial logistic regression, with random effects if specified.

## Updating from earlier versions

Version 0.4.0 returns an `mp` object. Refit models saved with previous
versions. Use `summary()`, `coef()`, `vcov()`, `fitted()` and `car::Anova()`
on the new objects. The pairwise functions also accept `pairwise ~ X1 * X2`.
See `vignette("multpois", package = "multpois")` for interpretation, limits
and worked examples.

## License

Copyright (C) 2024-2026 Jacob O. Wobbrock

multpois is licensed under the GNU General Public License,
version 2 or later (GPL-2.0-or-later). See [LICENSE](https://github.com/wobbrock/multpois/blob/main/LICENSE)
for details.
