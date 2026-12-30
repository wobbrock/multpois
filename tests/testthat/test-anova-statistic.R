test_that("test.statistic preserves the defaults and works through car::Anova", {
  fixed <- glm.mp(Y ~ X1 * X2, bs3)
  mixed <- suppressWarnings(glmer.mp(Y ~ X1 * X2 + (1 | PId), ws3))

  for (type in 2:3) {
    expect_equal(Anova.mp(fixed, type), Anova.mp(fixed, type, test.statistic = "LR"))
    expect_equal(Anova.mp(mixed, type), Anova.mp(mixed, type, test.statistic = "Wald"))
    expect_equal(car::Anova(fixed, type = type, test.statistic = "Wald"),
                 Anova.mp(model = fixed, type = type, test.statistic = "Wald"))
    expect_equal(car::Anova(mixed, type = type, test.statistic = "LR"),
                 Anova.mp(mixed, type = type, test.statistic = "LR"))
  }
  expect_equal(Anova.mp(fixed, "I", test.statistic = "LR"), Anova.mp(fixed, 1))
  expect_equal(Anova.mp(mixed, "I", test.statistic = "LR"), Anova.mp(mixed, 1))
  expect_equal(Anova.mp(mixed, test.statistic = NULL), Anova.mp(mixed, "III"))
  expect_match(attr(Anova.mp(fixed, "II", test.statistic = "Wald"), "heading")[1],
               "Type II Wald tests")
  expect_match(attr(Anova.mp(mixed, test.statistic = "LR"), "heading")[1],
               "Type III likelihood-ratio tests")
})

test_that("fixed Wald tests agree with car and the joint multinom coefficients", {
  control <- glm.control(epsilon = 1e-13)
  binary <- glm.mp(Y ~ X1 * X2, bs2, control = control)
  g <- glm(Y ~ X1 * X2, data = bs2, family = binomial(), control = control)
  for (type in 2:3) {
    a <- Anova.mp(binary, type, test.statistic = "Wald")
    ref <- car::Anova(g, type = type, test.statistic = "Wald")
    expect_equal(a$Chisq, ref[rownames(a), "Chisq"], tolerance = 1e-6)
  }

  m <- glm.mp(Y ~ X1 * X2, bs3)
  ref <- nnet::multinom(Y ~ X1 * X2, data = bs3, trace = FALSE, reltol = 1e-13)
  # Select both response categories for each term by name.
  expected <- vapply(colnames(coef(ref))[-1L], function(term) {
    b <- coef(ref)[, term]
    keys <- paste(names(b), term, sep = ":")
    V <- vcov(ref)[keys, keys]
    return (sum(b * solve(V, b)))
  }, numeric(1L), USE.NAMES = FALSE)
  a <- Anova.mp(m, "III", test.statistic = "Wald")
  expect_equal(a$Chisq, expected, tolerance = 1e-5)
  expect_equal(a$Df, rep(2, 3))
  expect_equal(a[[4]], pchisq(expected, 2, lower.tail = FALSE), tolerance = 1e-5)
})

test_that("mixed LR tests compare the intended models for both response sizes", {
  for (d in list(ws2, ws3)) {
    # Keep the sum-coded interaction even when dropping a Type III main effect.
    d$A <- ifelse(d$X1 == "a", 1, -1)
    d$B <- ifelse(d$X2 == "c", 1, -1)
    d$AB <- d$A * d$B
    ll <- function(f) {
      if (nlevels(d$Y) == 2L)
        fit <- suppressMessages(lme4::glmer(f, data = d, family = binomial()))
      else
        fit <- suppressWarnings(glmer.mp(f, d))
      return (as.numeric(logLik(fit)))
    }
    full <- ll(Y ~ A + B + AB + (1 | PId))
    additive <- ll(Y ~ A + B + (1 | PId))
    ii <- 2 * c(additive - ll(Y ~ B + (1 | PId)),
                additive - ll(Y ~ A + (1 | PId)), full - additive)
    iii <- 2 * c(full - ll(Y ~ B + AB + (1 | PId)),
                 full - ll(Y ~ A + AB + (1 | PId)), full - additive)

    m <- suppressMessages(suppressWarnings(glmer.mp(Y ~ X1 * X2 + (1 | PId), d)))
    a <- suppressMessages(Anova.mp(m, "II", test.statistic = "LR"))
    b <- suppressMessages(Anova.mp(m, "III", test.statistic = "LR"))
    expect_equal(a$Chisq, ii, tolerance = 1e-5)
    expect_equal(b$Chisq, iii, tolerance = 1e-5)
    expect_equal(b$N, rep(nrow(d), 3))
    expect_equal(b$Df, rep(nlevels(d$Y) - 1L, 3))
    expect_equal(b[[4]], pchisq(iii, b$Df, lower.tail = FALSE), tolerance = 1e-5)
  }
})

test_that("unsupported tests and missing Wald information give informative errors", {
  m <- glm.mp(Y ~ X1 * X2, bs3)
  for (bad in list("F", "W", NA_character_, 1, character(), c("LR", "Wald")))
    expect_error(Anova.mp(m, test.statistic = bad), "test.statistic")
  expect_error(car::Anova(m, type = "I", test.statistic = "Wald"), "Type I.*LR")
  expected <- Anova.mp(m)
  m$vcov[] <- NA_real_
  expect_error(Anova.mp(m, test.statistic = "Wald"), "covariance")
  expect_equal(Anova.mp(m, test.statistic = "LR"), expected)
})
