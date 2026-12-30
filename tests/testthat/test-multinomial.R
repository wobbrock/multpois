test_that("full, additive and numeric fixed models agree with multinom", {
  d <- bs3
  d$x <- rep(seq(-1, 1, length.out = 15), 4)
  for (f in list(Y ~ X1 * X2, Y ~ X1 + X2, Y ~ x + X2)) {
    m <- glm.mp(f, d)
    ref <- nnet::multinom(f, data = d, trace = FALSE, model = TRUE, reltol = 1e-13)
    expect_equal(coef(m), coef(ref), tolerance = 1e-5)
    expect_equal(vcov(m), vcov(ref), tolerance = 1e-5)
    expect_equal(summary.mp(m)$standard.errors, summary(ref)$standard.errors, tolerance = 1e-5)
    expect_equal(summary(m), summary.mp(m))
    expect_equal(AIC(m), AIC(ref), tolerance = 1e-6)
    expect_equal(unname(rowSums(fitted(m))), rep(1, nrow(d)), tolerance = 1e-12)
    for (type in 2:3) {
      a <- Anova.mp(m, type)
      b <- car::Anova(ref, type = type)
      expect_equal(a$Chisq, b[["LR Chisq"]], tolerance = 1e-5)
      expect_equal(a$Df, b$Df)
      expect_equal(a, car::Anova(m, type = type))
    }
  }
})

test_that("sequential fits retain the original rows and choice totals", {
  m <- glm.mp(Y ~ X1 * X2, bs3)
  expect_equal(Anova.mp(m, "I")$Chisq, c(5.208179, 9.421565, 4.003851), tolerance = 1e-6)
  expect_equal(Anova.mp(model = m), Anova.mp(m, "III"))
  expect_equal(nrow(Anova.mp(glm.mp(Y ~ 1, bs3))), 0L)
  expect_equal(ncol(coef(glm.mp(Y ~ 0 + X1, bs3))), 2L)
  d <- bs3
  d$w <- rep(1:2, 30)
  d$X2[1L] <- NA
  m <- glm.mp(Y ~ X1 + X2, d, weights = w, subset = X1 == "a" | w == 2)
  keep <- with(d, !is.na(X2) & (X1 == "a" | w == 2))
  expanded <- d[rep(which(keep), d$w[keep]), ]
  expect_equal(nobs(m), sum(keep))
  expect_equal(coef(m), coef(glm.mp(Y ~ X1 + X2, expanded)), tolerance = 1e-6)
  expect_error(glm.mp(Y ~ X1 + X2, d, weights = -d$w), "positive")
})

test_that("four levels, refactoring and factor contrasts preserve joint results", {
  d <- expand.grid(Y = factor(LETTERS[1:4]), A = factor(1:3), B = factor(1:2))
  d <- d[rep(seq_len(nrow(d)), 1 + seq_len(nrow(d))^2 %% 7), ]
  contrasts(d$A) <- contr.helmert(3)
  fit <- glm.mp(Y ~ A * B, d)
  d$Y <- relevel(d$Y, "C")
  other <- glm.mp(Y ~ A * B, d)
  expect_equal(summary(other)$reference, "C")
  expect_equal(coef(other)["B", ], coef(fit)["B", ] - coef(fit)["C", ])
  expect_equal(Anova.mp(fit)$Chisq, Anova.mp(other)$Chisq, tolerance = 1e-6)
  expect_equal(Anova.mp(fit)$Df, c(6, 3, 6))
})

test_that("pairwise comparisons use full-model covariance and adjust once", {
  fit <- glm.mp(Y ~ X1 * X2, bs3)
  f <- pairwise ~ X1 * X2
  a <- glm.mp.con(fit, f)
  expect_equal(a, glm.mp.con(fit, X1 * X2))
  ref <- nnet::multinom(Y ~ X1 * X2, bs3, trace = FALSE, reltol = 1e-13)
  e <- emmeans::emmeans(ref, ~ X1 * X2 | Y, mode = "latent", df = Inf)
  joint <- emmeans::test(emmeans::contrast(e, "pairwise", adjust = "none"),
                         joint = TRUE, by = "contrast")
  # emmeans::test() rounds its reported joint statistic to three decimals.
  expect_lt(max(abs(a$contrasts$Chisq - joint$Chisq)), 0.00051)
  expect_equal(a$contrasts$p.value, p.adjust(joint$p.value, "holm"), tolerance = 1e-5)
  expect_equal(a$contrasts$N, rep(60, 6))
  simple <- glm.mp.con(fit, X1, by = "X2")
  expect_equal(simple$contrasts$Chisq, a$contrasts$Chisq[c(1, 6)])
  expect_equal(nrow(simple$estimates), 2L)
})

test_that("the reference grid preserves categorical predictors and fitted transformations", {
  d <- bs3
  d$group <- as.character(d$X1)
  d$x <- rep(seq(-1, 1, length.out = 15), 4)
  m <- glm.mp(Y ~ group + poly(x, 2), d)
  result <- glm.mp.con(m, group)
  expect_equal(unname(result$estimates[1, ]), unname(-coef(m)[, "groupb"]))
  expect_equal(nrow(result$contrasts), 1L)
})

test_that("mixed fits use category-specific intercepts and agree across optimizers", {
  f <- Y ~ X1 * X2 + (1 | PId)
  m <- suppressWarnings(glmer.mp(f, ws3))
  other <- suppressWarnings(glmer.mp(f, ws3,
      control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000))))
  expect_equal(dim(summary(m)$random.cov$PId), c(2, 2))
  expect_equal(Anova.mp(m)$Chisq, Anova.mp(other)$Chisq, tolerance = 0.001)
  expect_equal(coef(m), coef(other), tolerance = 0.001)
  expect_equal(unname(rowSums(fitted(m))), rep(1, 60), tolerance = 1e-12)
  expect_equal(Anova.mp(m, 1)$Df, rep(2, 3))
  # Independently integrated using 41 x 41 Gaussian quadrature nodes.
  # This is a sensitivity comparison. Laplace is an approximation.
  expect_lt(max(abs(coef(m)[, "X11"] - c(1.025324, 0.130936))), 0.02)
  expect_lt(max(abs(Anova.mp(m)$Chisq - c(6.97592, 6.97592, 0.70665))), 0.15)
  expect_equal(nrow(glmer.mp.con(m, X1 * X2)$contrasts), 6L)
  expect_error(glmer.mp(f, ws3, nAGQ = 2), "nAGQ")
})

test_that("mixed binary tests and contrasts use the binomial model", {
  m <- suppressMessages(glmer.mp(Y ~ X1 * X2 + (1 | PId), ws2))
  ref <- suppressMessages(lme4::glmer(Y ~ X1 * X2 + (1 | PId), ws2, family = binomial()))
  expect_equal(c(coef(m)), unname(lme4::fixef(ref)), tolerance = 1e-5)
  for (type in 2:3) {
    a <- car::Anova(ref, type = type)
    expect_equal(Anova.mp(m, type)$Chisq, a[rownames(Anova.mp(m)), "Chisq"], tolerance = 1e-5)
  }
  e <- pairs(emmeans::emmeans(ref, ~ X1 * X2), adjust = "holm")
  expect_equal(glmer.mp.con(m, X1 * X2)$contrasts$p.value, as.data.frame(e)$p.value,
               tolerance = 1e-5)
})
