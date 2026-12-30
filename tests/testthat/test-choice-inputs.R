test_that("conditioning formulas compare the intended pairs and adjust together", {
    fixed <- glm.mp(Y ~ X1 * X2, bs3)
    mixed <- suppressWarnings(glmer.mp(Y ~ X1 * X2 + (1 | PId), ws3))
    f <- pairwise ~ X1 | X2
    for (m in list(fixed, mixed)) {
        compare <- if (m$mixed) glmer.mp.con else glm.mp.con
        simple <- compare(m, f, adjust = "holm")
        # Each pair describes two cells, but both tests use the same full fit.
        expect_equal(simple$contrasts$N, rep(nobs(m), 2L))
        expect_equal(nobs(m), 60L)
        expect_equal(simple, compare(m, X1, by = "X2"))
        expect_equal(simple, compare(m, pairwise ~ X1 | X2))
        expect_equal(as.character(simple$contrasts$X2), c("c", "d"))
        all <- compare(m, X1 * X2, adjust = "none")
        raw <- all$contrasts$p.raw[c(1L, 6L)]
        expect_equal(simple$contrasts$p.raw, raw)
        expect_equal(simple$contrasts$p.value, p.adjust(raw, "holm"))
    }
    expect_error(glm.mp.con(fixed, f, by = "X2"), "either")
    expect_error(glm.mp.con(fixed, X1, by = "X1"), "factor")
    expect_error(glm.mp.con(fixed, X1, test.statistic = "LR"), "Wald")
})

test_that("numeric grid points determine the contrasts for each logit", {
    d <- bs3
    d$x <- rep(seq(-1, 1, length.out = 15), 4)
    m <- glm.mp(Y ~ X1 * x, d)
    a <- glm.mp.con(m, pairwise ~ X1 | x, at = list(x = c(-1, 1)))
    expect_equal(a$contrasts$x, c(-1, 1))
    # Sum coding makes the a minus b contrast twice the X1 coefficient
    # plus twice the interaction coefficient multiplied by x.
    b <- coef(m)
    expected <- 2 * rbind(b[, "X11"] - b[, "X11:x"], b[, "X11"] + b[, "X11:x"])
    expect_equal(a$estimates, expected)
    expect_error(glm.mp.con(m, X1, at = list(z = 1)), "named list")
})

test_that("missing values in subsets and weights keep choices aligned", {
    d <- bs3
    d$w <- rep(9, nrow(d))
    d$freq <- rep(1:2, nrow(d) / 2)
    d$freq[4] <- NA
    d$X1[3] <- NA
    keep <- rep(TRUE, nrow(d))
    keep[1:2] <- c(FALSE, NA)
    m <- glm.mp(Y ~ X1 + X2, d, weights = freq, subset = keep, na.action = na.omit)
    ref <- d[-(1:4), ]
    expanded <- ref[rep(seq_len(nrow(ref)), ref$freq), ]
    expect_equal(nobs(m), nrow(ref))
    expect_equal(glm.mp.con(m, X1)$contrasts$N, nrow(ref))
    expect_equal(Anova.mp(m)$N, rep(nrow(ref), 2L))
    expect_equal(summary(m)$N, nrow(ref))
    expect_equal(weights(m), ref$freq)
    expect_equal(coef(m), coef(glm.mp(Y ~ X1 + X2, expanded)), tolerance = 1e-6)
    expect_error(glm.mp(Y ~ X2, d, weights = freq, na.action = na.fail), "missing")
    expect_error(glm.mp(Y ~ X2, d, weights = freq / 2), "positive integers")
})
