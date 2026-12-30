# Both factors vary within participant. Generate positive, uneven counts
# for every response and expand them to one row per choice.
slope_data <- function()
{
    answers <- c("yes", "no", "maybe")
    d <- expand.grid(Y = factor(answers, levels = answers),
                     X1 = factor(c("a", "b")), X2 = factor(c("c", "d")),
                     PId = factor(seq_len(28)))
    contrasts(d$X1) <- contrasts(d$X2) <- "contr.sum"
    set.seed(42, kind = "Mersenne-Twister")
    n <- 1L + floor(24 * runif(nrow(d))^2)
    n <- n + 8L * (d$X1 == "b" & d$X2 == "d" & d$Y == "no")
    return (d[rep(seq_len(nrow(d)), n), ])
}

# Reference values from sommer 4.5.32, Laplace ML, "yes" as reference.
# Give each logit a random score at each X1 level (first test) or X1:X2
# cell (second test). Convert their unrestricted covariance to sum-coded
# intercepts and slopes. Allow for numerical differences between optimizers.
test_that("each nonreference logit has its own participant slope for X1", {
    m <- glmer.mp(Y ~ X1 * X2 + (X1 | PId), data = slope_data())
    s <- summary(m)
    G <- s$random.cov$PId
    slopes <- c("no:X11", "maybe:X11")

    expect_length(s$diagnostics, 0L)
    expect_equal(dim(G), c(4L, 4L))
    expect_equal(unname(G[slopes, slopes]),
                 matrix(c(0.28986, 0.30717, 0.30717, 0.71214), 2), tolerance = 0.001)
    expect_equal(unname(coef(m)[, "X11"]), c(-0.15423, 0.02864), tolerance = 0.001)
    expect_equal(unname(s$standard.errors[, "X11"]), c(0.11471, 0.16977), tolerance = 0.001)
    expect_lt(abs(as.numeric(logLik(m)) + 3112.49041), 0.001)
})

test_that("participant interaction slopes preserve joint term and pairwise tests", {
    m <- glmer.mp(Y ~ X1 * X2 + (X1 * X2 | PId), data = slope_data())
    s <- summary(m)
    G <- s$random.cov$PId
    slopes <- c("no:X11:X21", "maybe:X11:X21")

    expect_length(s$diagnostics, 0L)
    expect_equal(dim(G), c(8L, 8L))
    expect_equal(unname(G[slopes, slopes]),
                 matrix(c(0.30576, 0.14398, 0.14398, 0.41620), 2), tolerance = 0.001)
    expect_equal(unname(coef(m)[, "X11:X21"]), c(0.33321, 0.29354), tolerance = 0.001)
    expect_lt(abs(as.numeric(logLik(m)) + 2956.34959), 0.001)

    a <- car::Anova(m)
    expect_equal(rownames(a), c("X1", "X2", "X1:X2"))
    expect_equal(a$Df, rep(2, 3))
    expect_equal(a$Chisq, c(6.04639, 5.48963, 8.32386), tolerance = 0.001)

    p <- glmer.mp.con(m, X1 * X2, adjust = "holm")$contrasts
    expect_equal(p$Df, rep(2, 6))
    expect_equal(p$p.value, p.adjust(p$p.raw, "holm"))
    expected <- c(1, 1, 0.01710755, 1, 0.00078686, 0.01556718)
    expect_lt(max(abs(p$p.value - expected)), 0.0001)
})
