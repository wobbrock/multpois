#' Fit a multinomial logit model for independent choices
#'
#' @description
#' Fits a multinomial logistic regression model for independent observations.
#' Each set of coefficients describes the log odds of one response category
#' relative to the first factor level. To change the reference category,
#' use [stats::relevel()] before fitting.
#'
#' @param formula A formula with a single unordered factor on the left.
#'   Fixed predictors may include factors, numbers and interactions.
#' @param data A data frame with one row per choice.
#' @param ... Reserved for future options. Unrecognized arguments are rejected.
#' @param subset Optional logical or integer row selector evaluated in `data`.
#' @param weights Optional positive integer frequency weights, one per choice.
#' @param na.action Missing-data policy used by [stats::model.frame()].
#'   Applied to responses, predictors, grouping variables and frequency
#'   weights together after subsetting.
#' @param contrasts Optional named list of predictor contrasts.
#' @param control A list from [stats::glm.control()] giving convergence
#'   tolerance, maximum iterations and tracing.
#'
#' @details
#' For three or more categories, `glm.mp()` uses the multinomial-Poisson
#' transformation (the Poisson trick) in simplified form. Think of each
#' choice as one count for the chosen category and zero for all others.
#' Each observation has its own Poisson intercept shared across categories.
#' At its fitted value, the expected counts sum to one and are exactly
#' the category probabilities.
#'
#' Removing this intercept leaves the multinomial log likelihood plus
#' a constant. `glm.mp()` drops the constant and maximizes
#' the multinomial log likelihood directly, without expanding the data or
#' fitting a separate Poisson regression. This works for additive models,
#' interactions and numeric predictors. See [glmer.mp()] for repeated choices.
#'
#' For two categories, `glm.mp()` uses [stats::glm.fit()] with the binomial
#' family. The design matrix must have full column rank.
#' Use sum contrasts on factors for conventional factorial Type III tests.
#' [Anova.mp()] defaults to likelihood-ratio tests for these models.
#' For Type II or III Wald tests, pass `test.statistic = "Wald"` to
#' [Anova.mp()] or [car::Anova()].
#'
#' @return An `mp` object containing the original call, model frame, fixed
#'   design, category-by-predictor coefficient matrix, covariance and log
#'   likelihood. Use [summary.mp()], [Anova.mp()] and [glm.mp.con()].
#'   `nobs()` gives the `N` shown in the tables. It counts each retained
#'   row once, regardless of its frequency weight.
#' @references Baker, S. G. (1994). The multinomial-Poisson transformation.
#'   *The Statistician*, 43, 495-504. \doi{10.2307/2348134}
#' @examples
#' m <- glm.mp(Y ~ X1 + X2, bs3)
#' summary(m)
#' Anova.mp(m)
#' glm.mp.con(m, pairwise ~ X1)
#' @export
glm.mp <- function(
    formula,
    data,
    ...,
    subset = NULL,
    weights = NULL,
    na.action = getOption("na.action"),
    contrasts = NULL,
    control = stats::glm.control())
{
    check_dots(list(...))

    spec <- prepare_mp(
      formula,
      data,
      FALSE,
      substitute(subset),
      substitute(weights),
      parent.frame(),
      na.action,
      contrasts
    )
    spec$control <- control

    return (finish_mp(spec, fit_fixed(spec), match.call()))
}

# Profile the choice-specific Poisson intercept. Subtracting the largest
# score before exponentiating prevents overflow even for extreme log odds.
choice_logprob <- function(eta)
{
    score <- cbind(0, eta)
    score <- score - apply(score, 1L, max)
    return (score - log(rowSums(exp(score))))
}

fit_fixed <- function(spec, X = spec$X, inference = TRUE)
{
    y <- spec$y
    w <- spec$weights
    k <- nlevels(y)
    p <- ncol(X)
    ctrl <- do.call(stats::glm.control, spec$control)
    if (!p) return (list(ll = -sum(w) * log(k)))
    if (k == 2L) {
        m <- stats::glm.fit(X, as.numeric(y) - 1L, weights = w,
                            family = stats::binomial(), control = ctrl)
        if (!m$converged) stop("Binomial fit did not converge.")
        b <- matrix(m$coefficients, nrow = 1L)
        method <- "Binomial logistic regression"
    } else {
        # Newton updates of the profiled Poisson log likelihood. The off-diagonal
        # blocks account for competition between categories within one choice.
        Y <- diag(k)[as.integer(y), -1L, drop = FALSE]
        scale <- sqrt(colMeans(X^2))
        design <- sweep(X, 2L, scale, "/")
        b <- matrix(0, k - 1L, p)
        index <- cbind(seq_along(y), as.integer(y))
        logp <- choice_logprob(design %*% t(b))
        ll <- sum(w * logp[index])
        converged <- FALSE
        for (i in seq_len(ctrl$maxit)) {
            P <- exp(logp[, -1L, drop = FALSE])
            score <- crossprod(design, w * (Y - P))
            info <- fixed_information(design, w, P)
            step <- matrix(solve(info, c(score)), nrow = p)
            fraction <- 1
            repeat {
                candidate <- b + fraction * t(step)
                logp <- choice_logprob(design %*% t(candidate))
                next_ll <- sum(w * logp[index])
                if (is.finite(next_ll) && next_ll >= ll - 1e-12 * (1 + abs(ll))) break
                fraction <- fraction / 2
                if (fraction < 1e-10) stop("Could not improve the multinomial likelihood.")
            }
            b <- candidate
            if (ctrl$trace) message("Iteration ", i, " log likelihood ", next_ll)
            converged <- abs(next_ll - ll) <= ctrl$epsilon * (0.1 + abs(ll))
            ll <- next_ll
            if (converged) break
        }
        if (!converged) stop("Multinomial fit did not converge. Check for separation or increase maxit.")
        b <- sweep(b, 2L, scale, "/")
        method <- "Multinomial logit (maximum likelihood)"
    }
    logp <- choice_logprob(X %*% t(b))
    ll <- sum(w * logp[cbind(seq_along(y), as.integer(y))])
    if (!inference) return (list(ll = ll))
    if (any(logp < log(1e-8)))
        warning("Some fitted probabilities are near zero. Check for separation before using Wald tests.")
    V <- solve(fixed_information(X, w, exp(logp[, -1L, drop = FALSE])))
    return (list(b = b, V = V, ll = ll, method = method))
}

fixed_information <- function(X, w, P)
{
    blocks <- lapply(seq_len(ncol(P)), function(j) {
        return (do.call(cbind, lapply(seq_len(ncol(P)), function(h) {
            return (crossprod(X, (w * P[, j] * ((j == h) - P[, h])) * X))
        })))
    })
    return (do.call(rbind, blocks))
}
