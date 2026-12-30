#' Omnibus tests across response categories
#'
#' @param mod An `mp` fit from [glm.mp()] or [glmer.mp()].
#' @param type 1, 2 or 3, or the corresponding Roman numeral. Default 3.
#' @param test.statistic `"LR"` for likelihood-ratio tests or `"Wald"` for
#'   joint Wald tests. The default (`NULL`) uses likelihood ratios for
#'   [glm.mp()] and for Type I, and Wald tests for Types II and III
#'   with [glmer.mp()].
#' @param ... Reserved for future options.
#' @param model Original argument name, retained for named calls.
#' @description
#' Tests each predictor term jointly across all nonreference logits.
#' [car::Anova()] dispatches to this same method for `mp` objects.
#' @details
#' Type I supports only `"LR"` in this implementation. It compares
#' successive models as terms enter in order. Type II adjusts each term
#' for other terms except those containing it. Type III tests the columns
#' of a term while keeping every other column. With interactions, use sum
#' contrasts for conventional factorial Type III tests.
#'
#' For Types II and III, choose either statistic for either model.
#' Likelihood-ratio tests refit the required reduced models using
#' the original observations and random-effects structure. These refits
#' can be expensive for mixed models. Wald tests use the coefficients
#' and covariance matrix from the full fit.
#'
#' Both tests use an approximate chi-square reference distribution.
#' Interpret results cautiously with sparse cells, few groups, or
#' singular random-effect covariances.
#'
#' For three or more categories, [glm.mp()] and [glmer.mp()] use the
#' multinomial-Poisson transformation in simplified form. Each choice
#' contributes the same additive constant to the Poisson log likelihood
#' relative to the multinomial log likelihood. This constant cancels when
#' comparing models fitted to the same choices. Wald tests use the fitted
#' multinomial coefficients and their covariance directly.
#' @return An ANOVA table with chi-square statistics, degrees of freedom,
#'   `N` and upper-tail probabilities. `N` is the number of observations
#'   used to fit the model from which the statistical comparison was
#'   obtained. It counts each retained row once, as in `nobs(mod)`.
#' @examples
#' m <- glm.mp(Y ~ X1 * X2, bs3)
#' Anova.mp(m)
#' car::Anova(m, type = 2, test.statistic = "Wald")
#' r <- glmer.mp(Y ~ X1 * X2 + (1 | PId), ws2)
#' Anova.mp(r, type = 3, test.statistic = "LR")
#' @importFrom car Anova
#' @export Anova.mp
#' @exportS3Method Anova mp
Anova.mp <- function(mod, type = 3, test.statistic = NULL, ..., model = mod)
{
    if (!inherits(model, "mp"))
      stop("'model' must be created by glm.mp or glmer.mp.")
    check_dots(list(...))
    type <- match.arg(as.character(type), c("1", "2", "3", "I", "II", "III"))
    type <- match(type, c("1", "2", "3", "I", "II", "III"))
    if (type > 3L)
      type <- type - 3L

    if (is.null(test.statistic))
        test.statistic <- if (model$mixed && type != 1L) "Wald" else "LR"
    if (!is.character(test.statistic) || length(test.statistic) != 1L || !test.statistic %in% c("LR", "Wald"))
        stop("'test.statistic' must be \"LR\", \"Wald\" or NULL.")
    wald <- test.statistic == "Wald"
    if (type == 1L && wald)
        stop("Type I supports only test.statistic = \"LR\". Sequential Wald tests are not implemented.")

    tt <- model$terms
    labs <- attr(tt, "term.labels")
    assign <- attr(model$X, "assign")
    factors <- attr(tt, "factors") != 0
    k <- nrow(model$coefficients)
    df <- k * tabulate(assign, nbins = length(labs))
    stat <- numeric(length(labs))
    if (length(labs) && type == 1L) {
        ll <- vapply(0:length(labs), function(j) {
            return (subset_likelihood(model, assign <= j))
        }, numeric(1L))
        stat <- 2 * diff(ll)
    } else {
        for (j in seq_along(labs)) {
            higher <- integer()
            if (type == 2L) {
                contains <- apply(factors[factors[, j], , drop = FALSE], 2L, all)
                higher <- setdiff(which(contains), j)
            }
            if (wald) {
                index <- rep(assign, k)
                I <- diag(length(index))
                L <- I[index == j, , drop = FALSE]
                # Remove the component correlated with higher-order terms.
                if (length(higher)) {
                    H <- I[index %in% higher, , drop = FALSE]
                    V <- model$vcov
                    check_information(V)
                    L <- L - L %*% V %*% t(H) %*% solve(H %*% V %*% t(H), H)
                }
                stat[j] <- joint_test(model, L)
            } else {
                keep <- !assign %in% higher
                stat[j] <- 2*(subset_likelihood(model, keep) - subset_likelihood(model, keep & assign != j))
            }
        }
    }
    if (any(stat < -1e-5))
        stop("A reduced model fitted better than the full model. Check convergence.")
    stat <- pmax(stat, 0)

    out <- data.frame(
      Chisq = stat,
      Df = df,
      N = rep(length(model$y), length(labs)),
      "Pr(>Chisq)" = stats::pchisq(stat, df, lower.tail = FALSE),
      check.names = FALSE,
      row.names = labs
    )

    label <- if (wald) "Wald" else "likelihood-ratio"
    class(out) <- c("anova", "data.frame")
    attr(out, "heading") <- c(paste("Type", c("I", "II", "III")[type], label, "tests"),
                              paste("Response:", model$response),
                              model$diagnostics)
    return (out)
}

subset_likelihood <- function(model, keep)
{
    if (all(keep))
      return (model$logLik)

    X <- model$X[, keep, drop = FALSE]

    fit <- if (!model$mixed) {
      fit_fixed
    } else if (nlevels(model$y) == 2L) {
        fit_binary_mixed
    } else {
      fit_multi_mixed
    }

    return (fit(model, X, inference = FALSE)$ll)
}

check_information <- function(V)
{
    if (any(!is.finite(V)))
      stop("No reliable covariance matrix for Wald inference.")
    return (invisible(NULL))
}

joint_test <- function(model, L)
{
    check_information(model$vcov)
    delta <- L %*% c(t(model$coefficients))
    S <- L %*% model$vcov %*% t(L)
    return (drop(crossprod(delta, solve(S, delta))))
}
