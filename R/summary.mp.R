#' Summarize a nominal response model
#'
#' @param object A model fitted with [glm.mp()] or [glmer.mp()].
#' @param ... Reserved for future options.
#' @description
#' Shows log odds for each response level relative to the first, using the
#' original predictor coding. A mixed-model coefficient compares choices
#' for a given value of the random effects. The two calls `summary(m)` and
#' `summary.mp(m)` are equivalent. Assign the result to save it for later.
#' @details
#' With three or more categories, [glm.mp()] and [glmer.mp()] use the
#' multinomial-Poisson transformation. Each choice has a total expected
#' count of one. The ratio of two expected counts is then the ratio of
#' the corresponding probabilities. The summary reports coefficients
#' for these log ratios. The common adjustment for each choice cancels
#' from the ratios, so it has no coefficient in the summary.
#' @return A printable `mp_summary` list containing `coefficients`,
#'   `standard.errors`, `z`, `p.value`, `vcov`, `random.cov`, diagnostics,
#'   log likelihood, deviance (minus twice the log likelihood) and AIC.
#'   `N`, printed as Observations, counts the rows used to fit the model.
#'   A participant may contribute several observations.
#'   The covariance matrix orders predictors within response categories.
#'   Individual Wald p-values are unadjusted. The `test.statistic` option
#'   in [Anova.mp()] applies only to joint tests of model terms.
#' @examples
#' m <- glm.mp(Y ~ X1 * X2, bs3)
#' summary.mp(m)
#' s <- summary(m)
#' s$standard.errors
#' @export summary.mp
#' @exportS3Method summary mp
summary.mp <- function(object, ...)
{
    if (!inherits(object, "mp"))
      stop("Expected a model fitted by glm.mp or glmer.mp.")

    b <- object$coefficients
    se <- matrix(sqrt(diag(object$vcov)), nrow(b), byrow = TRUE, dimnames = dimnames(b))
    z <- b / se

    return (structure(list(
        call = object$call,
        method = object$method,
        reference = levels(object$y)[1L],
        N = length(object$y),
        coefficients = b,
        standard.errors = se,
        z = z,
        p.value = 2*stats::pnorm(-abs(z)),
        vcov = object$vcov,
        random.cov = object$random,
        diagnostics = object$diagnostics,
        logLik = object$logLik,
        deviance = object$deviance,
        AIC = stats::AIC(object)
    ), class = "mp_summary"))
}

#' @export
print.mp_summary <- function(x, digits = max(3L, getOption("digits") - 3L), ...)
{
    cat(x$method, "\n")
    print(x$call)
    cat("Observations:", x$N, "   Reference:", x$reference, "\n")

    if (length(x$diagnostics))
      cat(paste0("* ", x$diagnostics), sep = "\n")

    if (length(x$random.cov)) {
        cat("\nRandom effects\n")
        for (i in seq_along(x$random.cov)) {
            g <- x$random.cov[[i]]
            sd <- sqrt(diag(g))
            cat("Group:", names(x$random.cov)[i], "\n")
            print(cbind("Std. Dev." = sd), digits = digits)
            if (length(sd) > 1L) {
                corr <- g / tcrossprod(sd)
                corr[!is.finite(corr)] <- NA_real_
                cat("Correlations\n")
                print(corr, digits = digits)
            }
        }
    }
    for (j in seq_len(nrow(x$coefficients))) {
        cat("\n", rownames(x$coefficients)[j], " vs ", x$reference, "\n", sep = "")
        coefs <- cbind(
          Estimate = x$coefficients[j, ],
          "Std. Error" = x$standard.errors[j, ],
          "z value" = x$z[j, ],
          "Pr(>|z|)" = x$p.value[j, ]
        )
        rownames(coefs) <- colnames(x$coefficients)
        stats::printCoefmat(coefs, digits = digits, na.print = "NA")
    }

    cat("\nLog likelihood:", round(x$logLik, digits), "   Deviance:", round(x$deviance, digits), "   AIC:", round(x$AIC, digits), "\n")

    return (invisible(x))
}

#' @export
print.mp <- function(x, ...)
{
    cat(x$method, "\n")
    print(x$call)
    cat("\nCoefficients relative to", levels(x$y)[1L], "\n")
    print(x$coefficients, ...)
    if (length(x$diagnostics)) cat(paste0("* ", x$diagnostics), sep = "\n")
    return (invisible(x))
}
