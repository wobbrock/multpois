#' Pairwise comparisons of response distributions
#'
#' @description
#' Compares conditions in the fitted model. Each row is one joint Wald
#' test of all nonreference log ratios. With two categories this is the
#' two-sided test of a single log odds difference.
#' @param model Use `glm.mp.con()` with a fit from [glm.mp()] and
#'   `glmer.mp.con()` with a fit from [glmer.mp()].
#' @param formula A factor specification such as `pairwise ~ X1 * X2` or
#'   the unquoted expression `X1 * X2`. Use categorical predictors in the
#'   fixed model. Character columns are treated as factors.
#' @param adjust A method from [stats::p.adjust()], default `"holm"`.
#' @param ... Pass `by` and `weights` to [emmeans::emmeans()]. The
#'   options `at`, `cov.reduce` and `cov.keep` go to [emmeans::ref_grid()]
#'   when the reference grid is built.
#' @details
#' The full fitted model supplies all comparisons, including any adjustment
#' for other predictors. Comparisons use the linear predictor scale at zero
#' random effects. Other factors are averaged equally by default and numeric
#' covariates use the reference grid from [emmeans::qdrg()]. For simple
#' effects, use `pairwise ~ X1 | X2` or specify `X1` with `by = "X2"`.
#' To compare groups at two values of a numeric predictor `x`, use
#' `by = "x", at = list(x = c(-1, 1))`. Adjustment covers all returned
#' tests together, including across groups.
#' Pairwise tests remain Wald tests regardless of the `test.statistic`
#' chosen for the omnibus tests in [Anova.mp()].
#'
#' For three or more categories, the multinomial-Poisson transformation
#' in [glm.mp()] and [glmer.mp()] keeps the total expected count at one
#' per choice. With three possible answers, two log odds relative to the
#' reference category describe the whole distribution. Each pairwise
#' test compares both log odds jointly, using their fitted covariance.
#' @return A list with a heading, a `contrasts` data frame and notes.
#'   `N` is the number of observations used to fit the model from which
#'   the statistical comparison was obtained. Every pair uses the same
#'   fit, so every row shows `nobs(model)`. This counts rows retained
#'   after subsetting and handling missing values. A row with a frequency
#'   weight counts once. One participant can contribute several rows.
#'   `p.raw` and `p.value` are unadjusted and adjusted probabilities.
#'   `estimates` and `standard.errors` give the differences in log odds
#'   and their standard errors for each nonreference category.
#' @examples
#' m <- glm.mp(Y ~ X1 * X2, bs3)
#' glm.mp.con(m, pairwise ~ X1 * X2, adjust = "holm")
#' glm.mp.con(m, pairwise ~ X1 | X2)$contrasts
#' @export
glm.mp.con <- function(model, formula, adjust = "holm", ...)
{
    if (!inherits(model, "mp") || model$mixed)
      stop("'model' must be created by glm.mp.")

    return (compare_mp(model, substitute(formula), parent.frame(), adjust, ...))
}

compare_mp <- function(
    model,
    expr,
    caller,
    adjust,
    ...,
    by = NULL,
    at = list(),
    cov.reduce = mean,
    cov.keep = emmeans::get_emm_option("cov.keep"))
{
    adjust <- match.arg(adjust, stats::p.adjust.methods)
    if (is.name(expr) &&
        !as.character(expr) %in% names(model$model) &&
        exists(as.character(expr), caller, inherits = TRUE)) {
        value <- eval(expr, caller)
        if (inherits(value, "formula"))
          expr <- value
    }
    if (is.call(expr) && identical(expr[[1L]], quote(`~`))) {
        if (length(expr) != 3L || !identical(expr[[2L]], quote(pairwise)))
            stop("'pairwise' is required on the left hand side of the ~ .")
        expr <- expr[[3L]]
    }
    # Separate conditioning variables before all.vars() discards the bar.
    if (is.call(expr) && identical(expr[[1L]], quote(`|`))) {
        if (!is.null(by))
            stop("Specify groups with either '|' or 'by', not both.")
        by <- all.vars(expr[[3L]])
        if (!length(by) || "|" %in% all.names(expr[[3L]]))
            stop("Supply grouping variables after a single '|'.")
        expr <- expr[[2L]]
    }
    if ("|" %in% all.names(expr))
        stop("Use a single grouping bar, e.g., pairwise ~ X1 | X2.")
    vars <- all.vars(expr)
    valid <- setdiff(names(model$model), model$response)
    if (!length(vars) || !all(vars %in% valid))
        stop("'formula' terms must be present in 'model'.")

    categorical <- function(x) return (is.factor(x) || is.character(x))
    if (!all(vapply(model$model[vars], categorical, logical(1L))))
        stop("'formula' terms must be factors: ", paste(vars, collapse = ", "))
    if (!length(setdiff(vars, by)))
        stop("At least one factor must remain to compare within each group.")
    if (length(at) && (!is.list(at) || is.null(names(at)) ||
                       !all(names(at) %in% all.vars(stats::delete.response(model$terms)))))
        stop("'at' must be a named list of predictors in the fixed model.")
    if ("test.statistic" %in% names(list(...)))
        stop("'test.statistic' is for Anova.mp(). Pairwise comparisons use Wald tests.")

    check_information(model$vcov)

    # All logits share the same predictor design. Ask emmeans to construct
    # its linear contrasts once and apply them to every category jointly.
    B <- model$coefficients
    k <- nrow(B)
    idx <- seq_len(ncol(B))

    # Preserve prediction information for terms such as poly() and scale().
    grid <- emmeans::qdrg(
      formula = model$terms,
      data = model$data,
      weights = model$weights,
      coef = B[1L,],
      vcov = model$vcov[idx, idx, drop = FALSE],
      contrasts = model$contrasts,
      at = at,
      cov.reduce = cov.reduce,
      cov.keep = cov.keep,
      df = Inf
    )

    means <- emmeans::emmeans(grid, specs = vars, by = by, ...)
    pairs <- emmeans::contrast(means, "pairwise", adjust = "none")
    D <- emmeans::linfct(pairs)
    if (!identical(colnames(D), colnames(B)))
        stop("The reference grid did not reproduce the fitted design.")
    if (!nrow(D) || anyNA(D))
        stop("No estimable pairs. Check the factor levels and grouping variables.")

    tab <- as.data.frame(pairs)
    labels <- tab[!names(tab) %in% c("estimate", "SE", "df", "z.ratio", "t.ratio", "p.value")]
    names(labels)[names(labels) == "contrast"] <- "Contrast"

    est <- D %*% t(B)
    se <- est
    stat <- numeric(nrow(D))

    for (i in seq_len(nrow(D))) {
        L <- kronecker(diag(k), D[i, , drop = FALSE])
        stat[i] <- joint_test(model, L)
        se[i, ] <- sqrt(diag(L %*% model$vcov %*% t(L)))
    }

    p <- stats::pchisq(stat, k, lower.tail = FALSE)

    result <- data.frame(
      labels,
      Chisq = stat,
      Df = k,
      N = length(model$y),
      p.raw = p,
      p.value = stats::p.adjust(p, method = adjust)
    )

    return (list(
        heading = "Joint pairwise Wald tests across response categories",
        contrasts = result,
        estimates = est,
        standard.errors = se,
        reference = levels(model$y)[1L],
        notes = c(paste("P value adjustment:", adjust, "for", length(p), "tests"), model$diagnostics)
    ))
}
