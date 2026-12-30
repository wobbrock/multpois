# Model preparation is shared by all engines. Never treat expanded rows
# as independent choices when dropping missing data or applying weights.
check_dots <- function(dots)
{
    if ("family" %in% names(dots))
      stop("'...' cannot contain a 'family' argument.")

    if (length(dots))
      stop("Unsupported argument(s) in '...': ", paste(names(dots), collapse = ", "))

    return (invisible(NULL))
}

prepare_mp <- function(formula, data, mixed, subset_expr, weight_expr, caller, na.action, contrasts)
{
    if (!is.data.frame(data))
      stop("'data' must be a long-format data frame.")
    if (!inherits(formula, "formula") || length(formula) != 3L)
        stop("'formula' must have a dependent variable on the left-hand side.")
    if (!is.name(formula[[2L]]))
        stop("'formula' must only have one dependent variable. Use a factor column name.")

    response <- as.character(formula[[2L]])
    if (!is.factor(data[[response]]) || is.ordered(data[[response]]))
        stop("'formula' must have a nominal dependent variable of type 'factor'.")

    bars <- reformulas::findbars(formula)
    if (!mixed && length(bars))
      stop("'formula' cannot have random factors.")
    if (mixed && !length(bars))
      stop("'formula' must have at least one random factor, e.g., (1|PId).")

    w <- eval(weight_expr, data, caller)
    keep <- eval(subset_expr, data, caller)
    if (is.null(w))
      w <- rep(1, nrow(data))
    if (!is.numeric(w) || length(w) != nrow(data))
        stop("Supply one frequency weight per original row.")
    if (!is.null(keep)) {
        if (!is.numeric(keep) && !is.logical(keep))
          stop("Invalid row subset.")
        data <- data[keep, , drop = FALSE]
        w <- w[keep]
    }
    fixed <- if (mixed) reformulas::nobars(formula) else formula

    # Filter on every variable, including the grouping factors. Keep the
    # corresponding raw rows so transformations can be evaluated by emmeans.
    all_terms <- if (mixed) reformulas::subbars(formula) else formula
    # Apply na.action to the response, predictors, groups and weights together.
    # Pass the evaluated weights so a column named w cannot replace them.
    frame <- do.call(stats::model.frame, list(formula = all_terms, data = data,
                     weights = w, na.action = na.action, drop.unused.levels = TRUE))
    rows <- match(row.names(frame), row.names(data))
    data <- data[rows, , drop = FALSE]
    w <- stats::model.weights(frame)
    if (!nrow(data) || anyNA(rows))
      stop("No usable choices or invalid row names.")
    if (any(!is.finite(w) | w <= 0 | w != floor(w)))
        stop("Frequency weights must be finite positive integers.")
    mf <- stats::model.frame(fixed, data, na.action = stats::na.fail, drop.unused.levels = TRUE)

    y <- stats::model.response(mf)
    if (nlevels(y) < 2L)
      stop("At least two observed response levels are required.")
    if (nlevels(y) < nlevels(data[[response]]))
      warning("Dropped unobserved response levels. Check the reference category.")
    data[[response]] <- y

    tt <- stats::terms(mf)
    if (length(attr(tt, "offset")))
      stop("Offsets are not supported.")

    X <- stats::model.matrix(tt, mf, contrasts.arg = contrasts)
    if (!ncol(X) || any(!is.finite(X)) || qr(X)$rank != ncol(X))
        stop("The fixed-effect design must be finite, nonempty and full rank.")

    return (list(
        formula = formula,
        fixed = fixed,
        terms = tt,
        response = response,
        data = data,
        model = mf,
        y = y,
        X = X,
        weights = w,
        mixed = mixed,
        contrasts = attr(X, "contrasts"),
        bars = bars
    ))
}

finish_mp <- function(spec, result, call)
{
    b <- result$b
    cats <- levels(spec$y)
    dimnames(b) <- list(cats[-1L], colnames(spec$X))
    nm <- c(outer(colnames(b), rownames(b), function(x,a) return (paste(a, x, sep = ":"))))
    V <- result$V
    dimnames(V) <- list(nm, nm)
    prob <- exp(choice_logprob(spec$X %*% t(b)))
    dimnames(prob) <- list(row.names(spec$model), cats)

    return (structure(
      c(spec,
        list(call = call,
             coefficients = b,
             vcov = V,
             fitted.values = prob,
             logLik = result$ll,
             deviance = -2 * result$ll,
             method = result$method,
             random = result$random,
             diagnostics = result$diagnostics,
             npar = length(b) + sum(vapply(result$random, function(g) return (ncol(g)*(ncol(g)+1)/2), numeric(1L)))
    )), class = "mp"))
}

#' @importFrom stats formula logLik model.matrix nobs vcov
#' @export
vcov.mp <- function(object, ...) return (object$vcov)

#' @export
nobs.mp <- function(object, ...) return (length(object$y))

#' @export
logLik.mp <- function(object, ...) {
    return (structure(object$logLik, df = object$npar, nobs = length(object$y), class = "logLik"))
}

#' @export
model.matrix.mp <- function(object, ...) return (object$X)

#' @export
formula.mp <- function(x, ...) return (x$formula)
