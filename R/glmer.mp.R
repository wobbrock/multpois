#' Fit a mixed multinomial logit model for repeated choices
#'
#' @description
#' Fits a multinomial logistic regression model for repeated observations.
#' Fixed effects and Gaussian random effects describe the log odds of each
#' response category relative to the first factor level.
#' @inheritParams glm.mp
#' @param formula A formula such as `Y ~ X1 * X2 + (1 | PId)`. Use ordinary
#'   single-bar random intercepts or slopes, e.g. `(1 + x | PId)`.
#' @param control For binary responses, an optional [lme4::glmerControl()]
#'   object. For three or more levels, use a list of BFGS control options
#'   for [stats::optim()]. For the alternative optimizer, pass
#'   `lme4::glmerControl(optimizer = "bobyqa")`. Only `optimizer` and
#'   `optCtrl` from this object affect the multinomial fit.
#' @param nAGQ Number of quadrature points for binary [lme4::glmer()].
#'   Multinomial mixed models support the Laplace approximation (1) only.
#' @details
#' For three or more categories, `glmer.mp()` applies the multinomial-Poisson
#' transformation described in [glm.mp()] at each possible value of the
#' random effects. Even as participant preferences vary, the expected counts
#' for each choice must sum to one. Normalizing them at this step makes
#' them the category probabilities. The conditional Poisson log likelihood
#' then differs from the conditional multinomial log likelihood by a
#' constant that depends only on the number of choices.
#'
#' `glmer.mp()` evaluates the resulting multinomial likelihood directly.
#' [RTMB::MakeADFun()] applies a Laplace approximation to the integral
#' over the random effects.
#'
#' With K categories, each random term has a separate set of coefficients
#' for each of the K - 1 nonreference logits. For example, with three
#' categories, `(1 | PId)` allows two correlated intercepts per participant.
#' Within a term the covariance is unrestricted. Separate terms are independent.
#' For two categories, `glmer.mp()` uses [lme4::glmer()] with the binomial family.
#'
#' With few observations per participant, the approximation and asymptotic
#' tests can be inaccurate. Check convergence and covariance boundaries.
#' Consider simpler random effects when the data cannot distinguish slopes.
#'
#' [Anova.mp()] uses Wald tests by default for Types II and III.
#' For likelihood-ratio tests, supply `test.statistic = "LR"` in the
#' call to [Anova.mp()] or [car::Anova()]. This requires extra model fits.
#' Type I uses likelihood ratios.
#' @return An `mp` object as in [glm.mp()], with random-effect covariances
#'   and diagnostics. Fitted probabilities evaluate random effects at zero.
#'   Use [glmer.mp.con()] for joint comparisons.
#'   `nobs()` gives the `N` shown in the tables. Each retained row counts
#'   once, so a participant can contribute several observations.
#' @references Chen, Z. and Kuo, L. (2001). A note on the estimation of the
#'   multinomial logit model with random effects. *The American Statistician*,
#'   55, 89-95. See Section 3.3.
#' @examples
#' m <- glmer.mp(Y ~ X1 * X2 + (1 | PId), ws3)
#' summary.mp(m)
#' Anova.mp(m)
#' @export
glmer.mp <- function(
    formula,
    data,
    ...,
    subset = NULL,
    weights = NULL,
    na.action = getOption("na.action"),
    contrasts = NULL,
    control = NULL,
    nAGQ = 1L)
{
    check_dots(list(...))

    spec <- prepare_mp(
      formula,
      data,
      TRUE,
      substitute(subset),
      substitute(weights),
      parent.frame(),
      na.action,
      contrasts
    )

    spec$control <- control
    spec$nAGQ <- nAGQ

    if (nlevels(spec$y) == 2L) {
        result <- fit_binary_mixed(spec)
    } else {
        if (nAGQ != 1L)
          stop("Multinomial random effects currently require nAGQ = 1.")
        if ("||" %in% all.names(formula))
            stop("Use separate single-bar random terms for multinomial responses.")

      # Only use lme4 for the design. No binomial likelihood is fitted here.
        design <- lme4::glFormula(formula, data = spec$data, family = stats::binomial(),
                                   contrasts = contrasts, na.action = stats::na.fail)
        spec$random_design <- random_blocks(design$reTrms, levels(spec$y)[-1L])
        result <- fit_multi_mixed(spec)
    }

    return (finish_mp(spec, result, match.call()))
}

fit_binary_mixed <- function(spec, X = NULL, inference = TRUE)
{
    f <- spec$formula
    d <- spec$data
    if (!is.null(X)) {
        # Hold the random structure and observations fixed in reduced models.
        name <- make.unique(c(names(d), ".mpDesign"))[ncol(d) + 1L]
        d[[name]] <- X
        rhs <- if (ncol(X)) call("+", 0, as.name(name)) else 0
        for (bar in spec$bars)
          rhs <- call("+", rhs, call("(", bar))
        f[[3L]] <- rhs
    }
    control <- spec$control
    if (is.null(control))
      control <- lme4::glmerControl()

    fit <- do.call(lme4::glmer, list(
      formula = f,
      data = d,
      family = stats::binomial(),
      weights = spec$weights,
      control = control,
      nAGQ = spec$nAGQ,
      contrasts = if (is.null(X)) spec$contrasts else NULL)
    )

    ll <- as.numeric(stats::logLik(fit))
    if (!inference)
      return (list(ll = ll))

    b <- lme4::fixef(fit)
    if (!identical(names(b), colnames(spec$X)))
      stop("Unexpected binary design matrix.")

    diagnostics <- fit@optinfo$conv$lme4$messages
    if (isTRUE(fit@optinfo$conv$opt != 0))
        diagnostics <- c(diagnostics, "Check optimizer convergence.")
    if (lme4::isSingular(fit) && !any(grepl("singular", diagnostics, ignore.case = TRUE)))
        diagnostics <- c(diagnostics, "Singular random-effects covariance.")

    return (list(
        ll = ll,
        b = matrix(b, 1L),
        V = as.matrix(stats::vcov(fit)),
        random = lapply(lme4::VarCorr(fit), as.matrix),
        diagnostics = diagnostics,
        method = paste0("Binomial mixed logit (lme4, nAGQ = ", spec$nAGQ, ")")
    ))
}

# Each random block has one vector per group. The vector stacks the slopes
# for category 2, then category 3, etc. L maps independent standard normals to
# these correlated effects. The lower triangle can approach a singular fit.
random_blocks <- function(re, categories)
{
    blocks <- lapply(seq_along(re$cnms), function(i) {
        z <- Matrix::t(re$Ztlist[[i]])
        names <- re$cnms[[i]]
        r <- length(names)
        k <- length(categories)
        ng <- ncol(z) %/% r
        q <- r * k
        triangle <- lower.tri(diag(q), diag = TRUE)
        map <- matrix(sum(triangle) + 1L, q, q)
        map[triangle] <- seq_len(sum(triangle))
        # Reorder (slope, logit, group) to (slope, group, logit).
        order <- aperm(array(seq_len(q * ng), c(r, k, ng)), c(1L, 3L, 2L))
        return (list(
            Z = z, q = q, map = map, order = c(order), nu = q * ng,
            labels = c(outer(names, categories, function(x, a) return (paste(a, x, sep = ":")))),
            start = 0.5 * diag(q)[triangle]
        ))
    })
    names(blocks) <- names(re$cnms)
    return (blocks)
}

# Direct categorical likelihood with a Poisson mean normalized *inside*
# the random-effects integral. No random common rate is estimated.
fit_multi_mixed <- function(spec, X = spec$X, inference = TRUE)
{
    blocks <- spec$random_design
    k <- nlevels(spec$y) - 1L
    p <- ncol(X)
    y <- as.integer(spec$y) - 1L
    w <- spec$weights
    index <- cbind(which(y > 0L), y[y > 0L])
    theta <- unlist(lapply(blocks, function(z) return (z$start)), use.names = FALSE)
    nu <- sum(vapply(blocks, function(z) return (z$nu), numeric(1L)))
    # Use signed diagonal entries. Their squares can reach zero without
    # optimizing an unbounded log standard deviation.
    objective <- function(par) {
        combine <- RTMB::ADoverload("c")
        eta <- if (p) X %*% par$beta else matrix(0, length(y), k)
        a <- 0L
        b <- 0L
        for (block in blocks) {
            nt <- length(block$start)
            vals <- combine(par$theta[a + seq_len(nt)], 0)
            L <- RTMB::matrix(vals[block$map], block$q)
            U <- RTMB::matrix(par$u[b + seq_len(block$nu)], block$q)
            slopes <- RTMB::matrix((L %*% U)[block$order], ncol = k)
            eta <- eta + block$Z %*% slopes
            a <- a + nt
            b <- b + block$nu
        }
        denom <- 0
        for (j in seq_len(k))
          denom <- RTMB::logspace_add(denom, eta[, j])

        return (sum(w * denom) - sum(w[y > 0L] * eta[index]) - sum(RTMB::dnorm(par$u, log = TRUE)))
    }
    scale <- sqrt(colMeans(X^2))
    if (p)
      X <- sweep(X, 2L, scale, "/")
    params <- list(beta = matrix(0, p, k), theta = theta, u = numeric(nu))
    obj <- RTMB::MakeADFun(objective, params, random = "u", silent = TRUE)
    ctrl <- spec$control
    if (inherits(ctrl, "glmerControl")) {
        if (!all(ctrl$optimizer == "bobyqa"))
            stop("For multinomial fits use a BFGS control list or glmerControl(optimizer = 'bobyqa').")
        opt <- minqa::bobyqa(obj$par, obj$fn, control = ctrl$optCtrl)
        par <- opt$par
        code <- opt$ierr
    } else {
        settings <- utils::modifyList(list(reltol = 1e-12, maxit = 500L), as.list(ctrl))
        opt <- stats::optim(obj$par, obj$fn, obj$gr, method = "BFGS", control = settings)
        par <- opt$par
        code <- opt$convergence
    }
    ll <- -as.numeric(obj$fn(par))
    score <- max(abs(obj$gr(par)))
    if (code != 0 || !is.finite(ll) || !is.finite(score) || score > 0.01)
        stop("Multinomial mixed fit did not converge. Check scaling, separation and random effects.")

    if (!inference)
      return (list(ll = ll))

    # Invert the joint information before extracting fixed effects, so
    # uncertainty from estimating the random covariance is included.
    H <- stats::optimHess(par, obj$fn, obj$gr, control = list(ndeps = rep(1e-4, length(par))))
    pos <- seq_len(p * k)
    b <- t(matrix(par[pos], p, k) / scale)
    diagnostics <- character()
    if (any(!is.finite(H)) || min(eigen(H, symmetric = TRUE, only.values = TRUE)$values) <= 0) {
        diagnostics <- "Nonpositive information matrix. Standard errors and Wald tests are unavailable."
        V <- matrix(NA_real_, length(pos), length(pos))
    } else {
        V <- solve(H)[pos, pos, drop = FALSE] / tcrossprod(rep(scale, k))
    }
    a <- length(pos)
    G <- vector("list", length(blocks))
    names(G) <- names(blocks)
    for (i in seq_along(blocks)) {
        block <- blocks[[i]]
        nt <- length(block$start)
        vals <- c(par[a + seq_len(nt)], 0)
        L <- matrix(vals[block$map], block$q)
        G[[i]] <- tcrossprod(L)
        dimnames(G[[i]]) <- list(block$labels, block$labels)
        if (min(svd(L, nu = 0, nv = 0)$d) < 1e-4)
            diagnostics <- c(diagnostics, paste("Singular random-effects covariance for", names(G)[i]))
        a <- a + nt
    }
    if (length(diagnostics))
      warning(paste(diagnostics, collapse = "\n"), call. = FALSE)

    return (list(
        ll = ll,
        b = b,
        V = V,
        random = G,
        diagnostics = diagnostics,
        method = "Multinomial mixed logit (Laplace approximation)"
    ))
}
