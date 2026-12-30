# The shared help topic and compare_mp() are defined in glm.mp.con.R.
# This wrapper checks for a mixed model and adds its own example to that topic.

#' @rdname glm.mp.con
#' @examples
#' m <- glmer.mp(Y ~ X1 * X2 + (1 | PId), ws3)
#' glmer.mp.con(m, X1 * X2)$contrasts
#' @export
glmer.mp.con <- function(model, formula, adjust = "holm", ...)
{
    if (!inherits(model, "mp") || !model$mixed)
      stop("'model' must be created by glmer.mp.")

    return (compare_mp(model, substitute(formula), parent.frame(), adjust, ...))
}
