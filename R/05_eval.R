# =============================================================================
#  Evaluation. Builds an environment containing the `eml` operator and the
#  user-supplied bindings, then defers to `base::eval`. Vectorised input
#  values flow through unchanged because `exp` and `log` are vectorised.
# =============================================================================

#' Evaluate an EML expression at variable bindings
#'
#' Builds an environment containing the `eml` operator and the
#' user-supplied bindings, then defers to [base::eval]. Vectorised
#' inputs are supported transparently — if `vars$x` is length N, the
#' result is length N.
#'
#' By default the result is complex (the principal-branch domain of
#' EML). Set `real = TRUE` to return `Re(z)`, warning if the imaginary
#' residue exceeds `tol` (the real part is still returned).
#'
#' `expr` must pass [is_eml_expr()]: it may contain only `eml(l, r)`
#' calls, variable names, and single numeric/complex literals. A unary
#' minus is accepted only on a literal (`-1`). `eml(-x, 1)` is an error,
#' because `-x` is base-R negation, not an EML node. For an exact value,
#' bind the negated value as a new variable:
#' `eml_eval(quote(eml(neg_x, 1)), list(neg_x = -x))`. To keep the tree
#' pure EML in `x`, write the negation with [tree_minus()] instead:
#' `eml_node(tree_minus("x"), 1)`. [tree_minus()] is the catalog
#' construction `0 - log(exp(x))`, which equals `-x` only where
#' `log(exp(x)) = x`. A rejected `expr` raises an error that names the
#' first offending subexpression and, where one exists, a fix.
#' [compile_eml()], [eml_K()], [eml_depth()], [eml_rpn()] and
#' [eml_leafcount()] report violations in the same format. The four
#' inspectors never evaluate the tree, so for a unary minus they offer
#' only [tree_minus()], and only where it accepts the operand; otherwise
#' they name the operand's own problem. All of them, and the simplifiers,
#' reject an `expr` nested more than 1000 levels deep.
#'
#' @param expr an EML expression.
#' @param vars named list of variable bindings, e.g. `list(x = 2)`.
#' @param real logical; if `TRUE`, return the real part with an
#'   imaginary-residue check.
#' @param tol numeric tolerance for the residue check, or `NA` to skip.
#' @return Complex (or numeric, if `real = TRUE`).
#' @examples
#' # exp(2)
#' eml_eval(quote(eml(x, 1)), list(x = 2), real = TRUE)
#'
#' # Vectorised: log evaluated at 30 points
#' xs <- seq(0.5, 5, length.out = 30)
#' lx <- eml_eval(quote(eml(1, eml(eml(1, x), 1))),
#'   list(x = xs),
#'   real = TRUE
#' )
#' max(abs(lx - log(xs)))
#' @seealso [compile_eml()] / [run_bytecode()] for the vectorised
#'   stack-machine evaluator with the same semantics.
#' @export
# put id:"ev_eval", label:"eml_eval (one-off)", node_type:"output", \
#   input:"ast.internal"
eml_eval <- function(expr, vars = list(), real = FALSE, tol = 1e-8) {
  if (!is.null(.eml_grammar_violation(expr, caller = "eml_eval"))) {
    .stop_not_eml("eml_eval", expr, eval_hint = TRUE)
  }
  if (!is.list(vars)) {
    stop("eml_eval: `vars` must be a (possibly empty) named list.")
  }
  if (length(vars) > 0L &&
    (is.null(names(vars)) || anyNA(names(vars)) ||
      !all(nzchar(names(vars))))) {
    stop("eml_eval: every entry of `vars` must be named.")
  }
  # Restrict the eval env: only the EML operator and the user-supplied
  # bindings are visible. parent = emptyenv() blocks resolution of any
  # base-R function (system, source, file, ...) that an adversarial
  # call head could otherwise reach.
  #
  # Unary +/- are injected because R parses source-level negative
  # literals (`-1`) as `call("-", 1)`, which the guard accepts as a
  # signed literal. `(` is not injected: parentheses are not part of the
  # grammar, so the guard rejects every `(` call, `-(1)` included.
  env <- list2env(c(
    list(
      eml = eml,
      `-` = `-`, `+` = `+`
    ),
    vars
  ), parent = emptyenv())
  z <- eval(expr, envir = env)
  # Always return complex from the default path (SPEC §2.2). A bare-leaf
  # expression like `expr = 2` evaluates to numeric otherwise, breaking
  # type-strict equivalence checks against the bytecode evaluator.
  if (!is.complex(z)) z <- as.complex(z)
  if (isTRUE(real)) {
    if (!is.na(tol) && any(abs(Im(z)) > tol, na.rm = TRUE)) {
      warning(sprintf(
        "eml_eval: max |Im| = %.3g exceeds tol %.3g",
        max(abs(Im(z)), na.rm = TRUE), tol
      ))
    }
    return(Re(z))
  }
  z
}
