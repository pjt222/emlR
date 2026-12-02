# =============================================================================
#  Type predicates for EML expressions.
# =============================================================================

#' Is the object an EML expression?
#'
#' TRUE for length-1 numeric/complex, names, and `eml` calls (including
#' nested ones). Returns FALSE for arbitrary calls — `quote(x + y)` is
#' not an EML expression.
#'
#' @param x object to test.
#' @return Logical scalar.
#' @examples
#' is_eml_expr(1)
#' is_eml_expr(quote(x))
#' is_eml_expr(quote(eml(1, x)))
#' is_eml_expr(quote(x + y)) # FALSE
#' @family eml_predicates
#' @export
is_eml_expr <- function(x) {
  if (is_eml_const(x)) {
    return(TRUE)
  }
  if (is_eml_var(x)) {
    return(TRUE)
  }
  if (is_eml_call(x)) {
    return(is_eml_expr(x[[2L]]) && is_eml_expr(x[[3L]]))
  }
  # Unary +/- on a numeric/complex literal: R's parser turns the source
  # literal `-1` into call("-", 1), so an `eml(...)` argument written as
  # `-1` arrives as a call, not a bare numeric. Accept it only when the
  # operand is a literal -- the documented case -- because such a node
  # denotes the constant -1. Unary +/- on a name or sub-call (`-x`,
  # `-eml(...)`) is not part of the EML grammar, so it is rejected here;
  # this keeps is_eml_expr in agreement with the inspectors (eml_K,
  # eml_depth, eml_rpn) and the compiler, which fold the signed literal
  # back to its constant via .fold_signed_literal().
  if (.is_signed_literal(x)) {
    return(TRUE)
  }
  FALSE
}

# A unary +/- applied to a single numeric/complex literal -- the parse of
# a source token like `-1` as call("-", 1). Denotes a constant and is
# treated as one throughout (predicate, inspectors, compiler).
.is_signed_literal <- function(x) {
  is.call(x) && length(x) == 2L && is.name(x[[1L]]) &&
    as.character(x[[1L]]) %in% c("-", "+") &&
    is_eml_const(x[[2L]])
}

# Fold a signed literal to its numeric/complex value; pass anything else
# through unchanged. Lets the inspectors and compiler treat `-1` exactly
# as the constant -1 instead of crashing on the parser's call("-", 1).
.fold_signed_literal <- function(x) {
  if (.is_signed_literal(x)) eval(x) else x
}

# -----------------------------------------------------------------------------
#  Grammar diagnostics. is_eml_expr() stays the gate: a cheap yes/no on
#  the hot path. These helpers run only once an input has already been
#  rejected, to say *where* and *why* it left the grammar instead of a
#  bare "not an EML expression". They never evaluate the offending node
#  (it may be adversarial, see the eml_eval() security note); they only
#  deparse it.
# -----------------------------------------------------------------------------

# First node, pre-order and left to right, that breaks the EML grammar:
# NULL when `x` is a valid EML expression, otherwise list(node, reason).
# The acceptance cases mirror is_eml_expr() exactly (a test pins the two
# together), and the left-first order matches the inspectors' recursion,
# so every entry point names the same node for the same input.
.eml_grammar_violation <- function(x) {
  if (is_eml_const(x) || is_eml_var(x) || .is_signed_literal(x)) {
    return(NULL)
  }
  if (is_eml_call(x)) {
    left_violation <- .eml_grammar_violation(x[[2L]])
    if (!is.null(left_violation)) {
      return(left_violation)
    }
    return(.eml_grammar_violation(x[[3L]]))
  }
  list(node = x, reason = .eml_violation_reason(x))
}

# Why a single node is outside the grammar, phrased as a fix where one
# exists. Message text stays ASCII for R CMD check.
.eml_violation_reason <- function(x) {
  if (is.call(x)) {
    return(.eml_call_violation_reason(x))
  }
  if (is.numeric(x) || is.complex(x)) {
    return(sprintf(
      "A literal must be a single number; this one has length %d.",
      length(x)
    ))
  }
  if (is.character(x) && length(x) == 1L) {
    return(sprintf(
      "A character string is not a variable; use eml_var(%s) instead.",
      .deparse_short(x)
    ))
  }
  sprintf(
    "An object of class %s cannot appear in an EML expression.",
    paste(class(x), collapse = "/")
  )
}

.eml_call_violation_reason <- function(x) {
  call_head <- x[[1L]]
  n_args <- length(x) - 1L
  if (!is.name(call_head)) {
    # `emlR::eml(x, 1)` is the realistic case: R would evaluate it, but
    # the grammar (and the bytecode compiler) key on the bare symbol.
    if (is.call(call_head) && length(call_head) == 3L &&
      identical(call_head[[1L]], as.name("::")) &&
      identical(call_head[[3L]], as.name("eml"))) {
      return(paste0(
        "EML nodes are matched by the bare symbol `eml`; ",
        "drop the namespace prefix and write eml(...)."
      ))
    }
    return(sprintf(
      paste0(
        "The call head `%s` is not a function name; only eml(l, r) ",
        "calls are part of the EML grammar."
      ),
      .deparse_short(call_head)
    ))
  }
  head_name <- as.character(call_head)
  if (identical(head_name, "eml")) {
    return(sprintf(
      "eml() takes exactly 2 arguments; this call has %d.", n_args
    ))
  }
  if (head_name %in% c("-", "+") && n_args == 1L) {
    return(.eml_unary_violation_reason(head_name, x[[2L]]))
  }
  if (identical(head_name, "(")) {
    return("Parentheses are not part of the EML grammar; drop them.")
  }
  sprintf(
    paste0(
      "Calls to `%s` are not part of the EML grammar, which admits only ",
      "eml(l, r) calls, variable names and single numeric/complex ",
      "literals. eml_catalog() lists EML constructions of the arithmetic ",
      "operators and the elementary functions."
    ),
    head_name
  )
}

# Unary +/- reaches here only on a non-literal operand (a signed literal
# is valid and never diagnosed).
.eml_unary_violation_reason <- function(sign_name, operand) {
  if (identical(sign_name, "+")) {
    return(paste0(
      "Unary `+` is accepted only on a numeric literal such as `+1`; ",
      "drop the `+`."
    ))
  }
  message_text <- paste0(
    "Unary `-` is accepted only on a numeric literal such as `-1`; ",
    "on anything else it is base-R negation, not an EML node."
  )
  # Splice the operand into a copy-pasteable fix only when the operand is
  # itself valid EML; otherwise the suggested fix would be rejected too.
  if (is_eml_expr(operand)) {
    return(sprintf(
      "%s Write the negation as tree_minus(quote(%s)).",
      message_text, .deparse_short(operand)
    ))
  }
  paste(message_text, "Build negation inside the grammar with tree_minus().")
}

# One-line deparse for messages. nlines bounds the work, so a stray
# function or data frame passed as `expr` cannot flood the error.
.deparse_short <- function(x, max_chars = 60L) {
  text_lines <- deparse(x, width.cutoff = 60L, nlines = 2L)
  text <- text_lines[[1L]]
  if (length(text_lines) > 1L || nchar(text) > max_chars) {
    text <- paste0(substr(text, 1L, max_chars), " ...")
  }
  text
}

# Raise the "not an EML expression" error for `caller`, naming the first
# offending subexpression and how to fix it. `eval_hint` adds the pointer
# to base::eval() when the whole input is some other R call (eml_eval
# only: there the user may have meant plain evaluation). It is withheld
# for a malformed eml() or a parenthesised input, whose intent is EML.
.stop_not_eml <- function(caller, expr, eval_hint = FALSE) {
  violation <- .eml_grammar_violation(expr)
  if (is.null(violation)) {
    stop(
      caller, ": internal error: rejected a valid EML expression.",
      call. = FALSE
    )
  }
  message_lines <- c(
    sprintf("%s: `expr` is not an EML expression.", caller),
    paste("Offending subexpression:", .deparse_short(violation$node)),
    violation$reason
  )
  if (eval_hint && is.call(expr) && identical(violation$node, expr) &&
    is.name(expr[[1L]]) && !as.character(expr[[1L]]) %in% c("eml", "(")) {
    message_lines <- c(
      message_lines,
      paste0(
        "If `expr` is an ordinary R call you trust, evaluate it with ",
        "eval(expr, vars) instead."
      )
    )
  }
  stop(paste(message_lines, collapse = "\n"), call. = FALSE)
}

#' Is the object an `eml(l, r)` call?
#'
#' Strict syntactic check: `is.call(x)` and the head is the symbol `eml`
#' and the call has exactly two arguments. Does not recurse into the
#' children.
#'
#' @param x object to test.
#' @return Logical scalar.
#' @examples
#' is_eml_call(quote(eml(1, x)))
#' is_eml_call(quote(eml(1, x + y))) # TRUE structurally; children not checked
#' is_eml_call(quote(x + y)) # FALSE
#' @family eml_predicates
#' @export
is_eml_call <- function(x) {
  is.call(x) &&
    length(x) == 3L &&
    identical(x[[1L]], as.name("eml"))
}

#' Is the object an EML constant literal?
#' @param x object to test.
#' @return Logical scalar.
#' @examples
#' is_eml_const(1) # TRUE
#' is_eml_const(0 + 1i) # TRUE
#' is_eml_const(c(1, 2)) # FALSE — length-2 vector
#' is_eml_const(quote(x)) # FALSE — name
#' @family eml_predicates
#' @export
is_eml_const <- function(x) {
  (is.numeric(x) || is.complex(x)) && length(x) == 1L
}

#' Is the object an EML variable reference (a `name`)?
#' @param x object to test.
#' @return Logical scalar.
#' @examples
#' is_eml_var(quote(x)) # TRUE
#' is_eml_var(1) # FALSE — numeric
#' is_eml_var(quote(eml(1, x))) # FALSE — call
#' @family eml_predicates
#' @export
is_eml_var <- function(x) {
  is.name(x)
}

# Safe-heads predicate used by the simplifier entry guards. Permits
# re-application of simplifier output (which contains exp/log/sqrt
# and arithmetic operators) but rejects arbitrary R calls — most
# importantly, side-effecting ones such as `system`, `source`, or
# `do.call`. This is the primary defence against SPEC-§2.1
# adversarial input flowing into `.fold_constants` or `eval()`.
.SAFE_SIMPLIFIER_HEADS <- c(
  "eml", "exp", "log", "sqrt", "sin", "cos",
  "+", "-", "*", "/", "^", "("
)

.tree_uses_only_safe_heads <- function(x) {
  if (is.atomic(x) && length(x) == 1L) {
    return(TRUE)
  }
  if (is.name(x)) {
    return(TRUE)
  }
  if (is.call(x)) {
    head_name <- tryCatch(as.character(x[[1L]]),
      error = function(e) ""
    )
    if (length(head_name) != 1L ||
      !head_name %in% .SAFE_SIMPLIFIER_HEADS) {
      return(FALSE)
    }
    for (i in seq_len(length(x) - 1L) + 1L) {
      if (!.tree_uses_only_safe_heads(x[[i]])) {
        return(FALSE)
      }
    }
    return(TRUE)
  }
  FALSE
}
