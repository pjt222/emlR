# =============================================================================
#  Type predicates for EML expressions.
# =============================================================================

#' Is the object an EML expression?
#'
#' TRUE for length-1 numeric/complex, names, and `eml` calls (including
#' nested ones). Returns FALSE for arbitrary calls — `quote(x + y)` is
#' not an EML expression.
#'
#' A unary `-` or `+` is accepted only on a numeric/complex literal,
#' because R parses the source literal `-1` as `call("-", 1)`. On a name
#' or a call (`-x`, `-eml(1, x)`) it is base-R negation, not an EML node,
#' so the result is FALSE. An `eml()` node needs exactly two positional
#' arguments: `eml(x, )` and named forms such as `eml(y = 2, x = 0)` are
#' FALSE. Were they accepted, [eml_eval()] would match the names against
#' `eml(x, y)` while [compile_eml()] would ignore them, so a named node
#' could evaluate differently in the two, or not at all. Functions that
#' require an EML expression ([eml_eval()], [compile_eml()], [eml_K()]
#' and the other inspectors)
#' report a rejected input by naming its first offending subexpression.
#'
#' @param x object to test.
#' @return Logical scalar.
#' @examples
#' is_eml_expr(1)
#' is_eml_expr(quote(x))
#' is_eml_expr(quote(eml(1, x)))
#' is_eml_expr(quote(eml(-1, x))) # TRUE: signed literal
#' is_eml_expr(quote(eml(-x, 1))) # FALSE: base-R negation
#' is_eml_expr(quote(x + y)) # FALSE
#' @family eml_predicates
#' @export
is_eml_expr <- function(x) {
  # The same walker defines this answer and the error path's diagnosis,
  # so the yes/no answer and the reported offending node cannot drift.
  is.null(.eml_grammar_violation(x))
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
#  The grammar walker and its diagnostics. .eml_grammar_violation()
#  defines is_eml_expr(), and .stop_not_eml() reuses it to say *where*
#  and *why* an input left the grammar instead of a bare "not an EML
#  expression". The inspectors and the compiler keep their own recursion
#  but share its node predicate (.is_eml_node()) and the signed-literal
#  fold, and send any node they cannot classify to .stop_not_eml(). The
#  reason text is built only on the error path. Nothing here evaluates
#  the offending node (it may be adversarial, see the eml_eval() security
#  note). It is deparsed, and text is parsed with str2lang(), which only
#  parses: a string node's own text, the exact route's code (then
#  compared with the node, folding +/- of plain literal numbers, never of
#  a name, a call or a classed number) and the tree_minus() fix (then
#  checked with is_eml_expr()).
# -----------------------------------------------------------------------------

# First node, pre-order and left to right, that breaks the EML grammar:
# NULL when `x` is a valid EML expression, otherwise list(node = <node>).
# The wrapping list keeps an offending NULL distinct from "no violation".
# The left-first order matches the inspectors' recursion, so every entry
# point names the same node for the same input.
# With a `caller`, the walk also enforces .MAX_TREE_DEPTH in its name.
.eml_grammar_violation <- function(x, caller = NULL, level = 1L) {
  if (is_eml_const(x) || is_eml_var(x)) {
    return(NULL)
  }
  if (.is_eml_node(x)) {
    if (!is.null(caller) && level > .MAX_TREE_DEPTH) {
      .stop_too_deep(caller)
    }
    left_violation <- .eml_grammar_violation(x[[2L]], caller, level + 1L)
    if (!is.null(left_violation)) {
      return(left_violation)
    }
    return(.eml_grammar_violation(x[[3L]], caller, level + 1L))
  }
  # Unary +/- on a numeric/complex literal: R's parser turns the source
  # literal `-1` into call("-", 1), so an `eml(...)` argument written as
  # `-1` arrives as a call, not a bare numeric. Accept it only when the
  # operand is a literal, because such a node denotes the constant -1.
  # Unary +/- on a name or sub-call (`-x`, `-eml(...)`) is base-R
  # negation, not part of the EML grammar. The inspectors and the
  # compiler fold the accepted case back to its constant via
  # .fold_signed_literal().
  if (.is_signed_literal(x)) {
    return(NULL)
  }
  list(node = x)
}

# A well-formed EML node: an eml() call with exactly two positional,
# non-missing arguments. Stricter than the exported is_eml_call(), which
# checks only the head and the count. Named arguments are rejected
# because eval() (eml_eval, and the constant folder) matches them
# against eml's formals (x, y), while the bytecode compiler and the
# inspectors ignore them and take arguments by position. Measured before
# this rule: eml(y = 2, x = 0) gave exp(0) - log(2) from eval but
# exp(2) - log(0) = Inf from bytecode; eml(l = 0, r = 2), in the
# package's own eml(l, r) notation, failed in eval with "unused
# arguments"; eml(x = 0, y = 2) happened to agree. Names are therefore
# not part of the grammar at all, rather than allowed when harmless.
# A missing argument, eml(x, ), is an empty symbol that is.name()
# accepts but no evaluator can use. The empty symbol is tested in
# place: binding it to a local variable makes R signal "argument is
# missing" on first use.
.is_eml_node <- function(x) {
  # Ordered for the common case, since every node of every gated tree
  # passes through here: NULL names short-circuit the name check, and
  # identical() runs only on a symbol, the one kind of child that can be
  # the empty symbol.
  is_eml_call(x) &&
    # names(x)[1] tags the head slot (only names<- or structure() can
    # set it); it does not name an argument, so only [-1] counts.
    (is.null(names(x)) || !any(nzchar(names(x)[-1L]))) &&
    !(is.name(x[[2L]]) && identical(x[[2L]], quote(expr = ))) &&
    !(is.name(x[[3L]]) && identical(x[[3L]], quote(expr = )))
}

# Why a single node is outside the grammar, phrased as a fix where one
# exists. Message text stays ASCII for R CMD check. `evaluates` is FALSE
# for the inspectors, which never evaluate the tree, so a fix that
# routes a value through `vars` would mean nothing to them.
.eml_violation_reason <- function(x, evaluates = TRUE) {
  if (is.call(x)) {
    return(.eml_call_violation_reason(x, evaluates))
  }
  if (is.expression(x)) {
    # parse(text = ...) returns an expression vector, the most common way
    # to build a tree from text; the tree is its element. Only a
    # length-1 vector has an obvious element to point to.
    if (length(x) == 1L) {
      return(paste0(
        "An expression vector is a container, not a call; ",
        "pass its element instead, e.g. expr[[1]]."
      ))
    }
    return(sprintf(
      paste0(
        "An expression vector of length %d is a container, not a call; ",
        "an EML expression is a single tree."
      ),
      length(x)
    ))
  }
  if (is.numeric(x) || is.complex(x)) {
    return(sprintf(
      "A literal must be a single number; this one has length %d.",
      length(x)
    ))
  }
  if (is.character(x) && length(x) == 1L) {
    return(.eml_string_violation_reason(x))
  }
  # The class attribute is user data: shown through the same bounded,
  # escaped label as a call head, so "a\nb" cannot break the format.
  sprintf(
    "An object of class %s cannot appear in an EML expression.",
    .display_label(paste(class(x), collapse = "/"))
  )
}

# A string is text, not a tree. Text that parses to a call was most
# likely meant to be parsed; a plain name, to become a variable.
# str2lang() only parses; nothing is evaluated.
.eml_string_violation_reason <- function(text) {
  # A missing string has no name or code to recover, and eml_var() rejects
  # it, so neither fix below applies.
  if (is.na(text)) {
    return(paste0(
      "NA_character_ is a missing string; it holds neither a variable name ",
      "nor R code."
    ))
  }
  parsed <- tryCatch(str2lang(text), error = function(e) NULL)
  if (is.call(parsed)) {
    text_code <- .deparse_for_hint(text)
    fix_text <- if (is.null(text_code)) {
      "str2lang()"
    } else {
      sprintf("str2lang(%s)", text_code)
    }
    return(sprintf(
      "A character string is text, not a call; parse it with %s.", fix_text
    ))
  }
  if (is.name(parsed)) {
    name_code <- .deparse_for_hint(as.character(parsed))
    if (!is.null(name_code)) {
      return(sprintf(
        "A character string is not a variable; use eml_var(%s) instead.",
        name_code
      ))
    }
  }
  paste0(
    "A character string is not an EML expression; use eml_var() for a ",
    "variable name or str2lang() for R code."
  )
}

.eml_call_violation_reason <- function(x, evaluates = TRUE) {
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
    # The deparse may hold backticks of its own (`a b`(1)), and writes a
    # backtick inside a name as \` (`a\`b`(1)). Escape as .display_label()
    # does for a name head, backslashes first and then backticks, so the
    # label's backticks stay balanced and every escape reads one way. The
    # cut in .deparse_short() comes first, so it splits no escape made here.
    head_text <- gsub("\\", "\\\\", .deparse_short(call_head), fixed = TRUE)
    return(sprintf(
      paste0(
        "The call head `%s` is not a function name; only eml(l, r) ",
        "calls are part of the EML grammar."
      ),
      gsub("`", "\\`", head_text, fixed = TRUE)
    ))
  }
  head_name <- as.character(call_head)
  if (identical(head_name, "eml")) {
    return(.eml_malformed_node_reason(x, n_args))
  }
  if (head_name %in% c("-", "+") && n_args == 1L) {
    # call("-", quote(expr = )): the empty symbol is tested in place, as
    # in .is_eml_node(); passed on as `operand`, it would raise "argument
    # is missing" at its first use.
    if (identical(x[[2L]], quote(expr = ))) {
      return(sprintf("Unary `%s` is missing its operand.", head_name))
    }
    return(.eml_unary_violation_reason(head_name, x[[2L]], evaluates))
  }
  if (identical(head_name, "(")) {
    return("Parentheses are not part of the EML grammar; drop them.")
  }
  head_name <- .valid_text(head_name)
  head_label <- .display_label(head_name)
  grammar_text <- sprintf(
    paste0(
      "Calls to %s are not part of the EML grammar, which admits only ",
      "eml(l, r) calls, variable names and single numeric/complex literals."
    ),
    head_label
  )
  constructor_name <- .eml_constructor_for(head_name, n_args)
  if (!is.null(constructor_name)) {
    return(sprintf(
      paste0(
        "%s %s() builds the catalog's EML construction of %s; ",
        "eml_catalog() lists the others."
      ),
      grammar_text, constructor_name, head_label
    ))
  }
  paste(
    grammar_text,
    paste0(
      "eml_catalog() lists EML constructions of the arithmetic operators ",
      "and the elementary functions."
    )
  )
}

# An eml() call that .is_eml_node() rejected: wrong count, a missing
# argument, or a named one (see .is_eml_node() for why names matter).
.eml_malformed_node_reason <- function(x, n_args) {
  if (n_args != 2L) {
    return(sprintf(
      "eml() takes exactly 2 arguments; this call has %d.", n_args
    ))
  }
  if (identical(x[[2L]], quote(expr = )) ||
    identical(x[[3L]], quote(expr = ))) {
    return("eml() is missing an argument; both l and r are required.")
  }
  paste0(
    "eml() arguments must be positional, as in eml(l, r). Were names ",
    "accepted, eml_eval() would match them against eml(x, y) while ",
    "compile_eml() would ignore them, so a named node could evaluate ",
    "differently in the two, or not at all."
  )
}

# The tree_* constructor for a base-R head, keyed on name *and* argument
# count: log(x, base) and unary `-` have no single-call counterpart and
# must not map. A test checks every entry resolves to an existing
# function of the stated arity.
.EML_CONSTRUCTORS <- list(
  unary = c(
    exp = "tree_exp", log = "tree_ln", sqrt = "tree_sqrt",
    sin = "tree_sin", cos = "tree_cos"
  ),
  binary = c(
    `+` = "tree_add", `-` = "tree_sub", `*` = "tree_mul",
    `/` = "tree_div", `^` = "tree_pow"
  )
)

.eml_constructor_for <- function(head_name, n_args) {
  constructor_table <- if (n_args == 1L) {
    .EML_CONSTRUCTORS$unary
  } else if (n_args == 2L) {
    .EML_CONSTRUCTORS$binary
  }
  if (is.null(constructor_table) ||
    !head_name %in% names(constructor_table)) {
    return(NULL)
  }
  constructor_table[[head_name]]
}

# Unary +/- reaches here only on a non-literal operand (a signed literal
# is valid and never diagnosed).
.eml_unary_violation_reason <- function(sign_name, operand,
                                        evaluates = TRUE) {
  # A sign on a literal reached through any mix of parentheses and
  # further signs, as in -(1), -(-1), --1, ---1 or -(-(1)), denotes a
  # constant: the fix is one signed literal, not a new variable or
  # tree_minus(). Only literals are caught here; -(x + 1) stays a
  # negation.
  literal_operand <- operand
  saw_parentheses <- FALSE
  nearest_sign <- sign_name
  # The loop stops before an empty symbol, as in -(<missing>) built with
  # call("(", quote(expr = )): bound to a variable, it would raise
  # "argument is missing".
  while (is.call(literal_operand) && length(literal_operand) == 2L &&
    (identical(literal_operand[[1L]], as.name("(")) ||
      identical(literal_operand[[1L]], as.name("-")) ||
      identical(literal_operand[[1L]], as.name("+"))) &&
    !identical(literal_operand[[2L]], quote(expr = ))) {
    if (identical(literal_operand[[1L]], as.name("("))) {
      saw_parentheses <- TRUE
    } else {
      nearest_sign <- as.character(literal_operand[[1L]])
    }
    literal_operand <- literal_operand[[2L]]
  }
  # Stopped there: the sign nearest the empty symbol has no operand, so
  # neither fix below has anything to bind or wrap. In -(-<missing>) that
  # is the inner sign, in -(+(<missing>)) the `+`. Only these three heads
  # count: -f(a = ), typed as source, is a negation like any other.
  if (is.call(literal_operand) && length(literal_operand) == 2L &&
    (identical(literal_operand[[1L]], as.name("(")) ||
      identical(literal_operand[[1L]], as.name("-")) ||
      identical(literal_operand[[1L]], as.name("+"))) &&
    identical(literal_operand[[2L]], quote(expr = ))) {
    if (!identical(literal_operand[[1L]], as.name("("))) {
      nearest_sign <- as.character(literal_operand[[1L]])
    }
    return(sprintf("Unary `%s` is missing its operand.", nearest_sign))
  }
  if (is_eml_const(literal_operand)) {
    if (saw_parentheses) {
      return(paste0(
        "Parentheses are not part of the EML grammar, even around a ",
        "literal; fold the signs into one signed literal, e.g. -1 for ",
        "-(1) and 1 for -(-1)."
      ))
    }
    return(paste0(
      "A literal takes one sign at most; fold the signs into one signed ",
      "literal, e.g. 1 for --1 and -1 for -+1."
    ))
  }
  if (identical(sign_name, "+")) {
    return(paste0(
      "Unary `+` is accepted only on a numeric literal such as `+1`; ",
      "drop the `+`."
    ))
  }
  # The exact route quotes the negation as written, so the code it says to
  # replace is the code on the offending line: -(-x) stays -(-x), not the
  # --x a deparse of the stripped operand gives.
  negation_node <- call("-", operand)
  # Parentheses only group: -(x) negates x, so the variable name and the
  # tree_minus() fix below name x and can offer tree_minus(quote(x)).
  # These parentheses are a prefix of the chain the literal loop walked,
  # so an empty symbol inside them has already returned above.
  while (is.call(operand) && length(operand) == 2L &&
    identical(operand[[1L]], as.name("("))) {
    operand <- operand[[2L]]
  }
  message_text <- paste0(
    "Unary `-` is accepted only on a numeric literal such as `-1`; ",
    "on anything else it is base-R negation, not an EML node."
  )
  # The two fixes take different operands. The exact route binds the
  # negation through `vars`, so it needs a value R's unary minus takes: a
  # name or call (whose value is not known here) or a plain numeric,
  # complex or logical vector; -"a" and -NULL fail in R itself. The
  # inspectors never evaluate, so a route through `vars` means nothing to
  # them. tree_minus() goes through as_eml_expr(), which takes a name, a
  # call, a single number or a single non-empty, non-NA string ("a" names
  # the variable a). It is asked directly, so the two cannot drift apart.
  has_exact_route <- evaluates && (is.name(operand) || is.call(operand) ||
    ((is.numeric(operand) || is.complex(operand) || is.logical(operand)) &&
      !is.object(operand)))
  has_tree_minus <- tryCatch(
    {
      as_eml_expr(operand)
      TRUE
    },
    error = function(e) FALSE
  )
  # Where neither applies (NULL, a list, a function, an empty or NA
  # string), the operand cannot appear in a tree at all; say that instead.
  if (!has_exact_route && !has_tree_minus) {
    return(paste(message_text, .eml_violation_reason(operand, evaluates)))
  }
  if (!has_tree_minus) {
    return(paste(message_text, .exact_route_text(negation_node, operand)))
  }
  # tree_minus() is the catalog's 0 - log(exp(x)), not exact negation, so
  # recommending it first, or without its domain, would trade an error
  # for a silently wrong value (measured: tree_minus(1e-20) = 0,
  # tree_minus(710) = -Inf, tree_minus(4i) = 2.283i). Always say where it
  # holds.
  caveat_text <- paste0(
    "tree_minus() is the catalog construction 0 - log(exp(x)), so it ",
    "equals -x only where log(exp(x)) = x: it loses precision for tiny ",
    "|x|, fails for large |x| (exp() over- or underflows), and wraps ",
    "Im(x) into (-pi, pi]."
  )
  fix_text <- .tree_minus_fix(operand)
  if (!has_exact_route) {
    # Two callers reach this. The inspectors measure a pure-EML tree in
    # the input's own variables; eml(-x, 1) has no such measure, and only
    # a construction such as tree_minus() gives it one (eml_K of
    # eml_node(tree_minus("x"), 1) is 19). Binding neg_x instead gives a
    # tree in another variable (eml_K of eml(neg_x, 1) is 3). The
    # evaluators come here for an operand R's unary minus rejects, such
    # as the string in -"a", which tree_minus("a") still takes.
    tree_text <- if (is.null(fix_text)) {
      "Build the negation inside the grammar with tree_minus()."
    } else {
      sprintf("Write the negation inside the grammar as %s.", fix_text)
    }
    return(paste(message_text, tree_text, caveat_text))
  }
  # The evaluators lead with the exact route; tree_minus() comes second,
  # for a tree that must stay pure EML in the original operand.
  tree_text <- if (is.null(fix_text)) {
    "To keep the tree pure EML instead, build the negation with tree_minus()."
  } else {
    sprintf("To keep the tree pure EML instead, write %s.", fix_text)
  }
  paste(
    message_text, .exact_route_text(negation_node, operand), tree_text,
    caveat_text
  )
}

# The exact alternative to a negation, phrased with the user's own code:
# bind `negation_node`, the negation as written, as a new variable
# through `vars` (eml_eval() and run_bytecode() both take it). The
# variable is named after `operand`, the negated value without its
# parentheses, when that is a plain symbol, else neg_value. Without a
# short one-line deparse, the advice is given without code.
.exact_route_text <- function(negation_node, operand) {
  negation_text <- .deparse_for_hint(negation_node)
  # deparse() does not always give back the tree it was handed. It writes
  # some characters in a backticked name as \uXXXX, which the parser
  # rejects ("\uxxxx sequences not supported inside backticks"; U+2028
  # does this). It also writes the number -1 inside `^` without
  # parentheses, so -((-1)^2) built with that number reads -(-1^2), which
  # parses but is 1, not -1. Code is offered only when it parses back to
  # the same negation, up to the grouping that deparse() rewrites.
  # num.eq = FALSE tells -0 from 0: deparse() writes the number -0 as 0,
  # and the sign shows, e.g. eml(1, -0) is Inf-3.14i, eml(1, 0) Inf+0i.
  # The same holds for either part of a complex number: the number
  # complex(real = 1, imaginary = -0) deparses as 1+0i, and log() of
  # its negation is 0+3.14i, of -(1+0i) 0-3.14i.
  if (!is.null(negation_text)) {
    parsed_negation <- tryCatch(
      str2lang(negation_text),
      error = function(e) NULL
    )
    if (is.null(parsed_negation) || !identical(
      .without_grouping(parsed_negation), .without_grouping(negation_node),
      num.eq = FALSE
    )) {
      negation_text <- NULL
    }
  }
  if (is.null(negation_text)) {
    return(paste0(
      "For an exact value, replace the negation with a new variable ",
      "bound to its value through vars."
    ))
  }
  variable_name <- "neg_value"
  if (is.name(operand)) {
    candidate_name <- paste0("neg_", .valid_text(as.character(operand)))
    if (identical(make.names(candidate_name), candidate_name)) {
      variable_name <- candidate_name
    }
  }
  sprintf(
    paste0(
      "For an exact value, bind %s as a new variable and use it in place ",
      "of %s, e.g. vars = list(%s = %s)."
    ),
    negation_text, negation_text, variable_name, negation_text
  )
}

# `x` with each `(` node replaced by its content and each unary or binary
# +/- whose operands are all numeric/complex literals folded to its value.
# These undo the rewrites that keep the value: deparse() adds
# parentheses, writes a negative number as -n, and writes a complex
# number as re+imi. Any other difference counts as another meaning, and
# the code is withheld. Inside quoted code a `(` is data, not grouping,
# so there dropping it can hide a change: built without one,
# -length(quote((a + b) * c)[[2L]]) gets code worth -2, not -3. Such
# input is contrived and accepted. Only plain literals are folded; no
# name, call or classed object is ever evaluated. Called only on code
# whose deparse fits on one short line, so the recursion is shallow.
.without_grouping <- function(x) {
  if (!is.call(x)) {
    return(x)
  }
  # Children are read in place, x[[i]], never bound to a variable: the
  # empty symbol of a missing argument signals "argument is missing" once
  # bound (see .is_eml_node()). list() keeps a NULL child in its slot.
  for (i in seq_along(x)) {
    if (!identical(x[[i]], quote(expr = ))) {
      x[i] <- list(.without_grouping(x[[i]]))
    }
  }
  n_operands <- length(x) - 1L
  if (identical(x[[1L]], as.name("(")) && n_operands == 1L &&
    !identical(x[[2L]], quote(expr = ))) {
    return(x[[2L]])
  }
  is_minus <- identical(x[[1L]], as.name("-"))
  if (!(is_minus || identical(x[[1L]], as.name("+"))) ||
    !n_operands %in% 1:2) {
    return(x)
  }
  # Plain literals only: a classed number (as.roman(5)) would dispatch its
  # Ops method from the error path.
  for (i in seq_len(n_operands) + 1L) {
    if (!(is.numeric(x[[i]]) || is.complex(x[[i]])) ||
      length(x[[i]]) != 1L || is.object(x[[i]])) {
      return(x)
    }
  }
  # Integer overflow (2147483647L + 1L) warns. A fold that warns or fails
  # is left undone; both sides are left alike, so the comparison still
  # decides, and no warning reaches the user beside the error.
  tryCatch(
    if (n_operands == 1L) {
      if (is_minus) -x[[2L]] else x[[2L]]
    } else if (is_minus) {
      x[[2L]] - x[[3L]]
    } else {
      x[[2L]] + x[[3L]]
    },
    warning = function(w) x,
    error = function(e) x
  )
}

# A copy-pasteable `tree_minus(quote(<operand>))`, or NULL when none can
# be offered: the operand is not valid EML (the fix would be rejected
# too), its deparse does not fit one short line (truncating it would
# break the code), or the text does not parse back to a valid tree. The
# gate stops at the `-` without descending, so this is the first walk of
# the operand; one too deep for the walker overflows the stack (depth
# 6000 does), and that counts as no fix rather than leaking the error.
# .stop_not_eml() rejects such an operand before it gets here; the
# tryCatch() is a second line of defence.
.tree_minus_fix <- function(operand) {
  operand_is_eml <- tryCatch(is_eml_expr(operand), error = function(e) FALSE)
  if (!operand_is_eml) {
    return(NULL)
  }
  operand_text <- .deparse_for_hint(operand)
  if (is.null(operand_text)) {
    return(NULL)
  }
  fix_text <- sprintf("tree_minus(quote(%s))", operand_text)
  parsed_fix <- tryCatch(str2lang(fix_text), error = function(e) NULL)
  if (is.null(parsed_fix) || !is_eml_expr(parsed_fix[[2L]][[2L]])) {
    return(NULL)
  }
  fix_text
}

# Deparse `x` as R code to splice into a suggested fix, or NULL when the
# whole of it does not fit on one line of `max_chars`. Never truncates:
# a cut-off fragment of code is worse than no fix. backtick = TRUE keeps
# non-syntactic names (`my var`) parseable; deparse() drops the
# backticks on a bare symbol otherwise. Code holding a Unicode format
# character is never spliced: raw, it can reorder or hide the code
# around it, and escaped as <U+XXXX>, it would name another symbol.
.deparse_for_hint <- function(x, max_chars = 60L) {
  text_lines <- .deparse_or_null(x)
  if (length(text_lines) != 1L || nchar(text_lines) > max_chars ||
    grepl("\\p{Cf}", enc2utf8(text_lines), perl = TRUE)) {
    return(NULL)
  }
  text_lines
}

# deparse() for the error path, or NULL where it throws. A symbol whose
# name holds bytes invalid in the session encoding (as.name("caf\xe9")
# in a UTF-8 locale) makes deparse() fail with "invalid multibyte
# string"; the error path must still raise its own message.
.deparse_or_null <- function(x) {
  tryCatch(
    deparse(x, width.cutoff = 60L, nlines = 2L, backtick = TRUE),
    error = function(e) NULL
  )
}

# `text` itself where it is valid in the session encoding; otherwise a
# copy with each invalid byte shown as <xx>, so nchar() and substr() can
# work on it.
.valid_text <- function(text) {
  if (validEnc(text)) text else iconv(text, "", "ASCII", sub = "byte")
}

# Unicode format characters (\p{Cf}: U+202E right-to-left override,
# U+200B zero-width space, ...) among `shown_chars`, one character each,
# replaced by <U+XXXX>. encodeString() and deparse() escape control
# characters and line separators but leave these raw, and raw they can
# reorder or hide the text around them.
.escape_format_chars <- function(shown_chars) {
  is_format <- grepl("\\p{Cf}", shown_chars, perl = TRUE)
  shown_chars[is_format] <- sprintf(
    "<U+%04X>",
    vapply(shown_chars[is_format], utf8ToInt, integer(1L), USE.NAMES = FALSE)
  )
  shown_chars
}

# The first max_chars + 1 characters of `text`, one per element, in UTF-8
# for utf8ToInt(). Every character shows as at least one, so that is
# enough to tell whether the shown text must be cut.
.leading_chars <- function(text, max_chars) {
  strsplit(enc2utf8(substr(text, 1L, max_chars + 1L)), "", fixed = TRUE)[[1L]]
}

# `shown_chars` joined, keeping whole ones up to `max_chars` characters,
# so the bound holds however wide the escapes are and none is split.
# `cut` says whether any were dropped.
.join_within <- function(shown_chars, max_chars) {
  is_kept <- cumsum(nchar(shown_chars)) <= max_chars
  list(text = paste(shown_chars[is_kept], collapse = ""), cut = !all(is_kept))
}

# `text` shown inside backticks in a message, at most `max_chars`
# characters wide. Each character is escaped on its own: a newline must
# not break the message format; backticks, which encodeString() leaves
# alone, are escaped so the label's own backticks stay balanced; and
# format characters show as <U+XXXX>. The cut comes after escaping and
# keeps whole escapes ("\001" shows as four characters). The marker "..."
# goes inside the backticks.
.display_label <- function(text, max_chars = 60L) {
  shown_chars <- encodeString(.leading_chars(.valid_text(text), max_chars))
  shown_chars <- gsub("`", "\\`", shown_chars, fixed = TRUE)
  shown <- .join_within(.escape_format_chars(shown_chars), max_chars)
  label_text <- if (shown$cut) paste0(shown$text, "...") else shown$text
  paste0("`", label_text, "`")
}

# A copy of `x` with each symbol and argument tag re-encoded by
# .valid_text(), so that deparse() can show a node holding one with
# invalid encoding. Strings need no copy: deparse() escapes their invalid
# bytes itself. A missing argument (the empty symbol) is left alone.
.with_valid_names <- function(x) {
  if (is.name(x)) {
    return(as.name(.valid_text(as.character(x))))
  }
  if (is.call(x)) {
    if (!is.null(names(x))) {
      names(x) <- vapply(names(x), .valid_text, character(1L),
        USE.NAMES = FALSE
      )
    }
    for (i in seq_along(x)) {
      if (!identical(x[[i]], quote(expr = )) &&
        (is.name(x[[i]]) || is.call(x[[i]]))) {
        x[[i]] <- .with_valid_names(x[[i]])
      }
    }
  }
  x
}

# One-line deparse for messages. nlines bounds the output, so a stray
# function or data frame passed as `expr` cannot flood the error. It does
# not bound the work: deparse() still recurses through the whole node,
# and a node deep enough (depth 50000 with an 8 MB C stack, measured)
# aborts to top level with "segfault from C stack overflow", which
# tryCatch() cannot catch: Rscript halts with status 1, and an
# interactive session returns to the prompt. .stop_not_eml() therefore
# runs .check_tree_depth() on the node first.
# deparse() has already escaped control characters; format characters
# are escaped here, before the cut, so they count towards the bound.
.deparse_short <- function(x, max_chars = 60L) {
  text_lines <- .deparse_or_null(x)
  if (is.null(text_lines) && (is.call(x) || is.name(x))) {
    # deparse() throws on a symbol with invalid encoding anywhere in the
    # node; show that symbol's bytes as <xx> instead. The copy recurses,
    # so a deep enough node overflows the stack, and the placeholder below
    # stays the last resort. The copy is built here, before deparse():
    # passed as an argument, it would be evaluated lazily inside
    # .deparse_or_null()'s own tryCatch, and this guard would never run.
    readable_node <- tryCatch(.with_valid_names(x), error = function(e) NULL)
    if (!is.null(readable_node)) {
      text_lines <- .deparse_or_null(readable_node)
    }
  }
  if (is.null(text_lines)) {
    return("<cannot be deparsed: invalid character encoding>")
  }
  shown <- .join_within(
    .escape_format_chars(.leading_chars(text_lines[[1L]], max_chars)),
    max_chars
  )
  if (length(text_lines) > 1L || shown$cut) {
    return(paste0(shown$text, " ..."))
  }
  shown$text
}

# Raise the "not an EML expression" error for `caller`, naming the first
# offending subexpression and, where one exists, how to fix it.
# `eval_hint` adds the pointer to base::eval() when the whole input is
# some other R call (eml_eval only: there the user may have meant plain
# evaluation). A call whose head is a name other than `eml` is never
# descended into, so it is itself the offending node. The hint is
# withheld where the intent is EML: a malformed eml(), a parenthesised
# input, and unary +/- (whose message already gives the EML fix).
.stop_not_eml <- function(caller, expr, eval_hint = FALSE) {
  # Callers reach here only after the same walker rejected `expr` (via
  # is_eml_expr(), or an inspector's or the compiler's fall-through on a
  # node that is not a const, var, signed literal or well-formed eml()
  # node, which includes a malformed eml() such as eml(x, ) or a named
  # one), or, from the simplifiers, with a node .is_eml_node() rejected,
  # so `violation` is non-NULL.
  violation <- .eml_grammar_violation(expr)
  .check_tree_depth(caller, violation$node)
  message_lines <- c(
    sprintf("%s: `expr` is not an EML expression.", caller),
    paste("Offending subexpression:", .deparse_short(violation$node)),
    .eml_violation_reason(
      violation$node,
      evaluates = caller %in% c("eml_eval", "compile_eml")
    )
  )
  is_unary_sign <- is.call(expr) && length(expr) == 2L &&
    is.name(expr[[1L]]) && as.character(expr[[1L]]) %in% c("-", "+")
  if (eval_hint && is.call(expr) && is.name(expr[[1L]]) &&
    !as.character(expr[[1L]]) %in% c("eml", "(") && !is_unary_sign) {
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
#' Syntactic check: `is.call(x)` and the head is the symbol `eml` and the
#' call has exactly two arguments. Does not recurse into the children, and
#' does not check argument names or missing arguments. `eml(y = 2, x = 0)`
#' and `eml(x, )` are TRUE here but not valid EML nodes; use
#' [is_eml_expr()] for the full grammar.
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

# The walk also enforces .MAX_TREE_DEPTH, in the name of `caller`.
.tree_uses_only_safe_heads <- function(x, caller, level = 1L) {
  if (is.atomic(x) && length(x) == 1L) {
    return(TRUE)
  }
  if (is.name(x)) {
    return(TRUE)
  }
  if (is.call(x)) {
    # as.character() on a call deparses it, which aborts R on a deep head
    # such as f()()()..., and reads the head of exp()(x) as "exp".
    call_head <- x[[1L]]
    if (!is.name(call_head) && !is.character(call_head)) {
      return(FALSE)
    }
    # A string head with a deep attribute overflows even here.
    head_name <- tryCatch(as.character(call_head), error = function(e) "")
    if (length(head_name) != 1L ||
      !head_name %in% .SAFE_SIMPLIFIER_HEADS) {
      return(FALSE)
    }
    if (level > .MAX_TREE_DEPTH && !.is_signed_literal(x)) {
      .stop_too_deep(caller)
    }
    for (i in seq_len(length(x) - 1L) + 1L) {
      if (!.tree_uses_only_safe_heads(x[[i]], caller, level + 1L)) {
        return(FALSE)
      }
    }
    return(TRUE)
  }
  FALSE
}

# First malformed eml() node in a tree the simplifiers accept, or NULL.
# .eml_grammar_violation() cannot serve here: simplifier input may hold
# exp(), log() and arithmetic, and the walker would report those instead
# of the malformed node behind them. Run it after
# .tree_uses_only_safe_heads(). Outermost node first, then left to right,
# as in the walker.
.first_malformed_eml_node <- function(x) {
  if (!is.call(x)) {
    return(NULL)
  }
  if (identical(x[[1L]], as.name("eml")) && !.is_eml_node(x)) {
    return(x)
  }
  for (i in seq_len(length(x) - 1L) + 1L) {
    malformed_node <- .first_malformed_eml_node(x[[i]])
    if (!is.null(malformed_node)) {
      return(malformed_node)
    }
  }
  NULL
}

# Entry guard shared by simplify_eml() and simplify_native(). Without it
# both would read named arguments by position: eml(y = x, x = 1) became
# exp(x), although R evaluates it as exp(1) - log(x). simplify_eml() would
# also rebuild a three-argument node from its first two arguments.
.check_eml_nodes <- function(caller, expr) {
  malformed_node <- .first_malformed_eml_node(expr)
  if (!is.null(malformed_node)) {
    .stop_not_eml(caller, malformed_node)
  }
  invisible(NULL)
}

# Deepest nesting the entry points accept. Every one of them recurses, so
# without a limit a deep tree ends in a raw stack error, or in an abort
# that tryCatch() cannot catch (see .deparse_short()). Measured on R 4.6.1
# with an 8 MB C stack and the package installed (byte-compiled), the
# first of the evaluators and inspectors to fail on a plain chain is
# eml_eval(), between depths 1726 and 1773. simplify_native() can fail
# below 1000, because its rules can deepen a tree; it reports that itself.
# The deepest catalog entry has depth 42.
.MAX_TREE_DEPTH <- 1000L

# The walks over a tree count their level and stop here past the limit.
# They see only what they walk: a grammar violation ends the walk above
# whatever the offending node holds, which .check_tree_depth() covers.
.stop_too_deep <- function(caller) {
  stop(
    sprintf(
      "%s: `expr` is nested more than %d levels deep, the most emlR accepts.",
      caller, .MAX_TREE_DEPTH
    ),
    call. = FALSE
  )
}

# Stop if an offending node, about to be deparsed for an error message, is
# nested deeper than .MAX_TREE_DEPTH, as T in log(T) can be. It measures
# level by level in a loop, since a recursive check would overflow on the
# input it is meant to stop, and it enters everything deparse() would.
# Only the error path pays for it.
.check_tree_depth <- function(caller, node) {
  level_nodes <- list(node)
  for (level in seq_len(.MAX_TREE_DEPTH)) {
    level_nodes <- .nested_parts(level_nodes)
    if (length(level_nodes) == 0L) {
      return(invisible(NULL))
    }
  }
  if (length(.nested_parts(level_nodes)) > 0L) {
    .stop_too_deep(caller)
  }
  invisible(NULL)
}

# Everything one level below `nodes` that deparse() or a tree walk could
# descend into: the elements of calls, lists and expression vectors, the
# formals and body of functions, and the attributes of any object (S4
# slots are attributes). deparse() does not enter environments, so neither
# does this. No method may run on the input: is.recursive(), is.object()
# and attributes() do not dispatch, and classed nodes are unclassed before
# anything that would.
.nested_parts <- function(nodes) {
  attribute_parts <- unlist(
    lapply(nodes, attributes),
    recursive = FALSE, use.names = FALSE
  )
  nodes <- nodes[vapply(nodes, is.recursive, NA)]
  node_types <- vapply(nodes, typeof, "")
  is_plain <- node_types %in% c("language", "list", "pairlist")
  parts <- unlist(
    lapply(.drop_classes(nodes[is_plain]), as.vector, "list"),
    recursive = FALSE, use.names = FALSE
  )
  if (!all(is_plain)) {
    # as.vector() copies the elements of an expression vector recursively,
    # which overflows on a deep one, so they are read one by one.
    expression_parts <- lapply(
      .drop_classes(nodes[node_types == "expression"]),
      function(x) lapply(seq_along(x), function(i) x[[i]])
    )
    function_parts <- lapply(
      nodes[node_types == "closure"],
      function(f) list(formals(f), body(f))
    )
    parts <- c(
      parts,
      unlist(expression_parts, recursive = FALSE, use.names = FALSE),
      unlist(function_parts, recursive = FALSE, use.names = FALSE)
    )
  }
  c(parts, attribute_parts)
}

.drop_classes <- function(nodes) {
  is_classed <- vapply(nodes, is.object, NA)
  if (any(is_classed)) {
    nodes[is_classed] <- lapply(nodes[is_classed], unclass)
  }
  nodes
}
