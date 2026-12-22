# Grammar-violation diagnostics. .eml_grammar_violation() is the single
# grammar walker: is_eml_expr() is defined by it, and the entry points'
# errors reuse it to name the offending node. These tests pin the
# accepted/rejected sets, check that each violation class gets its
# targeted message, and that the suggested fixes actually work.

grammar_error_message <- function(code) {
  tryCatch(
    {
      force(code)
      NA_character_
    },
    error = conditionMessage
  )
}

offending_line <- function(message_text) {
  message_lines <- strsplit(message_text, "\n", fixed = TRUE)[[1L]]
  grep("^Offending subexpression:", message_lines, value = TRUE)
}

valid_inputs <- list(
  1, 0 + 1i, -Inf, quote(x),
  quote(eml(1, x)), quote(eml(-1, x)), quote(eml(+1, x)),
  quote(eml(x, -2.5)), tree_ln("x"), tree_sin("x"),
  # A tag on the head slot is not an argument name: the arguments are
  # still positional, and eval and bytecode agree on it.
  stats::setNames(quote(eml(1, x)), c("h", "", ""))
)

invalid_inputs <- list(
  quote(eml(-x, 1)),
  quote(eml(+x, 1)),
  quote(eml(-(x + 1), 1)),
  quote(eml(--1, 1)),
  quote(eml(1, eml(x + 1, 1))),
  quote(x + y),
  quote(sin(x)),
  quote(eml((x), 1)),
  # Parentheses are rejected even around a literal or a whole valid
  # tree. (eml_eval() also binds no `(`, but the walker rejects every
  # `(` first, so no test here can observe the binding.)
  quote(eml(-(1), 1)),
  quote(eml((1), 1)),
  quote((eml(1, 1))),
  quote(emlR::eml(x, 1)),
  quote(f()(x)),
  call("eml", 1),
  call("eml", 1, 2, 3),
  call("eml", "x", 1),
  call("eml", c(1, 2), 1),
  c(1, 2), "x", NULL, TRUE, list(), mean, data.frame(a = 1),
  "eml(x, 1)", "", NA_character_, parse(text = "eml(x, 1)"),
  quote(eml(x, )), quote(eml(, 1)), quote(eml(l = x, r = 1)),
  quote(eml(y = 1, x = x)), quote(eml(x, y = 1)),
  quote(eml(1, eml(y = 2, x = 0)))
)

test_that("is_eml_expr accepts exactly the valid table", {
  for (input in valid_inputs) {
    expect_true(is_eml_expr(input),
      info = paste(deparse(input, nlines = 1L), collapse = "")
    )
  }
  for (input in invalid_inputs) {
    expect_false(is_eml_expr(input),
      info = paste(deparse(input, nlines = 1L), collapse = "")
    )
    # A rejected input always yields a node to report, even when the
    # offending node is itself NULL.
    expect_false(is.null(.eml_grammar_violation(input)),
      info = paste(deparse(input, nlines = 1L), collapse = "")
    )
  }
})

test_that("unary minus on a non-literal names the node and a working fix", {
  message_text <- grammar_error_message(
    eml_eval(quote(eml(-x, 1)), list(x = 2))
  )
  expect_match(message_text, "eml_eval: `expr` is not an EML expression.",
    fixed = TRUE
  )
  expect_match(message_text, "Offending subexpression: -x", fixed = TRUE)
  expect_match(message_text, "tree_minus(quote(x))", fixed = TRUE)

  # Following the hint literally must give a valid tree with the value
  # the user meant: eml(-x, 1) = exp(-x).
  hint_text <- regmatches(
    message_text, regexpr("tree_minus\\(quote\\([^)]*\\)\\)", message_text)
  )
  fixed_tree <- eml_node(eval(str2lang(hint_text)), 1)
  expect_true(is_eml_expr(fixed_tree))
  expect_equal(
    eml_eval(fixed_tree, list(x = 2), real = TRUE), exp(-2),
    tolerance = 1e-12
  )
})

test_that("every spliced tree_minus fix parses back to a valid tree", {
  # Operands whose fix fits on one line: the text must parse, and the
  # result must be valid EML that negates the operand where
  # tree_minus() is exact (here, small real values).
  spliced_operands <- list(
    quote(x),
    as.name("my var"), # non-syntactic: needs backticks to parse
    quote(eml(1, x)),
    tree_ln("x")
  )
  for (operand in spliced_operands) {
    fix_text <- .tree_minus_fix(operand)
    label <- paste(deparse(operand, backtick = TRUE), collapse = "")
    expect_type(fix_text, "character")
    fixed_tree <- eval(str2lang(fix_text))
    expect_true(is_eml_expr(fixed_tree), info = label)
    bindings <- stats::setNames(list(0.7), all.vars(operand))
    expect_equal(
      eml_eval(fixed_tree, bindings),
      -eml_eval(operand, bindings),
      tolerance = 1e-12, info = label
    )
  }
  # No fix when it would be rejected (invalid operand) or when the
  # operand is too long to splice without truncating the code.
  expect_null(.tree_minus_fix(quote(x + 1)))
  expect_null(.tree_minus_fix(tree_sin("x")))
  # The parse-back guard: eml(1i, x) is valid, but deparses as
  # eml(0+1i, x), which parses back with a binary `+` the grammar
  # rejects. Without the guard the user would be offered that fix.
  expect_true(is_eml_expr(call("eml", 1i, quote(x))))
  expect_null(.tree_minus_fix(call("eml", 1i, quote(x))))
})

test_that("a non-syntactic or long operand still gets a usable message", {
  backtick_message <- grammar_error_message(eml_eval(call(
    "eml", call("-", as.name("my var")), 1
  )))
  expect_match(backtick_message, "tree_minus(quote(`my var`))", fixed = TRUE)

  long_message <- grammar_error_message(eml_eval(call(
    "eml", call("-", tree_sin("x")), 1
  )))
  expect_match(long_message, "with tree_minus().", fixed = TRUE)
  expect_false(grepl("tree_minus(quote(", long_message, fixed = TRUE))
  # The display line is truncated, and marked as such.
  expect_match(offending_line(long_message), " ...$")
})

test_that("the tree_minus hint states where it is exact, and the exact route", {
  # tree_minus(x) = 0 - log(exp(x)) is not exact negation; the message
  # must not recommend it unqualified. Pin the caveat, and the values it
  # describes, so the text cannot drift from the behaviour.
  exact_routes <- list(
    list(input = quote(eml(-x, 1)), route = "vars = list(neg_x = -x)"),
    list(
      input = quote(eml(-(x + 1), 1)),
      route = "vars = list(neg_value = -(x + 1))"
    )
  )
  for (case in exact_routes) {
    message_text <- grammar_error_message(eml_eval(case$input))
    expect_match(message_text, "equals -x only where log(exp(x)) = x",
      fixed = TRUE
    )
    expect_match(message_text, case$route, fixed = TRUE)
    # The exact route leads; tree_minus() is the second, qualified offer,
    # in both the spliced and the unspliced message.
    expect_lt(
      regexpr(case$route, message_text, fixed = TRUE),
      regexpr("tree_minus(", message_text, fixed = TRUE)
    )
  }
  tm <- tree_minus("x")
  expect_equal(eml_eval(tm, list(x = 1e-20)), 0 + 0i) # tiny |x|: lost
  expect_equal(Re(eml_eval(tm, list(x = 710))), -Inf) # overflow
  expect_equal(Re(eml_eval(tm, list(x = -800))), Inf) # underflow
  # log(exp(4i)) wraps to (4 - 2*pi)i, so the "negation" is (2*pi - 4)i.
  expect_equal(Im(eml_eval(tm, list(x = 4i))), 2 * pi - 4)
  # The exact route in the message gives exactly exp(-x).
  expect_equal(
    eml_eval(quote(eml(neg_x, 1)), list(neg_x = -1e-20)), exp(-1e-20) + 0i
  )
})

test_that("the exact route names the user's own operand", {
  # The operand is in the right slot, and the variable is named after it
  # (neg_<name>), so -neg_x gets neg_neg_x, not the neg_x it negates. The
  # name is not checked against the rest of the tree: eml(-x, neg_x)
  # still suggests neg_x, which the message words as an example only.
  message_text <- grammar_error_message(eml_eval(quote(eml(1, -y))))
  expect_match(message_text,
    "bind -y as a new variable and use it in place of -y", fixed = TRUE
  )
  expect_match(message_text, "vars = list(neg_y = -y)", fixed = TRUE)
  expect_match(message_text, "tree_minus(quote(y))", fixed = TRUE)
  expect_false(grepl("eml(neg_x, 1)", message_text, fixed = TRUE))
  expect_match(
    grammar_error_message(eml_eval(quote(eml(-neg_x, 1)))),
    "vars = list(neg_neg_x = -neg_x)", fixed = TRUE
  )
  # A name that would not make a syntactic variable gets neg_value.
  expect_match(
    grammar_error_message(eml_eval(call(
      "eml", call("-", as.name("my var")), 1
    ))),
    "vars = list(neg_value = -`my var`)", fixed = TRUE
  )
  # Following the route as the message words it gives the exact value of
  # eml(1, -y) at y = -2: evaluate the message's own vars = list(...),
  # and put the variable it names in place of -y.
  vars_text <- regmatches(message_text,
    regexpr("vars = list\\([^)]*\\)", message_text)
  )
  route_vars <- eval(str2lang(sub("^vars = ", "", vars_text)), list(y = -2))
  route_tree <- quote(eml(1, -y))
  route_tree[[3L]] <- as.name(names(route_vars))
  expect_equal(eml_eval(route_tree, route_vars), exp(1) - log(2) + 0i)
  # Too long to quote: the advice is given without code.
  long_message <- grammar_error_message(eml_eval(call(
    "eml", call("-", tree_sin("x")), 1
  )))
  expect_match(long_message,
    "replace the negation with a new variable bound to its value through vars",
    fixed = TRUE
  )
})

test_that("evaluators lead with the exact route; inspectors offer tree_minus", {
  # compile_eml() output is evaluated by run_bytecode(bc, vars), so it gets
  # the evaluators' message. The inspectors never evaluate the tree: a
  # route through vars would mean nothing there.
  input <- quote(eml(-x, 1))
  for (evaluator in list(eml_eval, compile_eml)) {
    message_text <- grammar_error_message(evaluator(input))
    expect_match(message_text, "vars = list(neg_x = -x)", fixed = TRUE)
  }
  for (inspector in list(eml_K, eml_depth, eml_rpn, eml_leafcount)) {
    message_text <- grammar_error_message(inspector(input))
    expect_match(message_text,
      "Write the negation inside the grammar as tree_minus(quote(x)).",
      fixed = TRUE
    )
    expect_match(message_text, "equals -x only where log(exp(x)) = x",
      fixed = TRUE
    )
    expect_false(grepl("vars", message_text, fixed = TRUE))
    expect_false(grepl("exact value", message_text, fixed = TRUE))
  }
})

test_that("a sign on a bracketed or signed literal asks for one literal", {
  # These denote constants, so the fix is a signed literal, not a new
  # variable or tree_minus().
  # The parentheses and signs are unwrapped at any depth.
  bracketed_inputs <- list(
    quote(eml(-(1), 1)), quote(eml(-(-1), 1)), quote(eml(+(1), 1)),
    quote(eml(-((1)), 1)), quote(eml(-(-(1)), 1)), quote(eml(-(+(1)), 1))
  )
  for (input in bracketed_inputs) {
    message_text <- grammar_error_message(eml_eval(input))
    expect_match(message_text,
      "Parentheses are not part of the EML grammar, even around a literal",
      fixed = TRUE
    )
    expect_false(grepl("tree_minus", message_text, fixed = TRUE))
  }
  for (input in list(quote(eml(--1, 1)), quote(eml(---1, 1)))) {
    message_text <- grammar_error_message(eml_eval(input))
    expect_match(message_text, "A literal takes one sign at most",
      fixed = TRUE
    )
    expect_false(grepl("tree_minus", message_text, fixed = TRUE))
  }
  # The folded forms the messages name are valid.
  expect_true(is_eml_expr(quote(eml(-1, 1))))
  expect_true(is_eml_expr(quote(eml(1, 1))))
  # A bracketed non-literal is still a negation.
  expect_match(
    grammar_error_message(eml_eval(quote(eml(-(x + 1), 1)))),
    "with tree_minus().", fixed = TRUE
  )
})

test_that("a negation in parentheses is advised on the inner operand", {
  # -(x) negates x: the variable name and the tree_minus() fix name x, as
  # they do for -x. The exact route quotes the negation as written, so the
  # code it says to replace is the code on the offending line.
  bracketed_negation <- quote(eml(-(x), 1))
  evaluator_message <- grammar_error_message(eml_eval(bracketed_negation))
  expect_match(evaluator_message, "vars = list(neg_x = -(x))", fixed = TRUE)
  expect_match(evaluator_message, "write tree_minus(quote(x)).", fixed = TRUE)
  expect_match(
    grammar_error_message(eml_K(quote(eml(-((x)), 1)))),
    "Write the negation inside the grammar as tree_minus(quote(x)).",
    fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_eval(quote(eml(-((x)), 1)))),
    paste(
      "vars = list(neg_x = -((x))). To keep the tree pure EML instead,",
      "write tree_minus(quote(x))."
    ),
    fixed = TRUE
  )
  # Not the --x that a deparse of the stripped operand gives.
  double_message <- grammar_error_message(eml_eval(quote(eml(-(-x), 1))))
  expect_match(double_message, "Offending subexpression: -(-x)", fixed = TRUE)
  expect_match(double_message,
    "bind -(-x) as a new variable and use it in place of -(-x)",
    fixed = TRUE
  )
  expect_false(grepl("--x", double_message, fixed = TRUE))
})

test_that("the exact route offers only code that parses", {
  # deparse() shows U+2028 in a backticked name as \u2028, which the
  # parser rejects inside backticks. That is R's behaviour, not the
  # package's: an R that parses it leaves nothing here to test.
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "needs a UTF-8 locale")
  separator_name <- as.name(paste0("a", intToUtf8(0x2028), "b"))
  separator_parses <- tryCatch(
    {
      str2lang(deparse(call("-", separator_name), backtick = TRUE))
      TRUE
    },
    error = function(e) FALSE
  )
  skip_if(separator_parses, "this R parses \\u2028 inside backticks")
  separator_message <- grammar_error_message(
    eml_eval(call("eml", call("-", separator_name), 1))
  )
  expect_match(separator_message,
    "replace the negation with a new variable bound to its value",
    fixed = TRUE
  )
  expect_false(grepl("vars = list(", separator_message, fixed = TRUE))
})

test_that("the exact route withholds code whose deparse means another value", {
  # Built with the number -1, -((-1)^2) deparses as -(-1^2), which parses
  # but is 1, not -1. A double that needs 17 digits deparses rounded. The
  # number -0 deparses as 0, and the sign shows: eml(1, -0) is Inf-3.14i.
  # None gets code. That rests on R's deparse(), not on the package: an R
  # that brackets the negative base, writes 17 digits or keeps the sign
  # gives the value back, and the code would rightly be offered there.
  unbracketed_power <- call("-", call("(", call("^", -1, 2)))
  skip_if(
    !identical(deparse(unbracketed_power), "-(-1^2)") ||
      identical(str2lang(deparse(1 / 3)), 1 / 3) ||
      !identical(deparse(-0), "0"),
    "this R's deparse() gives these values back"
  )
  expect_identical(eval(str2lang("-(-1^2)")), 1)
  withheld_negations <- list(
    unbracketed_power, call("-", call("*", quote(x), 1 / 3)),
    call("-", call("*", quote(x), -0))
  )
  for (negation in withheld_negations) {
    for (evaluator in list(eml_eval, compile_eml)) {
      message_text <- grammar_error_message(
        evaluator(call("eml", negation, 1))
      )
      expect_match(message_text,
        "replace the negation with a new variable bound to its value",
        fixed = TRUE
      )
      expect_false(grepl("vars = list(", message_text, fixed = TRUE))
    }
  }
})

test_that("the exact route keeps code whose deparse keeps the value", {
  # What deparse() rewrites without changing the value keeps its code:
  # parentheses it adds (-(x + 1) built without them), a complex constant
  # written as 0+1i, and the number -2.5 written as the call -2.5.
  # Following each route gives the negation's value.
  route_env <- list(x = 2, f = function(v) v * 3)
  kept_negations <- list(
    call("-", call("+", quote(x), 1)),
    quote(-(x + 1i)),
    call("-", call("f", -2.5))
  )
  for (negation in kept_negations) {
    message_text <- grammar_error_message(eml_eval(call("eml", negation, 1)))
    vars_text <- regmatches(message_text, regexpr(
      "vars = list\\(.*\\)(?=\\. To keep)", message_text,
      perl = TRUE
    ))
    expect_length(vars_text, 1L)
    route_vars <- eval(str2lang(sub("^vars = ", "", vars_text)), route_env)
    expect_identical(route_vars[[1L]], eval(negation, route_env))
  }
})

test_that("the exact-route comparison folds only plain literals, silently", {
  # A classed number would dispatch its Ops method, and as.roman's
  # raised its own error instead of the shared message. Integer overflow
  # would warn beside the error. Plain numbers whose dims differ make
  # the fold itself fail, and the comparison must survive that too.
  roman_negation <- call("-", call("*", quote(x), call("-", as.roman(5))))
  overflow_negation <- call(
    "-", call("*", quote(x), call("+", 2147483647L, 1L))
  )
  dim_negation <- call("-", call("-", array(1, 1), matrix(1)))
  for (negation in list(roman_negation, overflow_negation, dim_negation)) {
    for (evaluator in list(eml_eval, compile_eml)) {
      n_warnings <- 0L
      message_text <- withCallingHandlers(
        grammar_error_message(evaluator(call("eml", negation, 1))),
        warning = function(w) {
          n_warnings <<- n_warnings + 1L
          invokeRestart("muffleWarning")
        }
      )
      expect_match(message_text, "`expr` is not an EML expression.",
        fixed = TRUE
      )
      expect_identical(n_warnings, 0L)
    }
  }
  # The Ops method itself never runs, whatever it does. The class is
  # unique to this test, so the method, which stays registered for the
  # rest of the session, applies to no other object.
  ops_calls <- 0L
  registerS3method("Ops", "emlr_ops_probe", function(e1, e2) {
    ops_calls <<- ops_calls + 1L
    unclass(e1)
  })
  probe_value <- structure(1, class = "emlr_ops_probe")
  grammar_error_message(eml_eval(call(
    "eml", call("-", call("*", quote(x), call("-", probe_value))), 1
  )))
  expect_identical(ops_calls, 0L)
})

test_that("a negated string gets no exact route", {
  # Binding -"a" would fail in R itself; tree_minus("a") still works.
  string_message <- grammar_error_message(
    eml_eval(call("eml", call("-", "a"), 1))
  )
  expect_false(grepl("vars", string_message, fixed = TRUE))
  expect_match(string_message,
    "Build the negation inside the grammar with tree_minus().",
    fixed = TRUE
  )
  expect_error(eval(quote(-"a")))
  expect_true(is_eml_expr(tree_minus("a")))
})

test_that("a negated operand gets only the fixes that accept it", {
  # R's unary minus rejects NULL, a list, a function and strings, and
  # tree_minus() rejects all of these but a single non-empty string, so
  # the message names the operand's own problem.
  expect_error(eval(call("-", NULL)))
  expect_error(tree_minus(NULL))
  expect_error(tree_minus(""))
  neither_cases <- list(
    list(operand = NULL, reason = "An object of class `NULL` cannot appear"),
    list(operand = list(), reason = "An object of class `list` cannot appear"),
    list(operand = mean, reason = "An object of class `function` cannot"),
    list(operand = "", reason = "A character string is not an EML expression"),
    list(
      operand = c("a", "b"),
      reason = "An object of class `character` cannot appear"
    ),
    # A classed vector: its own Ops method would decide the negation's
    # value, so the exact route is withheld whatever that method does.
    list(
      operand = as.roman(c(1, 2)),
      reason = "A literal must be a single number; this one has length 2."
    )
  )
  for (case in neither_cases) {
    for (negation in list(
      call("-", case$operand), call("-", call("(", case$operand))
    )) {
      for (entry_point in list(eml_eval, compile_eml, eml_K)) {
        message_text <- grammar_error_message(
          entry_point(call("eml", negation, 1))
        )
        expect_match(message_text, case$reason, fixed = TRUE)
        expect_false(grepl("vars", message_text, fixed = TRUE))
        expect_false(grepl("tree_minus", message_text, fixed = TRUE))
      }
    }
  }
  # R negates a logical and a longer vector (-TRUE is -1L), so the
  # evaluators keep the exact route; tree_minus() takes a single number
  # only, so it is not offered, and the inspectors give the operand's
  # own reason.
  expect_error(tree_minus(TRUE))
  route_cases <- list(
    list(
      operand = TRUE, route = "vars = list(neg_value = -TRUE)",
      reason = "An object of class `logical` cannot appear"
    ),
    list(
      operand = c(1, 2), route = "replace the negation with a new variable",
      reason = "A literal must be a single number; this one has length 2."
    )
  )
  for (case in route_cases) {
    input <- call("eml", call("-", case$operand), 1)
    evaluator_message <- grammar_error_message(eml_eval(input))
    expect_match(evaluator_message, case$route, fixed = TRUE)
    expect_false(grepl("tree_minus", evaluator_message, fixed = TRUE))
    inspector_message <- grammar_error_message(eml_K(input))
    expect_match(inspector_message, case$reason, fixed = TRUE)
    expect_false(grepl("tree_minus", inspector_message, fixed = TRUE))
  }
})

test_that("a unary sign with a missing operand keeps the shared message", {
  # call("-", quote(expr = )) holds the empty symbol, which raises
  # "argument is missing" once bound to a variable. The message names
  # the sign nearest it, and offers no fix: there is nothing to bind or
  # to wrap in tree_minus().
  missing_operand_cases <- list(
    list(input = call("-", quote(expr = )), sign = "-"),
    list(input = call("eml", call("+", quote(expr = )), 1), sign = "+"),
    list(
      input = call("eml", call("-", call("(", quote(expr = ))), 1),
      sign = "-"
    ),
    list(
      input = call("eml", call("-", call("-", quote(expr = ))), 1),
      sign = "-"
    ),
    list(
      input = call("eml", call("-", call("+", quote(expr = ))), 1),
      sign = "+"
    ),
    list(
      input = call("eml", call("-", call("+", call("(", quote(expr = )))), 1),
      sign = "+"
    )
  )
  for (case in missing_operand_cases) {
    for (entry_point in list(eml_eval, compile_eml, eml_K)) {
      message_text <- grammar_error_message(entry_point(case$input))
      expect_match(message_text, "`expr` is not an EML expression.",
        fixed = TRUE
      )
      expect_match(message_text,
        sprintf("Unary `%s` is missing its operand.", case$sign),
        fixed = TRUE
      )
      expect_false(grepl("vars", message_text, fixed = TRUE))
      expect_false(grepl("tree_minus", message_text, fixed = TRUE))
    }
  }
})

test_that("a negated call whose only argument is empty is still a negation", {
  # The missing-operand reason belongs to `(`, `-` and `+` only. A call
  # with one named empty argument, f(a = ), can be typed as source.
  typed_inputs <- list(
    quote(eml(-f(a = ), 1)),
    quote(eml(-(f(a = )), 1)),
    quote(eml(-x$f(a = ), 1))
  )
  for (input in typed_inputs) {
    for (entry_point in list(eml_eval, compile_eml, eml_K)) {
      message_text <- grammar_error_message(entry_point(input))
      expect_match(message_text, "`expr` is not an EML expression.",
        fixed = TRUE
      )
      expect_false(grepl("missing its operand", message_text, fixed = TRUE))
      expect_match(message_text, "Unary `-` is accepted only",
        fixed = TRUE
      )
      # One reason line: header, offending line, reason.
      expect_length(strsplit(message_text, "\n", fixed = TRUE)[[1L]], 3L)
    }
  }
  expect_match(
    grammar_error_message(eml_K(quote(eml(+f(a = ), 1)))),
    "drop the `+`", fixed = TRUE
  )
  # A head that is a function object, built with as.call(), must not be
  # coerced to text.
  closure_input <- call("eml", call("-", as.call(list(
    function(a) a, a = quote(expr = )
  ))), 1)
  for (entry_point in list(eml_eval, compile_eml, eml_K)) {
    expect_match(grammar_error_message(entry_point(closure_input)),
      "`expr` is not an EML expression.",
      fixed = TRUE
    )
  }
})

test_that("unary minus on an invalid operand gives no spliced fix", {
  # tree_minus(quote(x + 1)) would be rejected too, so the message points
  # at tree_minus() without pasting the broken operand into it.
  message_text <- grammar_error_message(eml_K(quote(eml(-(x + 1), 1))))
  expect_match(message_text, "Offending subexpression: -(x + 1)",
    fixed = TRUE
  )
  expect_match(message_text, "with tree_minus().", fixed = TRUE)
  expect_false(grepl("tree_minus(quote(", message_text, fixed = TRUE))
})

test_that("each violation class gets its targeted reason", {
  expect_match(
    grammar_error_message(eml_eval(quote(eml(+x, 1)))),
    "drop the `+`", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_eval(quote(eml(1, eml(x + 1, 1))))),
    "Offending subexpression: x + 1\nCalls to `+` are not part of",
    fixed = TRUE
  )
  expect_match(
    grammar_error_message(compile_eml(call("eml", 1, 2, 3))),
    "eml() takes exactly 2 arguments; this call has 3.", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_depth(quote(eml((x), 1)))),
    "Parentheses are not part of the EML grammar", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_rpn(quote(emlR::eml(x, 1)))),
    "drop the namespace prefix", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_K(quote(f()(x)))),
    "The call head `f()` is not a function name", fixed = TRUE
  )
  # Backticks inside the head's deparse are escaped, as for a name head.
  expect_match(
    grammar_error_message(eml_K(
      as.call(list(as.call(list(as.name("a b"), 1)), 2))
    )),
    "The call head `\\`a b\\`(1)` is not a function name", fixed = TRUE
  )
  # deparse() writes a backtick inside a name as \`; its backslash is
  # doubled before the backticks are escaped, so `a\`b`(1) shows as
  # \`a\\\`b\`(1), not the ambiguous \`a\\`b\`(1).
  expect_match(
    grammar_error_message(eml_K(
      as.call(list(as.call(list(as.name("a`b"), 1)), 2))
    )),
    "The call head `\\`a\\\\\\`b\\`(1)` is not a function name", fixed = TRUE
  )
  # The 60-character cut can fall inside deparse's own \`. The backslash
  # left before the marker is doubled too, so it cannot escape anything.
  cut_head <- as.call(list(as.name(paste0(strrep("a", 58), "`b"))))
  expect_match(
    grammar_error_message(eml_K(as.call(list(cut_head, 1)))),
    paste0("The call head `\\`", strrep("a", 58), "\\\\ ...` is not"),
    fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_eval(call("eml", "x", 1))),
    "use eml_var(\"x\") instead", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_leafcount(call("eml", c(1, 2), 1))),
    "this one has length 2", fixed = TRUE
  )
  expect_match(
    grammar_error_message(eml_eval(mean)),
    "An object of class `function` cannot appear", fixed = TRUE
  )
  # A class attribute is user data: escaped and bounded like a call head.
  odd_class <- structure(list(), class = c("a\nb", strrep("z", 100)))
  class_lines <- strsplit(
    grammar_error_message(eml_K(call("eml", odd_class, 1))), "\n",
    fixed = TRUE
  )[[1L]]
  expect_length(class_lines, 3L) # header, offending line, reason
  expect_match(class_lines[[3L]],
    paste0("An object of class `a\\nb/", strrep("z", 55), "...` cannot"),
    fixed = TRUE
  )
})

test_that("string and expression inputs get the fix that matches them", {
  # Text holding code: parse it. Following the fix gives a valid tree.
  code_message <- grammar_error_message(eml_eval("eml(x, 1)"))
  expect_match(code_message, "parse it with str2lang(\"eml(x, 1)\")",
    fixed = TRUE
  )
  expect_true(is_eml_expr(eval(str2lang('str2lang("eml(x, 1)")'))))

  # Text holding a name (including a non-syntactic one): a variable.
  expect_match(grammar_error_message(eml_eval("x")),
    "use eml_var(\"x\") instead", fixed = TRUE
  )
  expect_match(grammar_error_message(eml_eval("`my var`")),
    "use eml_var(\"my var\") instead", fixed = TRUE
  )

  # Text that is neither: no specific fix, and never eml_var("").
  for (text in list("", "1 +")) {
    message_text <- grammar_error_message(eml_eval(text))
    expect_match(message_text, "use eml_var() for a variable name",
      fixed = TRUE
    )
  }

  # A missing string gets its own reason, with no fix that would fail:
  # eml_var() and tree_minus() both reject it. Alone, as a child, and
  # under a minus, for an evaluator and an inspector.
  na_inputs <- list(
    NA_character_, call("eml", NA_character_, 1),
    quote(eml(-NA_character_, 1))
  )
  for (input in na_inputs) {
    for (entry_point in list(eml_eval, eml_K)) {
      message_text <- grammar_error_message(entry_point(input))
      expect_match(message_text, "NA_character_ is a missing string",
        fixed = TRUE
      )
      expect_false(grepl("eml_var(", message_text, fixed = TRUE))
      expect_false(grepl("tree_minus(", message_text, fixed = TRUE))
    }
  }

  # An expression vector, as parse(text = ...) returns: pass the element.
  expect_match(
    grammar_error_message(eml_K(parse(text = "eml(x, 1)"))),
    "pass its element instead, e.g. expr[[1]]", fixed = TRUE
  )
  expect_true(is_eml_expr(parse(text = "eml(x, 1)")[[1]]))
  # No single element to point to: no expr[[1]] advice.
  for (input in list(expression(), parse(text = "eml(x, 1); eml(1, x)"))) {
    message_text <- grammar_error_message(eml_K(input))
    expect_false(grepl("expr[[1]]", message_text, fixed = TRUE))
    expect_match(message_text, "is a container, not a call", fixed = TRUE)
  }
})

test_that("base-R heads point to the matching tree_* constructor", {
  constructor_cases <- list(
    list(quote(x + 1), "tree_add() builds"),
    list(quote(x - y), "tree_sub() builds"),
    list(quote(x * y), "tree_mul() builds"),
    list(quote(x / y), "tree_div() builds"),
    list(quote(x^2), "tree_pow() builds"),
    list(quote(exp(x)), "tree_exp() builds"),
    list(quote(log(x)), "tree_ln() builds"),
    list(quote(sqrt(x)), "tree_sqrt() builds"),
    list(quote(sin(x)), "tree_sin() builds"),
    list(quote(cos(x)), "tree_cos() builds")
  )
  for (case in constructor_cases) {
    expect_match(grammar_error_message(eml_K(case[[1L]])), case[[2L]],
      fixed = TRUE, info = deparse(case[[1L]])
    )
  }
  # Arity matters: two-argument log() and an unknown head get only the
  # catalog pointer, never a wrong constructor.
  for (input in list(quote(log(x, 2)), quote(tan(x)))) {
    message_text <- grammar_error_message(eml_K(input))
    expect_false(grepl("builds the catalog", message_text, fixed = TRUE),
      info = deparse(input)
    )
    expect_match(message_text, "eml_catalog() lists EML constructions",
      fixed = TRUE
    )
  }
  # Every constructor in the table exists with the arity it is keyed on.
  for (arity_name in names(.EML_CONSTRUCTORS)) {
    expected_arity <- c(unary = 1L, binary = 2L)[[arity_name]]
    for (constructor_name in .EML_CONSTRUCTORS[[arity_name]]) {
      constructor <- get(constructor_name, mode = "function")
      expect_length(formals(constructor), expected_arity)
    }
  }
})

test_that("odd head names stay bounded and keep the message format", {
  long_head <- as.call(list(as.name(strrep("a", 5000)), 1))
  long_message <- grammar_error_message(eml_K(long_head))
  expect_lt(nchar(long_message), 600L)
  # The truncation marker sits inside balanced backticks.
  expect_match(long_message, paste0("Calls to `", strrep("a", 60), "...`"),
    fixed = TRUE
  )

  newline_head <- as.call(list(as.name("a\nb"), 1))
  newline_lines <- strsplit(
    grammar_error_message(eml_K(newline_head)), "\n", fixed = TRUE
  )[[1L]]
  expect_length(newline_lines, 3L) # header, offending line, reason

  # A backtick in the name is escaped, so the label stays balanced.
  backtick_message <- grammar_error_message(eml_K(
    as.call(list(as.name("a`b"), 1))
  ))
  expect_match(backtick_message, "Calls to `a\\`b` are not", fixed = TRUE)

  # The 60-character bound applies to the label as shown, and the cut
  # keeps whole escapes: "\n" shows as two characters, so it fits after
  # 58 others but not after 59, where it is dropped whole, not split.
  fitting_head <- as.call(list(as.name(paste0(strrep("a", 58), "\nzzz")), 1))
  expect_match(grammar_error_message(eml_K(fitting_head)),
    paste0("`", strrep("a", 58), "\\n...`"), fixed = TRUE
  )
  split_head <- as.call(list(as.name(paste0(strrep("a", 59), "\nzzz")), 1))
  expect_match(grammar_error_message(eml_K(split_head)),
    paste0("`", strrep("a", 59), "...`"), fixed = TRUE
  )

  # Escapes wider than one character still fit the bound: 80 control
  # characters show as fifteen whole "\001" escapes, 60 characters wide.
  control_head <- as.call(list(as.name(strrep("\001", 80)), 1))
  expect_match(grammar_error_message(eml_K(control_head)),
    paste0("Calls to `", strrep("\\001", 15), "...` are not"), fixed = TRUE
  )
})

test_that("format characters are escaped in the message, never spliced", {
  # U+202E (right-to-left override) and U+200B (zero-width space) pass
  # encodeString() and deparse() raw; raw, they reorder or hide text.
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "needs a UTF-8 locale")
  rlo_name <- paste0("ab", intToUtf8(0x202E), "cd")
  zwsp_name <- paste0("a", intToUtf8(0x200B), "b")
  has_format_char <- function(text) grepl("\\p{Cf}", text, perl = TRUE)

  # Both display sites: the head label and the offending line.
  head_message <- grammar_error_message(eml_K(
    as.call(list(as.name(rlo_name), 1))
  ))
  expect_false(has_format_char(head_message))
  expect_match(head_message, "Calls to `ab<U+202E>cd` are not", fixed = TRUE)
  expect_match(head_message, "Offending subexpression: `ab<U+202E>cd`(1)",
    fixed = TRUE
  )

  # Escapes count towards the label's bound and are kept whole: 80
  # zero-width spaces show as seven <U+200B>, 56 characters wide.
  wide_message <- grammar_error_message(eml_K(
    as.call(list(as.name(strrep(intToUtf8(0x200B), 80)), 1))
  ))
  expect_match(wide_message,
    paste0("Calls to `", strrep("<U+200B>", 7), "...` are not"),
    fixed = TRUE
  )
  # The offending line too: the opening backtick and seven whole escapes
  # fit in 60 characters, then the marker.
  expect_identical(
    strsplit(wide_message, "\n", fixed = TRUE)[[1L]][[2L]],
    paste0("Offending subexpression: `", strrep("<U+200B>", 7), " ...")
  )

  # The exact route parses its code back, and the parser rejects U+202E,
  # so the override is withheld by that check too. A zero-width space
  # parses back to the same name, so only the format-character check
  # keeps it out of the exact route: both run through both evaluators.
  for (format_name in c(rlo_name, zwsp_name)) {
    format_operand <- call("eml", call("-", as.name(format_name)), 1)
    for (evaluator in list(eml_eval, compile_eml)) {
      message_text <- grammar_error_message(evaluator(format_operand))
      expect_false(has_format_char(message_text))
      expect_match(message_text,
        "replace the negation with a new variable bound to its value",
        fixed = TRUE
      )
    }
  }

  # A zero-width space parses (the parser refuses only bidi characters),
  # so the parse-back guard alone would splice it into tree_minus().
  zwsp_message <- grammar_error_message(eml_K(
    call("eml", call("-", as.name(zwsp_name)), 1)
  ))
  expect_false(has_format_char(zwsp_message))
  expect_match(zwsp_message,
    "Build the negation inside the grammar with tree_minus().",
    fixed = TRUE
  )
})

test_that("a name with invalid encoding still gets the shared message", {
  # In a UTF-8 locale, deparse(), nchar() and substr() throw on the byte
  # 0xe9 alone; the error path must not leak that raw error.
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "needs a UTF-8 locale")
  bad_name <- as.name("caf\xe9")
  for (input in list(
    call("eml", call("-", bad_name), 1), # via the deparse paths
    as.call(list(bad_name, 1)) # via the head label
  )) {
    message_text <- grammar_error_message(eml_K(input))
    expect_match(message_text, "eml_K: `expr` is not an EML expression.",
      fixed = TRUE
    )
  }
  expect_match(
    grammar_error_message(eml_K(as.call(list(bad_name, 1)))),
    "Calls to `caf<e9>` are not", fixed = TRUE
  )
  # The offending line shows the node, with the invalid byte as <e9>,
  # wherever in the node the symbol sits.
  offending_lines <- list(
    "-`caf<e9>`" = call("eml", call("-", bad_name), 1),
    "`caf<e9>`(1)" = as.call(list(bad_name, 1)),
    "log(eml(eml(`caf<e9>`, 1), 1))" =
      call("log", call("eml", call("eml", bad_name, 1), 1)),
    "eml(`caf<e9>` = 1, 2)" =
      `names<-`(call("eml", 1, 2), c("", "caf\xe9", ""))
  )
  for (expected_line in names(offending_lines)) {
    expect_match(
      grammar_error_message(eml_K(offending_lines[[expected_line]])),
      paste0("Offending subexpression: ", expected_line, "\n"),
      fixed = TRUE
    )
  }
})

test_that("a negated operand too deep for the walker gets no fix", {
  # The entry points' depth limit stops such input first; this pins the
  # second line of defence. The tree_minus() fix checks the operand with
  # the recursive walker, which overflows at depth 6000. The fix is
  # withheld instead.
  skip_on_cran()
  deep_tree <- quote(x)
  for (i in seq_len(6000L)) {
    deep_tree <- call("eml", deep_tree, 1)
  }
  expect_null(.tree_minus_fix(deep_tree))
})

test_that("a node too deep to re-encode falls back to the placeholder", {
  # Re-encoding recurses; at depth 6000 it overflows, and the label must
  # still be text rather than the overflow. Second line of defence, as
  # above: the depth limit stops such input at the entry points.
  skip_on_cran()
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "needs a UTF-8 locale")
  deep_tree <- as.name("caf\xe9")
  for (i in seq_len(6000L)) {
    deep_tree <- call("eml", deep_tree, 1)
  }
  expect_identical(
    .deparse_short(call("log", deep_tree)),
    "<cannot be deparsed: invalid character encoding>"
  )
})

test_that("eml_eval adds the eval() hint only for a whole non-EML call", {
  eval_hint <- "evaluate it with eval(expr, vars) instead"
  # Whole input is an ordinary R call: the user may want plain eval().
  expect_match(grammar_error_message(eml_eval(quote(x + y))), eval_hint,
    fixed = TRUE
  )
  # Violation nested inside an eml() tree, a malformed eml(), a
  # parenthesised input, and a top-level unary minus (whose message
  # already gives the EML fix) all show EML intent: no eval() hint.
  for (input in list(
    quote(eml(1, eml(x + 1, 1))), call("eml", 1, 2, 3), quote((eml(x, 1))),
    quote(-x), quote(+x)
  )) {
    expect_false(
      grepl(eval_hint, grammar_error_message(eml_eval(input)), fixed = TRUE),
      info = paste(deparse(input), collapse = "")
    )
  }
  # The other entry points never add it.
  expect_false(grepl(eval_hint, grammar_error_message(eml_K(quote(x + y))),
    fixed = TRUE
  ))
})

test_that("eml() nodes with named or missing arguments are rejected", {
  # Named arguments made the evaluators disagree before this rule:
  # eml_eval matched eml(y = 2, x = 0) by name (exp(0) - log(2)), the
  # bytecode by position (exp(2) - log(0) = Inf). Both now reject it.
  named <- quote(eml(y = 2, x = 0))
  expect_match(grammar_error_message(eml_eval(named)),
    "eml() arguments must be positional", fixed = TRUE
  )
  expect_match(grammar_error_message(compile_eml(named)),
    "eml() arguments must be positional", fixed = TRUE
  )
  expect_match(grammar_error_message(eml_K(named)),
    "eml() arguments must be positional", fixed = TRUE
  )
  # A missing argument is reported on the eml() call itself; the empty
  # symbol would deparse to nothing.
  missing_message <- grammar_error_message(eml_depth(quote(eml(x, ))))
  expect_match(missing_message, "Offending subexpression: eml(x, )",
    fixed = TRUE
  )
  expect_match(missing_message, "eml() is missing an argument",
    fixed = TRUE
  )
  # The positional form of the same node stays valid, and both
  # evaluators agree on it.
  positional <- quote(eml(0, 2))
  head_tagged <- stats::setNames(quote(eml(1, x)), c("h", "", ""))
  expect_equal(
    run_bytecode(compile_eml(head_tagged), list(x = 2)),
    eml_eval(head_tagged, list(x = 2)),
    tolerance = 1e-12
  )
  expect_equal(
    run_bytecode(compile_eml(positional)), eml_eval(positional),
    tolerance = 1e-12
  )
})

test_that("all six entry points name the same offending subexpression", {
  entry_points <- list(
    eml_eval = function(e) eml_eval(e),
    compile_eml = compile_eml,
    eml_K = eml_K,
    eml_depth = eml_depth,
    eml_rpn = eml_rpn,
    eml_leafcount = eml_leafcount
  )
  inputs <- list(
    quote(eml(-x, 1)),
    # Several violations: the first in left-to-right pre-order is x + 1.
    quote(eml(eml(x + 1, sin(y)), -z)),
    quote(eml(1, eml((x), 1))),
    # Malformed eml() nodes: the inspectors and the compiler must report
    # them too, not only the gate.
    quote(eml(1, eml(y = 2, x = 0))),
    quote(eml(1, eml(x, )))
  )
  for (input in inputs) {
    expected_line <- offending_line(grammar_error_message(eml_eval(input)))
    expect_length(expected_line, 1L)
    for (entry_name in names(entry_points)) {
      message_text <- grammar_error_message(entry_points[[entry_name]](input))
      expect_identical(
        offending_line(message_text), expected_line,
        info = paste(entry_name, deparse(input))
      )
      expect_match(message_text, paste0("^", entry_name, ": "),
        info = entry_name
      )
    }
  }
})

test_that("a large stray object is deparsed to one bounded line", {
  big_frame <- data.frame(a = seq_len(1000), b = rnorm(1000))
  line <- offending_line(grammar_error_message(eml_eval(big_frame)))
  expect_length(line, 1L)
  expect_lt(nchar(line), 120L)
})

# --- depth limit -------------------------------------------------------------

chain_of_depth <- function(depth, add_level, leaf = quote(x)) {
  tree <- leaf
  for (level in seq_len(depth)) {
    tree <- add_level(tree)
  }
  tree
}
left_level <- function(tree) call("eml", tree, 1)
right_level <- function(tree) call("eml", 1, tree)

depth_limited <- list(
  eml_eval = function(expr) eml_eval(expr, list(x = 1)),
  compile_eml = compile_eml, eml_K = eml_K, eml_depth = eml_depth,
  eml_rpn = eml_rpn, eml_leafcount = eml_leafcount,
  simplify_eml = simplify_eml, simplify_native = simplify_native
)

expect_too_deep <- function(caller, expr) {
  expect_identical(
    grammar_error_message(depth_limited[[caller]](expr)),
    paste0(
      caller, ": `expr` is nested more than 1000 levels deep, ",
      "the most emlR accepts."
    )
  )
}

test_that("every entry point accepts depth 1000 and rejects 1001", {
  # The installed package is byte-compiled and passes with the default
  # options. Code loaded with source() or load_all() starts uncompiled and
  # needs more nested evaluations per level than the default 5000 allow.
  old_options <- options(expressions = 20000L)
  on.exit(options(old_options), add = TRUE)
  # simplify_native() is left out: it takes most of a minute on these
  # chains, and runs out of stack on others (tested below).
  accepting <- setdiff(names(depth_limited), "simplify_native")
  for (add_level in list(left_level, right_level)) {
    at_limit <- chain_of_depth(1000L, add_level)
    for (caller in accepting) {
      expect_error(suppressWarnings(depth_limited[[caller]](at_limit)), NA)
    }
    expect_identical(eml_depth(at_limit), 1000L)
    for (caller in names(depth_limited)) {
      expect_too_deep(caller, add_level(at_limit))
    }
  }
  # A signed literal is a call but a leaf, as in eml_depth().
  signed_leaf <- chain_of_depth(1000L, left_level, leaf = quote(-1))
  expect_identical(eml_depth(signed_leaf), 1000L)
  signed_leaf <- chain_of_depth(999L, left_level, leaf = quote(eml(-1, x)))
  expect_identical(simplify_eml(signed_leaf), signed_leaf)
})

test_that("the depth limit also covers trees the grammar walker stops at", {
  # Depth 6000 is past every raw stack error, but short of the depth at
  # which deparse() would abort R if the limit were missing.
  deep_tree <- chain_of_depth(6000L, left_level)
  deep_head <- quote(f)
  for (level in seq_len(6000L)) {
    deep_head <- as.call(list(deep_head))
  }
  expression_vector <- vector("expression", 1L)
  expression_vector[[1L]] <- deep_tree
  deep_inputs <- list(
    call("log", deep_tree), call("eml", call("-", deep_tree), 1),
    call("eml", deep_tree, quote(expr = ))
  )
  # The simplifiers reject these by their head or type, without a deparse.
  outside_vocabulary <- list(
    deep_head, expression_vector, list(deep_tree),
    structure(call("f", deep_tree), class = "some_class"),
    call("eml", as.function(list(deep_tree)), 1),
    call("eml", structure(c(1, 2), some_attribute = deep_tree), 1)
  )
  simplifiers <- c("simplify_eml", "simplify_native")
  for (caller in names(depth_limited)) {
    for (input in deep_inputs) {
      expect_too_deep(caller, input)
    }
    for (input in outside_vocabulary) {
      if (caller %in% simplifiers) {
        expect_error(depth_limited[[caller]](input), "vocabulary")
      } else {
        expect_too_deep(caller, input)
      }
    }
  }
  # Reported as malformed by the simplifiers too, so deparsed there.
  hidden_in_attribute <- call("eml", structure(1, some_attribute = deep_tree))
  for (caller in names(depth_limited)) {
    expect_too_deep(caller, hidden_in_attribute)
  }
})

test_that("a string head with a deep attribute gets the vocabulary error", {
  # as.character() on such a string overflows at this depth.
  skip_on_cran()
  deep_tree <- chain_of_depth(60000L, left_level)
  input <- as.call(list(structure("exp", some_attribute = deep_tree), 1))
  expect_error(simplify_eml(input), "vocabulary")
  expect_error(simplify_native(input), "vocabulary")
})

test_that("the depth check runs no methods of classed input", {
  # Registered, not just defined here, so dispatch from the package sees
  # them. The class name is unique to this test.
  for (generic in c("length", "[[", "as.vector", "as.list")) {
    registerS3method(generic, "emlr_test_trap", function(x, ...) {
      stop("a method ran")
    }, envir = baseenv())
  }
  trap <- function(x) structure(x, class = "emlr_test_trap")
  for (input in list(
    trap(expression(a)), trap(call("f", 1)), trap(list(1)), trap(1),
    call("-", trap(1))
  )) {
    expect_error(.check_tree_depth("caller", input), NA)
  }
})

test_that("the depth check itself does not overflow on a very deep tree", {
  # Only the check runs here, never an entry point: were the limit broken,
  # one of those could abort R at this depth. The expression vector needs
  # its own case, since as.vector() copies its elements recursively.
  skip_on_cran()
  deep_tree <- chain_of_depth(60000L, left_level)
  expression_vector <- vector("expression", 1L)
  expression_vector[[1L]] <- deep_tree
  for (input in list(deep_tree, call("log", deep_tree), expression_vector)) {
    expect_match(
      grammar_error_message(.check_tree_depth("caller", input)),
      "caller: `expr` is nested more than 1000 levels deep", fixed = TRUE
    )
  }
})
