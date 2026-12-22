# --- 4a. match_eml -----------------------------------------------------------

test_that("match_eml: literal-vs-literal match returns empty bindings", {
  expect_identical(match_eml(1, 1), list())
  expect_identical(match_eml(quote(x), quote(x)), list())
})

test_that("match_eml: literal-vs-mismatched-literal returns NULL", {
  expect_null(match_eml(1, 2))
  expect_null(match_eml(quote(x), quote(y)))
})

test_that("match_eml: simple metavar binds", {
  out <- match_eml(quote(x), quote(`_a`))
  expect_equal(out, list(`_a` = quote(x)))

  out <- match_eml(quote(eml(1, x)), quote(eml(1, `_x`)))
  expect_equal(out, list(`_x` = quote(x)))
})

test_that("match_eml: shape mismatch returns NULL", {
  expect_null(match_eml(quote(eml(1, x)), quote(eml(`_x`, 1))))
  expect_null(match_eml(quote(eml(1, x)), quote(exp(`_x`))))
  expect_null(match_eml(1, quote(eml(`_x`, 1))))
})

test_that("match_eml: linear repeated metavar binding", {
  out <- match_eml(quote(eml(x, x)), quote(eml(`_x`, `_x`)))
  expect_equal(out, list(`_x` = quote(x)))

  expect_null(match_eml(quote(eml(x, y)), quote(eml(`_x`, `_x`))))
})

test_that("match_eml: nested patterns", {
  out <- match_eml(
    quote(eml(eml(1, x), 1)),
    quote(eml(eml(1, `_a`), 1))
  )
  expect_equal(out, list(`_a` = quote(x)))

  # The whole paper-Eq.5 shape
  out <- match_eml(
    quote(eml(1, eml(eml(1, y), 1))),
    quote(eml(1, eml(eml(1, `_x`), 1)))
  )
  expect_equal(out, list(`_x` = quote(y)))
})

test_that("match_eml: pattern with named function symbol", {
  out <- match_eml(
    quote(eml(log(a), exp(b))),
    quote(eml(log(`_x`), exp(`_y`)))
  )
  expect_equal(out, list(`_x` = quote(a), `_y` = quote(b)))
})

# --- 4b. simplify_eml --------------------------------------------------------

test_that("simplify_eml folds constant-only expressions", {
  # eml(1, 1) = e
  out <- simplify_eml(quote(eml(1, 1)))
  expect_true(is.complex(out) || is.numeric(out))
  expect_equal(Re(out), exp(1), tolerance = 1e-12)
})

test_that("simplify_eml leaves expressions with free variables", {
  expect_identical(simplify_eml(quote(eml(x, 1))), quote(eml(x, 1)))
  expect_identical(
    simplify_eml(quote(eml(1, eml(eml(1, x), 1)))),
    quote(eml(1, eml(eml(1, x), 1)))
  )
})

test_that("simplify_eml folds constant subtrees inside variable contexts", {
  # eml(x, eml(1, 1)) -> eml(x, e)
  out <- simplify_eml(quote(eml(x, eml(1, 1))))
  expect_true(is.call(out))
  expect_identical(out[[1L]], as.name("eml"))
  expect_identical(out[[2L]], quote(x))
  expect_equal(Re(out[[3L]]), exp(1), tolerance = 1e-12)
})

test_that("simplify_eml is idempotent", {
  inputs <- list(
    quote(eml(1, 1)),
    quote(eml(x, 1)),
    quote(eml(1, eml(eml(1, x), 1))),
    quote(eml(x, eml(1, 1)))
  )
  for (e in inputs) {
    once <- simplify_eml(e)
    twice <- simplify_eml(once)
    expect_identical(once, twice)
  }
})

test_that("simplify_eml is idempotent on every catalog entry", {
  # Mirror the simplify_native idempotence sweep (test-identities.R) so the
  # strict, SR-facing (I5) mode's idempotence is pinned on the deep
  # compound trees (sin/cos/pi/i/div/pow), not just the four hand-picked
  # inputs above.
  catalog <- eml_catalog()
  for (nm in names(catalog)) {
    once <- simplify_eml(catalog[[nm]])
    twice <- simplify_eml(once)
    expect_identical(twice, once)
  }
})

# --- 4c. simplify_native single rules ---------------------------------------

test_that("N1: eml(_x, 1) -> exp(_x)", {
  expect_identical(simplify_native(quote(eml(x, 1))), quote(exp(x)))
  expect_identical(simplify_native(quote(eml(y, 1))), quote(exp(y)))
})

test_that("N2: eml(1, 1) -> exp(1) (folded to numeric e)", {
  out <- simplify_native(quote(eml(1, 1)))
  # After fold: complex/numeric e
  expect_true(is.complex(out) || is.numeric(out))
  expect_equal(Re(out), exp(1), tolerance = 1e-12)
})

test_that("N3: eml(1, eml(eml(1, _x), 1)) -> log(_x)  [headline]", {
  expect_identical(
    simplify_native(quote(eml(1, eml(eml(1, x), 1)))),
    quote(log(x))
  )
})

test_that("N4: eml(log(_x), exp(_y)) -> _x - _y", {
  expect_identical(
    simplify_native(quote(eml(log(a), exp(b)))),
    quote(a - b)
  )
})

test_that("N5: eml(log(_x), 1) -> _x", {
  expect_identical(
    simplify_native(quote(eml(log(x), 1))),
    quote(x)
  )
})

test_that("simplify_native is idempotent on the headline forms", {
  inputs <- list(
    quote(eml(x, 1)),
    quote(eml(1, eml(eml(1, x), 1))),
    quote(eml(log(a), exp(b))),
    quote(eml(log(x), 1))
  )
  for (e in inputs) {
    once <- simplify_native(e)
    twice <- simplify_native(once)
    expect_identical(once, twice)
  }
})

# --- 4d. input validation -- security regression ----------------------------
#
# .complex_fold_env / eml_eval previously evaluated any closed subtree
# in baseenv(), so `simplify_native(quote(eml(system("...”), 1)))`
# silently executed the shell command. The fix is two-fold: an
# is_eml_expr / safe-heads guard at every entry point, and a
# parent=emptyenv() restricted eval env. These tests pin the closure.

test_that("simplify_native rejects calls to disallowed heads", {
  bad <- quote(eml(system("echo X", intern = FALSE), 1))
  expect_error(simplify_native(bad), "vocabulary")
})

test_that("simplify_eml rejects calls to disallowed heads", {
  bad <- quote(eml(system("echo X", intern = FALSE), 1))
  expect_error(simplify_eml(bad), "vocabulary")
})

test_that("simplify_native still accepts re-application of its own output", {
  once <- simplify_native(quote(eml(1, eml(eml(1, x), 1))))
  twice <- simplify_native(once)
  expect_identical(once, twice)
})

test_that("simplify_native accepts unary minus on a literal", {
  expect_silent(simplify_native(quote(eml(0, -1))))
})

# --- 4e. unsound-rewrite guards (B-NEG-POW, B-LOG-EXP-WRAP, B-CONSTPLUS-OF) ---
#
# These rules previously fired without checking the runtime domain of
# their bound metavariables, producing simplified expressions that
# evaluated wrong (NaN, branch-wrap loss, or overflow). The new
# guards refuse to fire on values that would violate I3.

test_that("C-exp-mul-log refuses to collapse exp(0.5 * log(-4))", {
  smp <- simplify_native(quote(exp(0.5 * log(-4))))
  expect_false(identical(smp, quote(`-4`^0.5)))
  expect_false(identical(smp, call("^", -4, 0.5)))
  expect_equal(as.complex(eval(smp, list())),
    as.complex(0 + 2i),
    tolerance = 1e-12
  )
})

test_that("C-log-exp refuses to drop wrap when |Im| > pi", {
  smp <- simplify_native(quote(log(exp(0 + 4i))))
  expect_false(identical(smp, quote(0 + 4i)))
  expect_equal(as.complex(eval(smp, list())),
    as.complex(log(exp(0 + 4i))),
    tolerance = 1e-12
  )
})

test_that("C-exp-const-plus-log refuses to lift exp(_C) when _C overflows", {
  smp <- simplify_native(quote(exp(710 + log(x))))
  expect_identical(smp, quote(exp(710 + log(x))))
  expect_equal(eval(smp, list(x = 1e-310)),
    eval(quote(exp(710 + log(x))), list(x = 1e-310)),
    tolerance = 1e-12
  )
})

test_that("log-combine is not applied to an exposed log difference (I3)", {
  # tree_sub(tree_ln(a), tree_ln(b)) collapses to log(a) - log(b) with no
  # enclosing exp. A bare log(a) - log(b) -> log(a / b) rewrite would lose
  # 2*pi*i whenever arg(a) - arg(b) leaves (-pi, pi], silently disagreeing
  # with eml_eval. The simplifier must leave the difference intact.
  e <- tree_sub(tree_ln("a"), tree_ln("b"))
  smp <- simplify_native(e)
  expect_false(identical(smp, quote(log(a / b))))

  # Each argument is individually in the principal range; only the joint
  # arg(a) - arg(b) = 3*pi/2 leaves it, so the difference is the only safe
  # form. simplify_native must agree with eml_eval here.
  a <- exp(1i * 3 * pi / 4)
  b <- exp(-1i * 3 * pi / 4)
  expect_equal(
    as.complex(eval(smp, list(a = a, b = b))),
    eml_eval(e, list(a = a, b = b)),
    tolerance = 1e-9
  )
})

test_that("log-combine still collapses when wrapped by an absorbing exp", {
  # tree_mul / tree_div reach x*y / x/y precisely because the log sum/diff
  # sits inside an outer exp that discards the 2*pi*i ambiguity. That path
  # must keep working after the exposed-difference fix above.
  expect_identical(simplify_native(tree_mul("x", "y")), quote(x * y))
  expect_identical(simplify_native(tree_div("x", "y")), quote(x / y))
})

test_that("matcher tolerance is opt-in: 1e-13 does not match literal 0", {
  expect_identical(
    simplify_native(quote(eml(1e-13, x))),
    quote(eml(1e-13, x))
  )
  expect_identical(
    simplify_native(quote(eml(x, 1 + 5e-13))),
    quote(eml(x, 1.0000000000005))
  )
})

# --- malformed eml() nodes ---------------------------------------------------

test_that("both simplifiers reject malformed eml() nodes", {
  # input, the node the error must name, the reason it must give
  malformed_cases <- list(
    list(quote(eml(y = x, x = 1)), "eml(y = x, x = 1)", "positional"),
    list(quote(eml(y = 2, x = 0)), "eml(y = 2, x = 0)", "positional"),
    list(quote(eml(x, y = 1)), "eml(x, y = 1)", "positional"),
    list(quote(eml(x, )), "eml(x, )", "missing an argument"),
    list(quote(eml(, 1)), "eml(, 1)", "missing an argument"),
    list(quote(eml(x)), "eml(x)", "this call has 1"),
    list(quote(eml(x, 1, 2)), "eml(x, 1, 2)", "this call has 3"),
    list(quote(eml(1, eml(y = 2, x = z))), "eml(y = 2, x = z)", "positional"),
    # Behind base-R heads, which are fine here and must not be blamed.
    list(quote(exp(eml(y = x, x = 1))), "eml(y = x, x = 1)", "positional"),
    list(
      quote(eml(log(x), eml(y = 1, x = 2))), "eml(y = 1, x = 2)", "positional"
    ),
    # The first of two, left to right.
    list(quote(eml(eml(x), eml(1, 2, 3))), "eml(x)", "this call has 1")
  )
  simplifiers <- list(
    simplify_eml = simplify_eml, simplify_native = simplify_native
  )
  for (case in malformed_cases) {
    for (caller in names(simplifiers)) {
      message_lines <- strsplit(
        tryCatch(
          {
            simplifiers[[caller]](case[[1L]])
            "no error"
          },
          error = conditionMessage
        ),
        "\n",
        fixed = TRUE
      )[[1L]]
      expect_identical(message_lines[1:2], c(
        paste0(caller, ": `expr` is not an EML expression."),
        paste("Offending subexpression:", case[[2L]])
      ))
      expect_match(message_lines[3L], case[[3L]], fixed = TRUE)
    }
  }
})

test_that("the malformed-node guard leaves other accepted input alone", {
  # A named argument of another function, and a tag on the head slot,
  # are not named eml() arguments.
  expect_identical(
    simplify_native(quote(log(eml(x, 1), base = 2))),
    quote(log(exp(x), base = 2))
  )
  head_tagged <- stats::setNames(quote(eml(x, 1)), c("h", "", ""))
  expect_identical(simplify_native(head_tagged), quote(exp(x)))
  # The security guard still comes first.
  bad <- quote(eml(y = system("true"), x = 1))
  expect_error(simplify_eml(bad), "vocabulary")
  expect_error(simplify_native(bad), "vocabulary")
})

test_that("simplify_native reports running out of stack in its own words", {
  # Within the depth limit, but rule N6 doubles the depth of this chain.
  skip_on_cran()
  deep_tree <- quote(x)
  for (level in seq_len(900L)) {
    deep_tree <- call("eml", 0, deep_tree)
  }
  expect_error(
    simplify_native(deep_tree),
    "simplify_native: `expr` is too deep to simplify", fixed = TRUE
  )
  # Any other error passes through unchanged.
  expect_error(.report_overflow("caller", stop("other")), "^other$")
})

test_that("the simplifiers reject a call in head position", {
  # Its deparsed head used to pass for the name `exp`.
  expect_error(simplify_eml(quote(exp()(x))), "vocabulary")
  expect_error(simplify_native(quote(eml()(x, 1))), "vocabulary")
})

test_that("simplify_eml folds nodes that hold signed literals or base-R calls", {
  # `-1` parses to the call `-`(1), which the fold must be able to evaluate.
  for (expr in list(
    quote(eml(-1, 1)), quote(eml(1, -1)), quote(eml(-Inf, exp(1))),
    quote(eml(-2, eml(+3, -4)))
  )) {
    folded <- simplify_eml(expr)
    expect_true(is_eml_const(folded))
    expect_equal(folded, as.complex(eval(expr, .complex_fold_env())))
  }
  expect_identical(
    simplify_eml(quote(eml(eml(-1, 1), x)))[[3L]], quote(x)
  )
  # Principal branch: log(-1) is i*pi, not NaN.
  expect_equal(simplify_eml(quote(eml(1, -1))), exp(1) - 1i * pi)
  expect_equal(simplify_eml(quote(eml(log(-1), 1))), -1 + 0i)
  expect_equal(simplify_eml(quote(eml(sin(1), 1))), exp(sin(1)) + 0i)
  # Not foldable: kept, not an error.
  expect_identical(
    simplify_eml(quote(eml(log(8, 2), 1))), quote(eml(log(8, 2), 1))
  )
  # simplify_native() still leaves sin(1) alone.
  expect_identical(simplify_native(quote(sin(1))), quote(sin(1)))
})

test_that("simplify_eml folds powers on the principal branch", {
  # Real `^` gives NaN for these two.
  expect_equal(
    simplify_eml(quote(eml((-8)^(1 / 3), 1))), exp(as.complex(-8)^(1 / 3))
  )
  expect_equal(simplify_eml(quote(eml((-8)^0.5, 1))), exp(sqrt(-8 + 0i)))
  # Integer powers and infinite bases stay real.
  expect_equal(simplify_eml(quote(eml((-2)^2, 1))), exp(4) + 0i)
  expect_identical(simplify_eml(quote(eml(1, Inf^2))), complex(
    real = -Inf, imaginary = 0
  ))
  # simplify_native() still keeps the power, on the literal base -8.
  expect_identical(
    simplify_native(quote(eml((-8)^0.5, 1))),
    call("exp", call("^", -8, 0.5))
  )
})
