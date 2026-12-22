# Test catalog

Specific test cases with expected values. Use these to write `testthat`
expectations directly. Numeric tolerances are 1e-8 unless stated otherwise.

---

## T1. Operator (`eml`)

| Input         | Expected                       | Notes |
|---------------|--------------------------------|-------|
| `eml(1, 1)`   | `exp(1) - log(1)` = e ≈ 2.718  | log(1) = 0 |
| `eml(0, 1)`   | `exp(0) - log(1)` = 1          |       |
| `eml(1, 0)`   | `Inf - (-Inf)` = +Inf          | extended reals |
| `eml(0, 0)`   | `1 - (-Inf)` = +Inf            |       |
| `eml(-Inf, e)`| `0 - 1` = -1                   | the trick for -1 |
| `eml(1i, 1)`  | `cos(1) + i*sin(1)`            | complex exp |
| `eml(0, -1)`  | `1 - i*pi`                     | principal branch of log(-1) |

---

## T2. Catalog identities (numeric values)

For each, evaluate at the given `vars` and check the value.

| Catalog name | Expression form                                | Vars         | Expected         |
|--------------|-----------------------------------------------|--------------|------------------|
| one          | `1`                                           | —            | 1                |
| e            | `eml(1, 1)`                                   | —            | exp(1)           |
| zero         | `eml(1, eml(eml(1, 1), 1))`                   | —            | 0                |
| neg_one      | (see canonical form in catalog)               | —            | -1               |
| two          | `tree_add(1, 1)`                              | —            | 2                |
| i            | (see catalog)                                 | —            | 0+1i             |
| pi           | (see catalog)                                 | —            | π ≈ 3.14159      |
| exp          | `eml(x, 1)`                                   | x = 0.5      | exp(0.5)         |
| log          | `eml(1, eml(eml(1, x), 1))`                   | x = 2        | log(2)           |
| minus        | (see catalog)                                 | x = 3        | -3               |
| add          | (see catalog)                                 | x=2, y=3     | 5                |
| sub          | (see catalog)                                 | x=5, y=2     | 3                |
| mul          | (see catalog)                                 | x=2, y=3     | 6                |
| div          | (see catalog)                                 | x=6, y=2     | 3                |
| pow          | (see catalog)                                 | x=2, y=3     | 8                |
| sqrt         | (see catalog)                                 | x = 16       | 4                |
| sin          | (see catalog)                                 | x = π/6      | 0.5              |
| cos          | (see catalog)                                 | x = π/3      | 0.5              |
| sin          | (see catalog)                                 | x = 0        | 0                |
| cos          | (see catalog)                                 | x = 0        | 1                |

For real-valued expected outputs, use `eml_eval(..., real = TRUE,
tol = 1e-8)`. The imag residue should be well below 1e-8 for all of
these — if it isn't, the principal-branch handling has a bug.

---

## T3. K (node count) and RPN

| Expression                            | Expected K | Expected RPN              |
|---------------------------------------|------------|---------------------------|
| `1`                                   | 1          | `"1"`                     |
| `quote(x)` (just a name)              | 1          | `"x"`                     |
| `quote(eml(x, 1))`                    | 3          | `"x 1 E"`                 |
| `quote(eml(1, 1))`                    | 3          | `"1 1 E"`                 |
| `quote(eml(1, eml(eml(1, x), 1)))`    | 7          | `"1 1 x E 1 E E"`         |

The K=7 case is the headline — that's the paper's example.

---

## T4. Depth

| Expression                            | Expected depth |
|---------------------------------------|----------------|
| `1`                                   | 0              |
| `quote(eml(x, 1))`                    | 1              |
| `quote(eml(1, eml(1, x)))`            | 2              |
| `quote(eml(1, eml(eml(1, x), 1)))`    | 3              |

---

## T5. Bytecode equivalence

Parameterised test: for every catalog entry `e`, for every `vars` table
in T2:

```r
v_eval <- eml_eval(e, vars)
v_bc   <- run_bytecode(compile_eml(e), vars)
expect_equal(v_eval, v_bc, tolerance = 1e-12)
```

Plus 100 random trees from a generator with depths 1-5 and 1-3 free
variables, evaluated on random complex vectors of length 1, 100, 10000.

---

## T6. Bytecode structure

For `quote(eml(1, eml(eml(1, x), 1)))`:

```r
bc <- compile_eml(quote(eml(1, eml(eml(1, x), 1))))
expect_equal(length(bc$ops), 7)            # 7 instructions
expect_equal(bc$consts, c(1+0i))            # one unique const
expect_equal(bc$vars, "x")                  # one variable
# Opcodes (LIT=0, VAR=1, EML=2):
#   LIT(1), LIT(1), VAR(x), EML, LIT(1), EML, EML
expect_equal(bc$ops, c(0L, 0L, 1L, 2L, 0L, 2L, 2L))
expect_equal(bc$args, c(1L, 1L, 1L, 0L, 1L, 0L, 0L))  # all LITs point to const idx 1
```

---

## T7. Pattern matcher (`match_eml`)

| expr                          | pattern                       | Expected                        |
|-------------------------------|-------------------------------|---------------------------------|
| `quote(eml(1, x))`            | `quote(eml(1, `_x`))`          | `list(`_x` = quote(x))`         |
| `quote(eml(1, x))`            | `quote(eml(`_x`, 1))`          | NULL                            |
| `quote(eml(x, x))`            | `quote(eml(`_x`, `_x`))`       | `list(`_x` = quote(x))`         |
| `quote(eml(x, y))`            | `quote(eml(`_x`, `_x`))`       | NULL (binding conflict)         |
| `1`                           | `1`                           | `list()` (matches with no bindings) |
| `quote(x)`                    | `quote(`_a`)`                  | `list(`_a` = quote(x))`         |
| `quote(eml(eml(1, x), 1))`    | `quote(eml(eml(1, `_a`), 1))`  | `list(`_a` = quote(x))`         |

---

## T8. Simplifier — single rules

| Input                                              | `simplify_native` output  | Rule |
|----------------------------------------------------|---------------------------|------|
| `quote(eml(x, 1))`                                 | `quote(exp(x))`           | N1   |
| `quote(eml(1, 1))`                                 | `exp(1)` numerically      | N2   |
| `quote(eml(1, eml(eml(1, x), 1)))`                 | `quote(log(x))`           | N3   |
| `quote(eml(log(a), exp(b)))`                       | `quote(a - b)`            | N4   |
| `quote(eml(log(x), 1))`                            | `quote(x)`                | N5   |

---

## T9. Simplifier — full catalog

For every entry in `eml_catalog()`:

```r
canon  <- catalog[[name]]
simp   <- simplify_native(canon)
expect_equal(deparse(simp), expected_native[[name]])
```

Where `expected_native` is the table from SPEC §5.2.

This is the package's single most important correctness test. If any
catalog entry doesn't simplify to its expected base-R form, either:
- the canonical EML construction is wrong, or
- a simplifier rule is missing, or
- a simplifier rule has a bug (most likely)

Use `simplify_native(canon, trace = TRUE)` to see which rules fire and
in what order. Compare to the expected derivation chain in the paper
(Fig. 1) or in `reference/emlR-v1/R/03_identities.R`.

---

## T10. Simplifier idempotence

For every catalog entry:

```r
once  <- simplify_native(catalog[[name]])
twice <- simplify_native(once)
expect_identical(once, twice)
```

A non-idempotent simplifier signals a non-confluent rule set. Don't
weaken the test — fix the rules.

---

## T11. Master formula structure

```r
expect_equal(master_n_params(1), 4)            # 5*2 - 6 = 4
expect_equal(master_n_params(2), 14)
expect_equal(master_n_params(3), 34)
expect_equal(master_n_params(4), 74)

m <- build_master(1)
# Should have 4 free symbols: alpha_1, beta_1, alpha_2, beta_2
expect_setequal(all.vars(m),
                c("x", "alpha_1", "beta_1", "alpha_2", "beta_2"))
```

---

## T12. Master formula selectors

```r
# Selector for exp(x) at depth 1. As shipped the selectors are named
# theta_for_exp() / theta_for_log() and return a FLAT numeric vector
# (length master_n_params(depth)), unpacked via unpack_master_params().
par_exp <- unpack_master_params(theta_for_exp(), 1)
expr <- build_master(1)
val <- eml_eval(expr, c(par_exp, list(x = 2)))
expect_equal(Re(val), exp(2), tolerance = 1e-10)

# Selector for log(x) at depth 3 (paper Eq. 5 wired into master)
par_log <- unpack_master_params(theta_for_log(), 3)
expr <- build_master(3)
val <- eml_eval(expr, c(par_log, list(x = 5)))
expect_equal(Re(val), log(5), tolerance = 1e-10)
```

---

## T13. Gradient correctness

For a depth-2 master formula at random parameter values:

```r
expr <- build_master(2)
par  <- runif(master_n_params(2), -1, 1)
xs   <- runif(20, 0.5, 5)

# Analytic gradient via Deriv
g_analytic <- compute_master_gradient(expr, par, xs)

# Numerical gradient via finite differences
eps <- 1e-6
g_numeric <- numeric(length(par))
for (i in seq_along(par)) {
  par_p <- par; par_p[i] <- par_p[i] + eps
  par_m <- par; par_m[i] <- par_m[i] - eps
  loss_p <- mean((Re(eml_eval(expr, c(unpack_master_params(par_p, 2),
                                      list(x = xs)))) - log(xs))^2)
  loss_m <- mean((Re(eml_eval(expr, c(unpack_master_params(par_m, 2),
                                      list(x = xs)))) - log(xs))^2)
  g_numeric[i] <- (loss_p - loss_m) / (2 * eps)
}

expect_equal(g_analytic, g_numeric, tolerance = 1e-5)
```

---

## T14. SR recovery of log(x)

The paper's headline demo. Run with multiple seeds:

```r
xs <- seq(0.5, 5, length.out = 30)
ys <- log(xs)

successes <- 0
for (seed in 1:10) {
  fit <- eml_fit(xs, ys, depth = 3, parameterization = "simplex",
                 method = "L-BFGS-B", maxit = 1000, n_restarts = 1,
                 seed = seed)
  if (fit$snap_mse < 1e-20) successes <- successes + 1
}

# Paper reports ~25% success rate at depth 3 from random init.
# With L-BFGS-B and analytic gradients, expect at least 30%.
expect_gte(successes, 3)

# With n_restarts = 10, expect at least 8/10 runs to succeed.
fit_robust <- eml_fit(xs, ys, depth = 3, n_restarts = 10, seed = 42)
expect_lt(fit_robust$snap_mse, 1e-20)
```

The `n_restarts = 10` test is the production check. The single-restart
test is informational and may be flaky on different hardware/RNG.

---

## T15. v1 compatibility

Run the unmodified `reference/emlR-v1/tests/test_eml.R` against v2 with
the compat shim loaded. All assertions must pass. The script's `eml_K`
calls will return different numeric values (paper-K vs leaf-K); fix
either:
- update the v1 script to use `eml_leafcount` for the old behaviour, or
- accept that v1 tests fail on K and document the change in NEWS.md.

Prefer the second approach: the v1 K was wrong, document the correction.

---

## T16. Grammar-violation diagnostics

`tests/testthat/test-grammar-errors.R`. Every entry point that rejects a
non-EML input (`eml_eval`, `compile_eml`, `eml_K`, `eml_depth`,
`eml_rpn`, `eml_leafcount`) raises one error format:

```
<caller>: `expr` is not an EML expression.
Offending subexpression: <first violation, pre-order left to right>
<reason, with a fix where one exists>
```

| Input                          | Reason must contain                                   |
|--------------------------------|-------------------------------------------------------|
| `eml(-x, 1)`                   | `tree_minus(quote(x))`                                |
| `eml(-x, 1)`, caveat           | `equals -x only where log(exp(x)) = x`                |
| `eml(-x, 1)`, exact route      | `vars = list(neg_x = -x)`                             |
| `eml(-x, 1)`, `eml(-(x+1), 1)` | exact route before `tree_minus(`                      |
| `eml(1, -y)`                   | `bind -y as a new variable`, `vars = list(neg_y = -y)` |
| `eml(-neg_x, 1)`               | `vars = list(neg_neg_x = -neg_x)`                     |
| ``eml(-`my var`, 1)``, `eml(-(x + 1), 1)` | `neg_value` as the variable name           |
| `eml(-x, 1)` via the 4 inspectors | `tree_minus(quote(x))` and caveat; no `vars`, no exact route |
| `eml(-x, 1)` via `compile_eml` | `vars = list(neg_x = -x)`                             |
| ``eml(-`my var`, 1)``          | ``tree_minus(quote(`my var`))`` (backticks kept)      |
| `eml(-(x + 1), 1)`             | `with tree_minus().` (no spliced fix)                 |
| `eml(-tree_sin(x), 1)`         | `with tree_minus().` (too long to splice)             |
| `eml(-tree_sin(x), 1)`         | offending line ends ` ...`                            |
| `eml(1i, x)` as operand        | no spliced fix (deparses to binary `0+1i`)            |
| `eml(+x, 1)`                   | ``drop the `+` ``                                     |
| `call("-", quote(expr = ))`, `eml(+<missing>, 1)`, `-(<missing>)`, `-(-<missing>)`, `-(+<missing>)`, `-+(<missing>)` via `eml_eval`, `compile_eml`, `eml_K` | the shared message, no raw error; ``Unary `-` is missing its operand.``, or `` `+` `` where the sign nearest the empty symbol is `+`; no `vars`, no `tree_minus` |
| `eml(-f(a = ), 1)`, `eml(-(f(a = )), 1)`, `eml(-x$f(a = ), 1)` typed as source, and a function object as head built with `as.call()`, via `eml_eval`, `compile_eml`, `eml_K` | the negation advice in one reason line, not "missing its operand"; `eml(+f(a = ), 1)` is told to drop the `+` |
| `eml(-(1), 1)`, `eml(-(-1), 1)`, `eml(+(1), 1)`, `eml(-((1)), 1)`, `eml(-(-(1)), 1)`, `eml(-(+(1)), 1)` | `Parentheses ... even around a literal`, no `tree_minus` |
| `eml(--1, 1)`, `eml(---1, 1)`  | `A literal takes one sign at most`, no `tree_minus`   |
| `eml(-(x), 1)`                 | `neg_x = -(x)` (quoted as written), `tree_minus(quote(x))` |
| `eml(-((x)), 1)`               | `neg_x = -((x))` (quoted as written), `tree_minus(quote(x))`; via `eml_K`, `tree_minus(quote(x))` |
| `eml(-(-x), 1)`                | `in place of -(-x)` (quoted as written), no `--x`     |
| `eml(-"a", 1)` via `eml_eval` | no `vars` route; `with tree_minus().`               |
| `-NULL`, `-list()`, `-mean`, `-""`, `-c("a", "b")`, `-as.roman(c(1, 2))`, bare and in `(`, via `eml_eval`, `compile_eml`, `eml_K` | the operand's own reason; no `vars`, no `tree_minus` |
| `eml(-TRUE, 1)`, `eml(-c(1, 2), 1)` | `eml_eval`: exact route (`vars = list(neg_value = -TRUE)`), no `tree_minus`; `eml_K`: the operand's own reason |
| `` eml(-`a<U+2028>b`, 1) `` (UTF-8) | generic exact route: its deparse does not parse    |
| `-((-1)^2)` built with the number -1, `-(x * 1/3)` and `-(x * -0)` built with the numbers 1/3 and -0 | generic exact route: the deparse means another value (`-(-1^2)` is 1; 1/3 is rounded; -0 becomes 0) |
| `-(x + 1)` built without `(`, `-(x + 1i)`, `-f(-2.5)` | exact route kept; following it gives the negation's value |
| `-(x * -as.roman(5))`, `-(x * (2147483647L + 1L))`, `-(array(1, 1) - matrix(1))` built with those values | shared message from `eml_eval`, `compile_eml`; no warning, and no raw error where the fold fails (`non-conformable arrays`); a class's `Ops` method never runs |
| `eml(1, eml(x + 1, 1))`        | names `x + 1`, ``Calls to `+` ``                      |
| `+ - * / ^` (binary)           | `tree_add/sub/mul/div/pow() builds`                   |
| `exp log sqrt sin cos` (unary) | `tree_exp/ln/sqrt/sin/cos() builds`                   |
| `log(x, 2)`, `tan(x)`          | no constructor; `eml_catalog() lists EML constructions` |
| `call("eml", 1, 2, 3)`         | `eml() takes exactly 2 arguments; ... has 3.`         |
| `eml(x, )`                     | names `eml(x, )`, `eml() is missing an argument`      |
| `eml(y = 2, x = 0)`            | `eml() arguments must be positional`                  |
| `eml((x), 1)`                  | `Parentheses are not part of the EML grammar`         |
| `emlR::eml(x, 1)`              | `drop the namespace prefix`                           |
| `f()(x)`, `` `a b`(1)(2) ``    | ``The call head `f()` ``; backticks escaped: `` `\`a b\`(1)` `` |
| a head call named ``a`b``      | backslashes doubled before backticks: `` `\`a\\\`b\`(1)` `` |
| a head call cut inside deparse's `` \` `` | the cut's lone backslash shows doubled, before the ` ...` marker |
| `call("eml", "x", 1)`, `"x"`   | `use eml_var("x") instead`                            |
| ``"`my var`"``                 | `use eml_var("my var") instead`                       |
| `"eml(x, 1)"`                  | `parse it with str2lang("eml(x, 1)")`                 |
| `""`, `"1 +"`                  | `use eml_var() for a variable name` (neutral)         |
| `NA_character_`, also as a child or under unary `-` | `NA_character_ is a missing string`; no `eml_var()` or `tree_minus()` fix |
| `parse(text = "eml(x, 1)")`    | `pass its element instead, e.g. expr[[1]]`            |
| `expression()`, length-2 parse | `is a container, not a call`; no `expr[[1]]`          |
| `call("eml", c(1, 2), 1)`      | `this one has length 2`                               |
| `mean`                         | ``An object of class `function` cannot appear``       |
| class `c("a\nb", <100 z>)`     | escaped, cut: `` `a\nb/zz...` ``, three-line format  |

Plus:
- **Accepted set:** every entry of a valid table passes `is_eml_expr()`.
  Every entry of an invalid table fails it and still yields a node from
  the walker, including an offending `NULL`. `is_eml_expr()` is defined
  by that same walker, so there is no second encoding to pin. The
  invalid table includes parentheses around a literal (`eml(-(1), 1)`,
  `eml((1), 1)`) and around a whole valid tree (`(eml(1, 1))`). No test
  covers the removal of the `(` binding from `eml_eval()` (`9a6dde6`):
  the walker rejects every `(` before evaluation, so the binding cannot
  be observed (putting it back fails 0 tests).
- **Executable fixes:** the `tree_minus(quote(x))` text from the
  `eml(-x, 1)` message evaluates to a tree equal to `exp(-2)` at `x = 2`.
  `.tree_minus_fix()` is tested directly on a plain symbol, a
  non-syntactic name, a nested `eml()` and `tree_ln`. Each fix parses to
  a valid tree equal to `-operand` at 0.7. The `str2lang(...)` and
  `expr[[1]]` fixes yield valid trees.
- **`tree_minus` domain:** the caveat's values are pinned:
  `tree_minus(1e-20) = 0`, `tree_minus(710) = -Inf`,
  `tree_minus(-800) = Inf`, and `Im(tree_minus(4i)) = 2*pi - 4`.
- **Constructor table:** every entry resolves to an existing function
  with the arity it is keyed on, and all ten mapped heads are checked.
- **Named and missing arguments:** `eml_eval`, `compile_eml` and `eml_K`
  reject `eml(y = 2, x = 0)` with the positional reason. A head-slot
  tag (`names(x) <- c("h", "", "")`) is not an argument name: that
  node is valid, and eval and bytecode agree on it.
- **Same node everywhere:** all six entry points report the same
  `Offending subexpression:` line for multi-violation inputs. This
  includes a nested named node, `eml(1, eml(y = 2, x = 0))`, and a
  nested missing argument, `eml(1, eml(x, ))`. Without that, the
  inspectors would report them differently from the gate.
- **`eval()` hint:** `eml_eval` adds it only when the whole input is a
  non-EML call. It is left out for a nested violation, a malformed
  `eml()`, a parenthesised input, and a top-level unary `-x` or `+x`.
- **Bounded output:** a 1000-row data frame deparses to one line of
  fewer than 120 characters. A 5000-character head name keeps the
  message under 600 characters and shows a balanced "`aaa...`" label.
  A head name with a newline keeps the three-line format. The label's
  60-character bound applies after escaping and cuts on whole escapes:
  80 `"\001"` characters show as fifteen `\001` escapes, and a `\n` that
  would end at column 61 is dropped whole, not split.
- **Format characters** (UTF-8 locales only): U+202E in a head name
  shows as `<U+202E>` in the label and on the offending line, 80 U+200B
  show as seven whole `<U+200B>` in both (the offending line is pinned
  exactly, 61 characters with its marker), and neither reaches a code
  hint. The
  exact route from `eml_eval` and `compile_eml` falls back to its
  generic wording for a U+202E name, which the parser rejects, and for a
  U+200B name, which parses back, so only the format-character check
  withholds it. The `tree_minus()` fix is withheld for the U+200B name
  too.
- **Invalid encoding** (UTF-8 locales only): a symbol with the byte
  `0xe9` keeps the shared message, and the offending line shows the
  node with that byte as `<e9>`, whether the symbol is the operand of
  `-`, the call head, a leaf two levels down, or an argument tag
  (`` eml(`caf<e9>` = 1, 2) ``). In a node of
  depth 6000 the re-encoding overflows, and `.deparse_short()` falls back
  to the `<cannot be deparsed ...>` placeholder (skipped on CRAN).
- **Deep operand:** `.tree_minus_fix()` returns `NULL` for a valid operand
  of depth 6000 instead of leaking the walker's "node stack overflow"
  (skipped on CRAN).
- **Depth limit:** all eight functions reject depth 1001; all but
  `simplify_native()` are tested to accept depth 1000. A depth-6000 tree is
  rejected cleanly behind `log()`, a unary minus, a call head, an `eml()`
  with a missing argument, a list, an expression vector, a classed call, a
  function body and an attribute. The check runs no methods of classed
  input. `simplify_native()` reports running out of stack in its own words.

---

## How to run

```r
# From package root
devtools::test()                    # all tests
devtools::test_active_file()        # current file only

# Or from the command line
R CMD check --as-cran .
```

CI is out of scope for v2.0.0 but a `.github/workflows/R-CMD-check.yaml`
following the standard r-lib template would be appropriate later.
