# Implicit invariants — `gglogger`

Scope: The audit covers the core logging machinery in `R/gglogger.R` (`GGLogs`/`GGLog`, `register`, `+` logging, `evaluate`, `stringify`, `gen_code`) and the S7 `+` method wiring in `R/zzz.R`. It is subtle because logs are deparsed syntactic calls stored in mutable reference-class objects shared across plots, while evaluation rebuilds plots by `+`-folding the re-executed logs.

Status legend: **proven** = step-by-step argument from cited lines (plus tests where noted); **argued-only** = argued from cited lines and/or a bounded search, not a proof; **counterexample found** = minimized failing case saved as an `expect_failure` test in `tests/testthat/test-invariants.R`; **unverified** = not established.

| ID | Invariant | Location | Status | Opt-relevant | Evidence |
|---|---|---|---|---|---|
| INV-1 | Extending a plot with `+` does not mutate the parent plot's log list; `p$logs` is not aliased by `q <- p + e2` | `R/gglogger.R:11-24, 96, 109, 152-156; R/zzz.R:9-13, 25-29` | counterexample found | Yes | Counterexample: `p <- ggplot(); q <- p + geom_point()` leaves `length(p$logs$logs) == 2` and `identical(p$logs, q$logs)` true, because the same `GGLogs` reference is assigned (line 153; `R/zzz.R:10`; `R/zzz.R:26`) and mutated in place (`add`, lines 20-24). Passing test `INV-1 log lists are not aliased across derived plots` (uses `expect_failure`). |
| INV-2 | `evaluate(envir)` parses and evaluates every logged code string in `envir` (default `parent.frame()`), so bindings are resolved late in the supplied environment | `R/gglogger.R:26-33, 68-72` | proven | No | Argument: `GGLogs$evaluate` defaults `envir = parent.frame()` (line 26), passes it to each log's `evaluate(envir)` (line 29), and `GGLog$evaluate` runs `eval(parse(text = code), envir = envir)` (lines 68-72); no values are captured before evaluation. Passing test `INV-2 evaluate resolves logged code in supplied environment`. |
| INV-3 | `evaluate()` does not itself append to the log list and attaches the identical `GGLogs` reference (`p$logs <- .self`), not a copy | `R/gglogger.R:26-33, 68-72` | proven | Yes | Argument: `GGLog$evaluate` only parses/evaluates code (lines 68-72) and never touches a `GGLogs`; `GGLogs$evaluate` only lapplies, `Reduce`s with `+`, and assigns `p$logs <- .self` (lines 29-31), with no `add` call. Passing test `INV-3 evaluate preserves and shares the source GGLogs object`. |
| INV-4 | `+` appends exactly one log containing the deparsed (unevaluated) `e2` expression if and only if `e1$logs` is non-NULL; base ggplot2 plots and untouched `e2` helper calls leave no extra logs beyond the syntactic call | `R/gglogger.R:138, 152-156; R/zzz.R:1-31` | proven | No | Argument: the append block in `.add_gg` (lines 152-156), `.add_ggplot` (`R/zzz.R:9-13`), and `.add_theme` (`R/zzz.R:25-29`) is guarded by `if (!is.null(e1$logs))`, while `e2name` comes from `deparse(substitute(e2))` (lines 138, 154; `R/zzz.R:2-6, 18-22`) without evaluating `e2`; a plot from `ggplot2::ggplot` has no `logs`, so nothing is appended. Passing test `INV-4 plus logs exactly one unevaluated call iff e1 has logs`. |
| INV-5 | `register(f, name)` returns non-ggplot results unchanged; for ggplot results it ensures `$logs` exists, appends one log, and appends `"gg_logs"` to the class | `R/gglogger.R:89-113` | proven | No | Argument: wrapper evaluates `p <- f(...)` (line 92) and returns `p` immediately when `!inherits(p, "ggplot")` (lines 93-95); otherwise it initializes `p$logs <- GGLogs$new(logs = list())` if NULL (line 96), builds the logged call (lines 98-108), adds the log (line 109), and appends the class marker (line 110). Passing test `INV-5 register logs ggplot results and passes through others`. |
| INV-6 | `stringify()` indents subsequent logs by two spaces and separates logs with `" +"`; `gen_code(setup)` equals `paste(setup, collapse = "\n")` + `"\n\n"` + `stringify()` + `"\n"` | `R/gglogger.R:35-54, 73-77` | proven | No | Argument: the loop sets `prefix` to `""` only for `i == 1` and `"  "` otherwise, and `suffix` to `" +"` only for `i < length(logs)`, concatenating `prefix`, `GGLog$stringify()` (code collapsed with `"\n"`, lines 73-77), and `suffix`, then `paste(out, collapse = "\n")` (lines 39-44); `gen_code` pastes setup with `"\n"`, then `"\n\n"`, stringify, and `"\n"` (lines 51-53). Passing test `INV-6 stringify and gen_code layout`. |
| INV-7 | Every `GGLogs` produced by gglogger is a left-fold of additive components: the first log evaluates to a ggplot and each later log evaluates to a valid RHS for `+`, so `evaluate()` succeeds | `R/gglogger.R:26-33, 89-113` | counterexample found | No | Counterexample: double-registering a ggplot-producing function yields logs `f(ggplot2::mpg)` and `r1(ggplot2::mpg)`, both of which evaluate to complete plots, so line 30's `Reduce` executes `x + y` with a plot as RHS and fails (`Can't add 'y' to a <ggplot> object`). Passing test `INV-7 logs are a left-fold of additive components for evaluate` (uses `expect_failure`). |

## Details
### INV-1
- Invariant: Extending a plot with `+` does not mutate the parent plot's log list; `p$logs` is not aliased by `q <- p + e2`
- Location: `R/gglogger.R:11-24, 96, 109, 152-156; R/zzz.R:9-13, 25-29`
- Status: **counterexample found**
- Optimization relevance: Yes — any caching or snapshot optimization that treats a plot's log list as immutable is unsound while references alias and are mutated in place.
- Evidence: Counterexample: `p <- ggplot(); q <- p + geom_point()` leaves `length(p$logs$logs) == 2` and `identical(p$logs, q$logs)` true, because the same `GGLogs` reference is assigned (line 153; `R/zzz.R:10`; `R/zzz.R:26`) and mutated in place (`add`, lines 20-24). Passing test `INV-1 log lists are not aliased across derived plots` (uses `expect_failure`).

### INV-2
- Invariant: `evaluate(envir)` parses and evaluates every logged code string in `envir` (default `parent.frame()`), so bindings are resolved late in the supplied environment
- Location: `R/gglogger.R:26-33, 68-72`
- Status: **proven**
- Optimization relevance: No
- Evidence: Argument: `GGLogs$evaluate` defaults `envir = parent.frame()` (line 26), passes it to each log's `evaluate(envir)` (line 29), and `GGLog$evaluate` runs `eval(parse(text = code), envir = envir)` (lines 68-72); no values are captured before evaluation. Passing test `INV-2 evaluate resolves logged code in supplied environment`.

### INV-3
- Invariant: `evaluate()` does not itself append to the log list and attaches the identical `GGLogs` reference (`p$logs <- .self`), not a copy
- Location: `R/gglogger.R:26-33, 68-72`
- Status: **proven**
- Optimization relevance: Yes — the evaluated plot retains the same mutable reference, so caching evaluation results shares mutable state.
- Evidence: Argument: `GGLog$evaluate` only parses/evaluates code (lines 68-72) and never touches a `GGLogs`; `GGLogs$evaluate` only lapplies, `Reduce`s with `+`, and assigns `p$logs <- .self` (lines 29-31), with no `add` call. Passing test `INV-3 evaluate preserves and shares the source GGLogs object`.

### INV-4
- Invariant: `+` appends exactly one log containing the deparsed (unevaluated) `e2` expression if and only if `e1$logs` is non-NULL; base ggplot2 plots and untouched `e2` helper calls leave no extra logs beyond the syntactic call
- Location: `R/gglogger.R:138, 152-156; R/zzz.R:1-31`
- Status: **proven**
- Optimization relevance: No
- Evidence: Argument: the append block in `.add_gg` (lines 152-156), `.add_ggplot` (`R/zzz.R:9-13`), and `.add_theme` (`R/zzz.R:25-29`) is guarded by `if (!is.null(e1$logs))`, while `e2name` comes from `deparse(substitute(e2))` (lines 138, 154; `R/zzz.R:2-6, 18-22`) without evaluating `e2`; a plot from `ggplot2::ggplot` has no `logs`, so nothing is appended. Passing test `INV-4 plus logs exactly one unevaluated call iff e1 has logs`.

### INV-5
- Invariant: `register(f, name)` returns non-ggplot results unchanged; for ggplot results it ensures `$logs` exists, appends one log, and appends `"gg_logs"` to the class
- Location: `R/gglogger.R:89-113`
- Status: **proven**
- Optimization relevance: No
- Evidence: Argument: wrapper evaluates `p <- f(...)` (line 92) and returns `p` immediately when `!inherits(p, "ggplot")` (lines 93-95); otherwise it initializes `p$logs <- GGLogs$new(logs = list())` if NULL (line 96), builds the logged call (lines 98-108), adds the log (line 109), and appends the class marker (line 110). Passing test `INV-5 register logs ggplot results and passes through others`.

### INV-6
- Invariant: `stringify()` indents subsequent logs by two spaces and separates logs with `" +"`; `gen_code(setup)` equals `paste(setup, collapse = "\n")` + `"\n\n"` + `stringify()` + `"\n"`
- Location: `R/gglogger.R:35-54, 73-77`
- Status: **proven**
- Optimization relevance: No
- Evidence: Argument: the loop sets `prefix` to `""` only for `i == 1` and `"  "` otherwise, and `suffix` to `" +"` only for `i < length(logs)`, concatenating `prefix`, `GGLog$stringify()` (code collapsed with `"\n"`, lines 73-77), and `suffix`, then `paste(out, collapse = "\n")` (lines 39-44); `gen_code` pastes setup with `"\n"`, then `"\n\n"`, stringify, and `"\n"` (lines 51-53). Passing test `INV-6 stringify and gen_code layout`.

### INV-7
- Invariant: Every `GGLogs` produced by gglogger is a left-fold of additive components: the first log evaluates to a ggplot and each later log evaluates to a valid RHS for `+`, so `evaluate()` succeeds
- Location: `R/gglogger.R:26-33, 89-113`
- Status: **counterexample found**
- Optimization relevance: No
- Evidence: Counterexample: double-registering a ggplot-producing function yields logs `f(ggplot2::mpg)` and `r1(ggplot2::mpg)`, both of which evaluate to complete plots, so line 30's `Reduce` executes `x + y` with a plot as RHS and fails (`Can't add 'y' to a <ggplot> object`). Passing test `INV-7 logs are a left-fold of additive components for evaluate` (uses `expect_failure`).
