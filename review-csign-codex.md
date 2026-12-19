# Review brief: csign(), rectform() and conjugate() on function calls

You are reviewing someone else's work on Maxima. Everything you need comes as
files in this bundle. Check out Maxima from SourceForge, apply the patches, and
read `AGENTS.md` in that checkout first. Follow it: build and run as it says,
never push or post anywhere, and treat it as the authority on conventions.
Your job is to find what is wrong. Report findings. Don't fix, commit or push
anything unless asked.

## Where the work is

The bundle holds:

- `review-csign-codex.md`, this brief.
- `patches/0001-*.patch` to `patches/0009-*.patch`, made with
  `git format-patch` against `ec96b05`, which is SourceForge master as of
  2026-12-18. Set up the final state with:

  ```sh
  git clone https://git.code.sf.net/p/maxima/code maxima
  cd maxima
  git checkout -b csign-review ec96b0589ccc50c66b251467dbbc86aabdc9b954
  git am /path/to/bundle/patches/*.patch
  ```

  Review each commit's state too, not only the last one.
- `handovers/`, one document per landing unit, each with a reproducer,
  hand-applicable patch instructions, tests and a commit message:
  - `handover-sign-any-complex.md` covers patches 0001 to 0004 with one
    commit message. They make `SIGN-ANY`, `SIGN-MABS` and `SIGN-MEXPT` set
    `SIGN`, `MINUS`, `ODDS` and `EVENS` together, so that `asksign` asks about
    the right expression, and `SIGN-MTIMES` keep a product of two imaginary
    factors as a real factor of unknown sign. A different session wrote it.
    Round 4 found patches 0001 to 0005 ready to land, and they are unchanged
    since. Where the handover mentions "the pending csign series" and a
    branch, that means patches 0005 to 0009.
  - `handover-csign-1-*.md` to `handover-csign-5-*.md` cover patches 0005
    to 0009, one each, in the intended landing order:
    1. Carlson integrals signal an error at a pole (no ticket yet)
    2. csign of calls with non-real values, and the real domains of special
       functions (bugs #5226 and #5863)
    3. rectform, realpart, imagpart and conjugate follow csign on unknown
       functions (bug #5612)
    4. max and min are real wherever they are defined, in csign, rectform
       and conjugate alike (no ticket yet)
    5. orthopoly says where its functions are real (no ticket yet)

  Applied by hand in order on top of patches 0001 to 0004, they should
  give the same source as the patches. The ChangeLog lines in the patches
  are left out of the handovers.
- This is the seventh round. The sixth round's findings and what became of
  them are listed at the end. Patches 0006 and 0007 changed, and so did
  their tests and commit messages. Patches 0008 and 0009 changed only in
  line numbers.

## The design, in brief

- `REAL-CALL-P` in `src/compar.lisp` decides whether a function call is real.
  In order: a subscripted variable, a function with the `REAL-VALUED` property
  or declared real is real. A function declared complex is not. An operator
  that binds a variable (`DUMMY-VARIABLE-OPERATORS`: `'integrate`, `'sum`,
  `'product`, `'limit`, `'at`, `'laplace`) goes to `REAL-DUMMY-CALL-P`. Its
  other arguments (limits, the point of a limit, the parameter of a transform,
  the values in `'at`) must be real by `REAL-ARG-P`. The body is decided by
  `CALL-WITH-BOUND-VARIABLE`, which replaces the bound variable with an
  uninterned symbol of the same name inside a context of its own, makes it an
  integer by `MKIND` in a sum or product whose lower limit is an integer by
  `APPARENTLY-INTEGER` (as `MEVALSUMARG` does), and puts the variable back with
  `SUBST`. So no fact, declaration or property of a variable of that name
  applies. An indefinite integral binds nothing. A function with a
  `REAL-VALUED-TEST` property is real where its test says so. Any other
  function is real if and only if all its arguments are real by `REAL-ARG-P`.
- `REAL-ARG-P` decides an argument that `SIGN` would hand to `SIGN-ANY` by
  `REAL-SIGN-ANY-CALL-P`, without taking its sign. That falls back on the fact
  database (`DCOMP`) only. Any other argument is real if its sign in complex
  mode is real. `COMPLEX-MODE-SIGN`, which takes the signs for `REAL-ARG-P` and
  the domain tests (`POS-ARG-P`, `NONNEG-ARG-P` and the tests' own calls of it),
  binds `*EXACT-SIGNS*`. Then `SIGN1` and `SIGNDIFF` never evaluate a constant
  numerically, `LEARN` derives no fact from a numerical value, and `CNTP` hides
  the approximate facts of the database: those that `LEARN` derived from
  numerical values before, such as `x < 3.141592653589793` for `x < %pi`, and
  the global facts that `%e`, `%pi`, `%phi`, `%gamma` and `%catalan` equal their
  numerical values (`*APPROXIMATE-FACT*`, `MFACT`). Those five constants also
  have the exact global fact that they are positive. A sign comes from the form,
  the exact facts and exact comparisons of numbers only. There `SIGNDIFF` takes
  `f(a) - f(b)` for a monotone `f` to have the sign of `a - b`, and `abs(a) - a`
  to be nonnegative, only if the values are known to be real
  (`SIGNDIFF-REAL-P`). Plain csign keeps both shortcuts, as on `ec96b05`. So no
  numerical value decides whether anything is real or in a function's real
  domain. The outermost `REAL-CALL-P` binds two `EQ` hash tables, `*SIGN-MEMO*`
  and `*REAL-MEMO*`.
- csign uses it in the fallback at the end of `SIGN-ANY`, and only in complex
  mode. `RISPLIT` (`src/rpart.lisp`) and `SIMP-CONJUGATE` (`src/conjugate.lisp`)
  use it as their last clause before noun forms. `RISPLIT` on a held sum,
  definite integral or Laplace transform (`RISPLIT-HELD`), and the conjugate of
  a held sum or product (`CONJUGATE-BOUND`), split only where the limits or the
  parameter are real, and find the split by `BOUND-RESULT`. That binds the
  variable by `CALL-WITH-BOUND-VARIABLE`, and only for a variable with no
  `mprops` that no fact mentions (`FACT-MENTIONS-P`: a fact on the symbol, or on
  an expression in `DOBJECTS` that contains it, in any context), because a later
  simplification of the result would apply those to the variable inside it.
  Otherwise `RISPLIT` goes on to its later clauses, where `REAL-CALL-P` can
  still find the whole call real, and conjugate returns the call itself if
  `REAL-CALL-P` finds it real, else a noun form.
- csign's `complex` means "not known to be real", not "known to be non-real":
  `csign(z)` is `complex` for a `z` declared complex, which may still be real.
- `REAL-VALUED-TEST` properties (the `mapc` over `putprop` after
  `REAL-CALL-P`): `expintegral_e1`, `expintegral_e`, `expintegral_li`,
  `expintegral_ci`, `expintegral_chi`, `log_gamma`, `plog`, `bessel_j`,
  `bessel_i`, `bessel_y`, `bessel_k`, `struve_h`, `struve_l`, the four
  incomplete gamma functions, the three incomplete beta functions,
  `inverse_erf`, `inverse_erfc`, `elliptic_kc`, `elliptic_ec`, `elliptic_f`,
  `elliptic_e`, `elliptic_pi` and the four Carlson functions. Handover 5 adds
  `legendre_q`, `assoc_legendre_q`, `assoc_legendre_p` and
  `spherical_harmonic`.
- Declared complex, because their real domain has no simple test:
  `generalized_lambert_w`, `hankel_1`, `hankel_2`, the twelve inverse Jacobi
  functions, and in handover 5 `spherical_hankel1` and `spherical_hankel2`.
- `max` and `min` have the `REAL-VALUED` property: they are defined only for
  real arguments, so they count as real wherever they are defined.
  `SIGN-MINMAX` takes the sign of a non-real argument to be `pnz`, so
  `csign(min(1, z))` and `csign(min(1, %i))` are `pnz`.
- `limit(x*%i*a, x, inf)` asks whether `a` is zero, on `$limit`'s second
  try only (`SIMPLIMTIMES`), and gives 0 or `infinity`. It asks about
  `abs` of the product, and answers 0 only if every factor is free of the
  limit variable and the factors are those of the expression itself, which
  `SIMPLIMIT` marks by binding `*SIMPLIMIT-FACTORS*`. Otherwise it declines,
  and another method finds the limit: `limit(%i*(a + x)/x, x, 0, plus)`
  with `a` zero is `%i`.
- Each Carlson simplifier signals an error at a pole before it evaluates
  numerically, where the algorithm would fail or not stop. Patch 0005 stands
  on its own: no realness decision of the series evaluates anything
  numerically.
- orthopoly (`share/orthopoly/orthopoly.lisp`) is maintained by Barton Willis.
  Review handover 5 for correctness, and mark anything beyond that as his
  call.

## Settled, don't relitigate

- The requester ruled out numerical evaluation in any decision of the series
  about whether something is real or in a function's real domain: no float or
  bigfloat value, at any precision or with any agreement test. Exact means
  only (form, fact database, exact arithmetic on numbers). Where they don't
  decide, the answer is "not known to be real". So `csign(f(bessel_y(0, %pi
  - 3)))` is `complex` and `elliptic_kc(1 - sin(10^-7))` is not split by
  rectform, though both are real. Report such cases only where Maxima has an
  exact method that the series fails to use.

- An unknown function is real for real arguments. The alternative, complex
  unless known real, was tried and rejected because it lost everyday
  simplifications such as `sqrt(f(x)^2)` = `abs(f(x))` and
  `abs(f(x))^2` = `f(x)^2`.
- max and min are real wherever they are defined. The requester chose this
  after the original bug report, which suggested `complex` for
  `csign(max(1, %i))`. `csign(max(z, 1))` stays
  `pos` for a `z` declared complex, as on master, and `csign(max(x, %i))`
  stays `pnz`. csign can't return a noun form, and an error would spread
  into `is`, `compare` and `abs`.
- `REAL-VALUED-TEST`s are sufficient conditions. Where one says not real at
  a point where the value is real (the generalized incomplete gamma and
  beta functions with both limits on one side, `spherical_harmonic` at
  `phi = %pi`), csign says `complex`, which means "not known to be real".
  That loses precision but gives no wrong result.
- `limit(x*%i*gamma(a), x, inf)` asks whether `gamma(a)` is zero. Maxima
  can't prove `gamma(a)` nonzero, and asking is safe.
- Points where a function is undefined, such as poles, count as real.
- The float heuristic in `SIGN1` that mistakes rounding noise for a sign
  (`csign(bessel_j(1/2, %pi))` is `pos`, the value is 0) is older and a
  separate topic. It still decides the signs csign returns for constants, as on
  `ec96b05`, but none of the series' decisions about realness and real domains
  (`*EXACT-SIGNS*` above).
- The simplifier doesn't know which variables a held call binds. On
  `ec96b05`, after `assume(x > 0)`, `'integrate(f(abs(x)), x, -2, -1)`
  simplifies to `'integrate(f(x), x, -2, -1)`. The series makes sure that
  its own splits don't rest on that, and fixes nothing else about it.
- csign, rectform and conjugate agree on function calls. Where rectform or
  conjugate can't split a held sum or integral, they return it whole if csign
  finds it real, else a noun form.
- csign doesn't know that `zeta(cos(j))` and `bessel_i(0, j)` are real for an
  imaginary `j` (round 3, 3.1). That loses precision only.
- Within one input, an answer to `asksign` holds for the rest of that input,
  as on `ec96b05`. So two `with_answers` asking the same question in one
  statement use only the first answer.
- `share/stringproc/rtestprintf.mac` problem 38 also fails on `ec96b05`.
- "This fixes bug #NNNN." in the commit messages of patches 0005, 0008 and
  0009 stands for the ticket to be filed from the bug report in the
  handover.

## What to check, most important first

1. **The domain tests.** A test that says real where the value is not real is
   a bug, because abs, sqrt and rectform then simplify wrongly. A test that
   says not real where the value is real only loses precision: report those
   separately, as minor. Check each test at and on both sides of every
   boundary, with an independent number: `bfloat` at `fpprec` 30 or more (look
   at the size of the imaginary part, not just whether it is zero),
   `quad_qags` on an integral representation, or mpmath if you have it. Places
   worth a look: Bessel and Struve functions at `z = 0` with a negative
   non-integer order, and at `z < 0` with an integer order. The generalized
   (two-z) incomplete gamma and beta functions. `elliptic_f`, `elliptic_e` and
   `elliptic_pi` with `m > 1` or `n > 1`. `carlson_rc` with `y < 0`. Poles
   such as `log_gamma` at negative integers and `expintegral_e` at `z = 0`.
   `assoc_legendre_p` with a negative even order.
2. **Functions still called real where they are not.** Look for core functions
   that are complex for some real arguments but have no sign rule, no
   `REAL-VALUED-TEST` and no complex kind (the `operators` and
   `sign-function` properties are a starting point). Give a numeric witness
   for each.
3. **Consistency.** On the same input, csign, rectform, realpart and imagpart,
   conjugate, abs and cabs should agree on whether it is real. Fuzz this, with
   constant and symbolic arguments, declared complex and imaginary symbols,
   `%i`, and assumptions.
4. **Regressions in callers.** Compare with a build of `ec96b05` on randomized
   inputs, each call under a time limit and with questions trapped, and read
   every result that changes: abs, cabs, sqrt simplification, the realpart and
   imagpart simplifiers, `is(equal(...))`, limit, tlimit, gruntz, integrate
   (definite and indefinite, risch), solve, taylor. Look for new asksign
   questions, new noun forms and errors, not only changed values.
5. **Speed.** sign is a hot path, and `REAL-ARG-P` calls sign on every argument
   of a call. Time deeply nested calls (`f(g(h(...)))` 30 to 100 levels deep,
   functions of several arguments, sums of such calls), with real and with
   non-real arguments innermost, and the full suite as `AGENTS.md` section 5
   describes. The author's numbers are under "What the author already did".
6. **Arguments that are not numbers.** Lists, sets, matrices, equations,
   strings: `f([%i])`, `f(matrix([%i]))`, `f(a = %i)`, `f("x")`. What do csign,
   rectform and conjugate say, is it defensible, and does anything error?
7. **Changed test expectations.** Confirm each new expectation is
   mathematically right, not merely what the new code returns: the two bug
   #2549 tests in `rtest_abs`, three tests in `rtestconjugate`, the
   `declare(r, complex)` test in `rtest_integrate`, the jacobi_epsilon test in
   `rtest_elliptic`, and `rtest_limit_gruntz` problem 30, removed from the
   known failures: does it pass for a sound reason? New tests should assert
   only documented or settled behavior.
8. **Code.** The code new in this round first. The approximate facts
   (`*APPROXIMATE-FACT*`, `MFACT`, `CNTP`, `LEARN`,
   `INITIALIZE-NUMERIC-CONSTANT`): is there a fact from a numerical value that
   is not marked, or a reader of the database that bypasses `CNTP`?
   `SIGNDIFF-REAL-P`: does another shortcut in `SIGNDIFF`, `SIGNDIFF-SPECIAL`
   or a sign rule assume real values where `COMPLEX-MODE-SIGN` decides
   realness? The cheap realness tests in `SIGN-SIN`, `SIGN-COS` and
   `SIGN-FROM-SUM-RANGE`, and the new fallback in `CONJUGATE-SUM` and
   `CONJUGATE-PRODUCT`. Then `AGENTS.md` conventions (tabs kept, minimal diff,
   comments that describe current code). `SIGN`, `MINUS`, `ODDS` and `EVENS`
   set on every path of `SIGN-ANY` and `SIGN-MINMAX`. Recursion: can
   `REAL-ARG-P` re-enter sign through limits or the database and loop?
   Operators that are not symbols (`mqapply`, lambda forms). In orthopoly, the
   global-context kind declarations and their guard against loading twice.
9. **Docs.** The addition to the csign entry in `doc/info/Database.texi`. Do
   the rectform, realpart and conjugate entries need a matching sentence?
10. **Handover documents.** Apply them by hand in order on top of patches
    0001 to 0004 and diff each state against the matching patch. Check
    that the bug reports and commit messages describe the behavior
    correctly.

## What the author already did (verify, don't trust)

- Full suite with share tests on the final state: 22,952 tests, only
  `rtestprintf` problem 38 fails. Each intermediate state passed the suites
  its handover names.
- Numeric fuzz of 1,216 constant expressions: 1,113 right, 17 imprecise,
  1 wrong (the rounding-noise case under "Settled"), 79 skipped, the same
  results, line for line, as in rounds 5 and 6.
- Symbolic A/B of 80 inputs against `ec96b05`: 4 changes, all corrections,
  the same as in rounds 5 and 6.
- Timing, each interleaved with `ec96b05` as `AGENTS.md` section 5
  describes. The core suite without `rtest_elliptic`: `ec96b05` 57.4 to
  58.4 s, the final state 58.1 to 60.3 s, three runs each after a discarded
  first.
  300 `csign` calls on `f(f(...f(x)))` 100 deep, `g(k, g(k-1, ..., x), x)`
  100 deep and a sum of both: `ec96b05` 1.9 to 2.2, 3.1 to 3.8 and 42 to
  45 ms, the final state 7.3 to 8.3, 9.0 to 10.7 and 65 to 74 ms (one run
  106 ms), six runs each.
  1000 `csign` calls on `f` nested 100 deep around `x`, `%i` and
  `log_gamma(x)`, and on `g(g(...), x, %i)` 100 deep, in ms per 100 calls:
  `ec96b05` 0.7 to 1.1 for each of the first three and 1.1 to 1.9, the
  final state 2.7 to 4.0, 2.7 to 4.2, 2.9 to 4.3 and 3.2 to 5.1, four runs
  each. The second run was slower for both builds.
  One `csign` call on `f(sin(1 + asinh(1 + 10^-12)))`: `ec96b05` 0.002 to
  0.003 ms, the final state 0.06 to 0.08 ms. On
  `f(sin(atanh(1/3) + asin(1/%pi)))`, whose sine argument is not known to be
  real without a float value: `ec96b05` 0.003 to 0.004 ms, the final state
  3.4 to 3.7 ms. Both are means over 200 calls, three runs each.

Use your own inputs. Repeating the author's would not test anything new.

## Report

For each finding:
- severity: wrong result, regression, lost precision, or style
- which commit
- file and function
- a minimal Maxima reproducer with the old and new output, both executed
- numeric evidence where it applies
- a suggested fix if one is obvious

Keep bugs that already exist on `ec96b05` apart from those the commits add or
expose. End with a short list of what you checked and found fine.

## Round 6 findings and what became of them

- 1.1 a monotone function compared outside its real domain, and 1.2
  `abs(z) - z` for a complex `z`: `SIGNDIFF-REAL-P` (see "The design"). All
  the reproducers give `complex` or noun forms, and the `abs` example gives
  `[%pi^2, %pi^2]`. Plain `csign(log(x) - log(y))` stays `pnz` and
  `csign(abs(z) - z)` stays `pz`, as on `ec96b05`: gruntz relies on the
  shortcut in `rtest_limit_gruntz` problem 118, which asks about `a + 1`
  without it. That is a separate ticket.
- 1.3 approximate facts: marked and hidden while `*EXACT-SIGNS*` is true,
  including the global facts `%pi = 3.141592653589793` and the like, which a
  fact `x < %pi` reached as well. Both reproducers give noun forms. The five
  constants keep the exact fact that they are positive, so the round 6
  results for constants such as `elliptic_kc(1 - %pi/4)` stay as they were.
- 2.1 numerical evaluation in a temporary fact of `ABSARG1`: `LEARN` derives
  no fact from a numerical value while `*EXACT-SIGNS*` is true. The author
  wrapped `NUMER`, `$FLOAT` and `$BFLOAT` and logged each call on an argument
  without floats while `*EXACT-SIGNS*` was true: none in 8,173 tests of 17
  core files, nor in your three examples. That hook doesn't see Lisp
  arithmetic on rationals.
- 3.1 the slow `csign(f(sin(1 + asinh(1 + 10^-12))))`: 0.06 to 0.08 ms now.
  `SIGN-SIN` and `SIGN-COS` skip `RISPLIT` for an argument known to be real,
  and `SIGN-FROM-SUM-RANGE`, which `SIGN-SIN`'s comparisons with `%pi`
  reached, tries `REAL-ARG-P` before `$IMAGPART`.
- 4.1 `conjugate('sum(k, k, 1, 4))` with `k` declared integer: the sum itself
  (see "The design").
- 4.2 `tlimit(x*f(a), x, inf)` answered `zero`: older. The question comes from
  gruntz (`MRV-SIGN-CONSTANT`), and on `ec96b05`
  `limit(exp(x)*sin(a), x, inf)` answered `zero` also gives a noun form. The
  series only makes `x*f(a)` reach it. Left alone.
- 5 older defects and max and min: as before.
- 7 the handover's claim about exactness: handover 2 now describes the
  approximate facts and the guards, and the commit message of patch 0006
  says what they exclude.
