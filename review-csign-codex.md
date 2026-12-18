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
- This is the fifth round. The fourth round's findings and what became of
  them are listed at the end. Patches 0006 and 0007 changed, and so did
  their tests.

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
  database (`DCOMP`) only. Any other argument is real if its sign is real and
  every constant such call inside it is real (`SUBCALLS-REAL-P`), because
  `SIGN1` takes the sign of a constant such as `g + 1` from its numerical
  value, which can be wrong. `COMPLEX-MODE-SIGN`, which takes the signs for
  `REAL-ARG-P` and the domain tests, binds `$SIGNBFLOAT` to false, as `USOLVE`
  and `ROOT-VALUE-P` in `solve.lisp` do, so that a constant within 1e-6 of zero
  gets `pnz`, not a sign from a rounded bigfloat. The outermost `REAL-CALL-P`
  binds two `EQ` hash tables, `*SIGN-MEMO*` and `*REAL-MEMO*`. `REAL-ARG-P` and
  `NONNEG-ARG-P` take a sign of zero only for an argument that is zero
  (`ZEROP1`), because `SIGN1` rounds tiny constants to zero.
- csign uses it in the fallback at the end of `SIGN-ANY`, and only in complex
  mode. `RISPLIT` (`src/rpart.lisp`) and `SIMP-CONJUGATE`
  (`src/conjugate.lisp`) use it as their last clause before noun forms.
  `RISPLIT` on a held sum, definite integral or Laplace transform
  (`RISPLIT-HELD`), and the conjugate of a held sum or product
  (`CONJUGATE-BOUND`), split only where the limits or the parameter are
  real, and find the split by `BOUND-RESULT`. That binds the variable by
  `CALL-WITH-BOUND-VARIABLE`. Where the outer variable has facts,
  declarations or properties, which a later simplification of the result
  would see again, it also splits with the variable itself and keeps the
  split only if both agree. Otherwise `RISPLIT` goes on to its later clauses
  and conjugate keeps a noun form.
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
  numerically. `COMPLEX-MODE-SIGN` turns such an error into `complex`.
- orthopoly (`share/orthopoly/orthopoly.lisp`) is maintained by Barton Willis.
  Review handover 5 for correctness, and mark anything beyond that as his
  call.

## Settled, don't relitigate

- An unknown function is real for real arguments. The alternative, complex
  unless known real, was tried and rejected because it lost everyday
  simplifications such as `sqrt(f(x)^2)` = `abs(f(x))` and
  `abs(f(x))^2` = `f(x)^2`.
- max and min are real wherever they are defined. `csign(max(z, 1))` stays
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
  separate topic. The series keeps it out of its own decisions about
  realness and real domains (the `$SIGNBFLOAT` binding above), not out of
  the signs csign returns.
- The simplifier doesn't know which variables a held call binds. On
  `ec96b05`, after `assume(x > 0)`, `'integrate(f(abs(x)), x, -2, -1)`
  simplifies to `'integrate(f(x), x, -2, -1)`. The series makes sure that
  its own splits don't rest on that, and fixes nothing else about it.
- csign, rectform and conjugate agree on function calls. A held sum or
  integral that rectform or conjugate can't split stays a noun form even
  where csign finds it real, as on `ec96b05`: `conjugate('sum(k, k, 1, n))`.
- csign doesn't know that `zeta(cos(j))` and `bessel_i(0, j)` are real for an
  imaginary `j` (round 3, 3.1). That loses precision only.
- Within one input, an answer to `asksign` holds for the rest of that input,
  as on `ec96b05`. So two `with_answers` asking the same question in one
  statement use only the first answer.
- `share/stringproc/rtestprintf.mac` problem 38 also fails on `ec96b05`.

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
8. **Code.** The code new in this round first: `BOUND-RESULT` and its two
   callers `RISPLIT-HELD` and `CONJUGATE-BOUND` (is the agreement test enough
   to keep a later simplification from undoing a split? which properties of a
   symbol can change a simplification but are neither facts (`data`) nor
   `mprops`?), `CALL-WITH-BOUND-VARIABLE` with `MKIND` (does anything leak,
   also on an error or a throw?), the `$SIGNBFLOAT` binding in
   `COMPLEX-MODE-SIGN` (what precision does it cost?), and `SUBCALLS-REAL-P`.
   Then `AGENTS.md` conventions (tabs kept, minimal diff, comments that
   describe current code). `SIGN`, `MINUS`, `ODDS` and `EVENS` set on every
   path of `SIGN-ANY` and `SIGN-MINMAX`. Recursion: can `REAL-ARG-P` re-enter
   sign through limits or the database and loop? Operators that are not symbols
   (`mqapply`, lambda forms). In orthopoly, the global-context kind
   declarations and their guard against loading twice.
9. **Docs.** The addition to the csign entry in `doc/info/Database.texi`. Do
   the rectform, realpart and conjugate entries need a matching sentence?
10. **Handover documents.** Apply them by hand in order on top of patches
    0001 to 0004 and diff each state against the matching patch. Check
    that the bug reports and commit messages describe the behavior
    correctly.

## What the author already did (verify, don't trust)

- Full suite with share tests on the final state: 22,942 tests, only
  `rtestprintf` problem 38 fails. Each intermediate state passed the suites
  its handover names.
- Numeric fuzz of 1,216 constant expressions: 1,113 right, 17 imprecise,
  1 wrong (the rounding-noise case under "Settled"), 79 skipped, as in
  round 4.
- Symbolic A/B of 80 inputs against `ec96b05`: 4 changes, all corrections,
  as in round 4.
- Timing, each interleaved with `ec96b05` as `AGENTS.md` section 5
  describes. The core suite without `rtest_elliptic`: `ec96b05` 55.6 to
  55.9 s, the final state 56.4 to 57.3 s, three runs each after a discarded
  first.
  300 `csign` calls on `f(f(...f(x)))` 100 deep, `g(k, g(k-1, ..., x), x)`
  100 deep and a sum of both: `ec96b05` 1.5 to 2.0, 2.4 to 3.2 and 33 to
  44 ms, the final state 6.0 to 7.6, 7.3 to 9.3 and 53 to 68 ms, six runs
  each.
  1000 `csign` calls on `f` nested 100 deep around `x`, `%i` and
  `log_gamma(x)`, and on `g(g(...), x, %i)` 100 deep, in ms per 100 calls:
  `ec96b05` 0.7 to 0.8, 0.7, 0.7 and 1.1, the final state 2.1 to 2.7, 2.2
  to 2.8, 2.2 to 2.8 and 2.5 to 3.3, four runs each.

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

## Round 4 findings and what became of them

- 1.1 a sum or product index taken to be an integer from a noninteger lower
  limit: the index is an integer only where the lower limit is one by
  `APPARENTLY-INTEGER`, in csign, `RISPLIT` and conjugate.
- 1.2 complex limits: `RISPLIT` splits a held sum or definite integral only
  where its limits are real, and a Laplace transform only where its
  parameter is real. csign and conjugate checked this already.
- 1.3 `scalar` and `mainvar` bound variables: csign always binds the
  variable. `RISPLIT` and conjugate keep a split only where the variable
  itself gives the same (`BOUND-RESULT`).
- 1.4 a later `expand` or `ratsimp` undoing the conjugate: fixed the same
  way. `conjugate('sum(elliptic_kc(1 - k), k, -2, -1))` with `k > 0` stays a
  noun form, and so does its `expand`.
- 2 the `props` leak and its slowdown: `CALL-WITH-BOUND-VARIABLE` makes the
  integer by `MKIND` in its own context, not by `declare`.
- 3.1 `1 + %i*a*x` with a rounded `a`, and 3.2 `elliptic_pi` just beyond its
  pole: `COMPLEX-MODE-SIGN` binds `$SIGNBFLOAT` to false. Both imagparts
  stay noun forms, whatever `fpprec` is.
- 4 `csign(f(h(x)^2))` for an `h` declared imaginary: `SUBCALLS-REAL-P`
  checks only constant calls, so it is `pnz` again. `f(z*conjugate(z))`
  stays `complex`, since `csign(z*conjugate(z))` is `complex` on `ec96b05`.
- 7 the two test comments: corrected, and noninteger lower limits have
  tests.
- `csign(max(1, %i))`: settled as "real where defined", see "Settled".
