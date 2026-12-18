# Review brief: csign(), rectform() and conjugate() on function calls

You are reviewing someone else's work in this Maxima checkout. Read `AGENTS.md`
first and follow it: build and run as it says, never push or post anywhere, and
treat it as the authority on conventions. Your job is to find what is wrong.
Report findings. Don't fix, commit or push anything unless asked.

## Where the work is

- Branch `claude/ecstatic-keller-wbfzxs` (GitHub mirror `calyau/maxima`), on
  top of `ec96b05`, which was master when the work started.
- Four commits, in the intended landing order:
  1. `4d9bf70` csign of calls with non-real arguments, and the real domains of
     special functions (bugs #5226 and #5863)
  2. `da6fc62` rectform, realpart, imagpart and conjugate follow csign on
     unknown functions (bug #5612)
  3. `d506a32` csign of max and min with non-real arguments (no ticket yet)
  4. `6504d0c` orthopoly says where its functions are real (no ticket yet)
- `aba4fdd` adds `handover-csign-1-*.md` to `handover-csign-4-*.md` at the repo
  root. Each one describes one commit, with a reproducer, hand-applicable patch
  instructions, tests and a commit message. The commits are authoritative. The
  documents claim to reproduce them byte for byte.
- If the branch is not available, apply the four handover documents in order to
  `ec96b05`.

## The design, in brief

- `REAL-CALL-P` in `src/compar.lisp` decides whether a function call is real.
  In order: a subscripted variable, a function with the `REAL-VALUED` property
  or declared real is real. A function declared complex is not. A function with
  a `REAL-VALUED-TEST` property is real where its test says so. Any other
  function is real if and only if all its arguments are real by `REAL-ARG-P`.
- csign uses it in the fallback at the end of `SIGN-ANY`, and only in complex
  mode. `RISPLIT` (`src/rpart.lisp`) and `SIMP-CONJUGATE`
  (`src/conjugate.lisp`) use it as their last clause before noun forms.
- csign's `complex` means "not known to be real", not "known to be non-real":
  `csign(z)` is `complex` for a `z` declared complex, which may still be real.
- `REAL-VALUED-TEST` properties (the `mapc` over `putprop` after
  `REAL-CALL-P`): `expintegral_e1`, `expintegral_e`, `expintegral_li`,
  `expintegral_ci`, `expintegral_chi`, `log_gamma`, `plog`, `bessel_j`,
  `bessel_i`, `bessel_y`, `bessel_k`, `struve_h`, `struve_l`, the four
  incomplete gamma functions, the three incomplete beta functions,
  `inverse_erf`, `inverse_erfc`, `elliptic_kc`, `elliptic_ec`, `elliptic_f`,
  `elliptic_e`, `elliptic_pi` and the four Carlson functions. Commit 4 adds
  `legendre_q`, `assoc_legendre_q`, `assoc_legendre_p` and
  `spherical_harmonic`.
- Declared complex, because their real domain has no simple test:
  `generalized_lambert_w`, `hankel_1`, `hankel_2`, the twelve inverse Jacobi
  functions, and in commit 4 `spherical_hankel1` and `spherical_hankel2`.
- `SIGN-MINMAX` returns `complex` in complex mode when an argument of max or
  min is not real.
- orthopoly (`share/orthopoly/orthopoly.lisp`) is maintained by Barton Willis.
  Review commit 4 for correctness, and mark anything beyond that as his call.

## Settled, don't relitigate

- An unknown function is real for real arguments. The alternative, complex
  unless known real, was tried and rejected because it lost everyday
  simplifications such as `sqrt(f(x)^2)` = `abs(f(x))` and
  `abs(f(x))^2` = `f(x)^2`.
- `csign(max(1, %i))` is `complex`. Not `pos` (max has no value there), and not
  an error (an error would spread into `is`, `compare` and `abs`, and
  `max(z, 1)` is defined when a complex `z` happens to be real).
- The float heuristic in `SIGN1` that mistakes rounding noise for a sign
  (`csign(bessel_j(1/2, %pi))` is `pos`, the value is 0) is older and a
  separate topic.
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
   functions of several arguments, sums of such calls), and the full suite as
   `AGENTS.md` section 5 describes. The author measured about 108 s for both
   builds.
6. **Arguments that are not numbers.** Lists, sets, matrices, equations,
   strings: `f([%i])`, `f(matrix([%i]))`, `f(a = %i)`, `f("x")`. What do csign,
   rectform and conjugate say, is it defensible, and does anything error?
7. **Changed test expectations.** Confirm each new expectation is
   mathematically right, not merely what the new code returns: the two bug
   #2549 tests in `rtest_abs`, bug #1460 in `rtest_maxmin`, three tests in
   `rtestconjugate`, the `declare(r, complex)` test in `rtest_integrate`, the
   jacobi_epsilon test in `rtest_elliptic`, and `rtest_limit_gruntz` problem
   30, removed from the known failures: does it pass for a sound reason? New
   tests should assert only documented or settled behavior.
8. **Code.** `AGENTS.md` conventions (tabs kept, minimal diff, comments that
   describe current code). `SIGN`, `MINUS`, `ODDS` and `EVENS` set on every path
   of `SIGN-ANY` and `SIGN-MINMAX`. Recursion: can `REAL-ARG-P` re-enter sign
   through limits or the database and loop? Operators that are not symbols
   (`mqapply`, lambda forms). In orthopoly, the global-context kind
   declarations and their guard against loading twice.
9. **Docs.** The addition to the csign entry in `doc/info/Database.texi`. Do
   the rectform, realpart and conjugate entries need a matching sentence?
10. **Handover documents.** Apply them in order to `ec96b05` and diff against
    the commits. Check that the bug reports and commit messages describe the
    behavior correctly.

## What the author already did (verify, don't trust)

- Full suite with share tests on the final state: 22,890 tests, only
  `rtestprintf` problem 38 fails.
- Numeric fuzz of 1,850 constant expressions: 692 wrong csign claims on
  `ec96b05`, 1 afterwards (the rounding-noise case above).
- Symbolic A/B of 80 inputs: 3 changes, all corrections.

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
