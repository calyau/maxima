# Review brief, round 9: a simpler csign() patch

You are reviewing someone else's work on Maxima. Everything you need comes as
files in this bundle. Check out Maxima from SourceForge, apply the patches, and
read `AGENTS.md` in that checkout first. Follow it: build and run as it says,
never push or post anywhere, and treat it as the authority on conventions.
Report findings. Don't fix, commit or push anything unless asked.

## A word from the requester first

The person who asked for this work has stopped the previous course. In their
words, put together by the author:

- It is unacceptable that `sign` and `csign` now behave in such different
  ways. Round 8 had `csign` judge arguments in an exact mode of its own,
  which ignored facts and numerical values that `sign` uses, so the two
  could disagree about the same expression.
- The back and forth of eight review rounds has spiraled out of control.
  Each round fixed a finding by adding machinery, and the next round found
  holes in that machinery.
- We need to settle on a simpler patch that is good enough. It does not have
  to work around or fix every deficiency of Maxima.

So patches 0006 and 0007 are rewritten from scratch, and much smaller. What
the old ones did beyond the reported bugs is gone: the exact-sign mode,
approximate facts, special handling of bound variables in held sums and
integrals, the `SIGNDIFF` guards, the `limit` change and the shortcuts for
`sin` and `cos`. Please review with the same goal: is this patch correct for
what it sets out to fix, and does it break anything that worked on master?
Earlier findings about inputs that exploit older deficiencies of `sign` are
not reasons to hold it.

## Where the work is

- `review-csign-codex.md`, this brief.
- `patches/0001-*.patch` to `patches/0009-*.patch`, made with
  `git format-patch` against `ec96b05`, which is SourceForge master as of
  2026-12-18:

  ```sh
  git clone https://git.code.sf.net/p/maxima/code maxima
  cd maxima
  git checkout -b csign-review ec96b0589ccc50c66b251467dbbc86aabdc9b954
  git am /path/to/bundle/patches/*.patch
  ```

- `handovers/`: `handover-sign-any-complex.md` covers 0001 to 0004, and
  `handover-csign-1-*.md` to `-5-*.md` cover 0005 to 0009, one each, in
  landing order.

0001 to 0005, 0008 and 0009 are unchanged since round 8. You found 0001 to
0005 ready, and the requester settled the max and min convention of 0008
(below). Only 0006 and 0007 are new.

## The design

- 0006, `src/compar.lisp`. In complex mode, `SIGN-ANY` (the fallback for a
  call without a sign rule) answers `complex` when the facts leave the
  sign open (`pnz` or `pn`) and `REAL-CALL-P` cannot show the call real.
  `REAL-CALL-P` takes a call to be real if the function is declared real or
  has the `REAL-VALUED` property, not if it is declared complex, and else as
  its `REAL-VALUED-TEST` property says, or, without one, if `csign` finds
  every argument real. So an unknown function is real for real arguments,
  as `csign` takes an undeclared variable to be real. An error in taking the
  sign of an argument counts as not real. Some 25 special functions get a
  `REAL-VALUED-TEST` for their real domain, and a few with no simple test,
  such as `hankel_1`, are declared complex. A memo keyed by `EQ` and bound
  by the outermost `REAL-CALL-P` keeps the work for nested calls such as
  `f(f(f(x) + 1) + 1)` from growing exponentially with the depth.
- 0007, `src/rpart.lisp` and `src/conjugate.lisp`. `RISPLIT` returns a call
  as real, and `SIMP-CONJUGATE` returns it unchanged, where `REAL-CALL-P`
  finds it real. `RISPLIT` splits a held integral, derivative, sum or
  Laplace transform only where `csign` finds the arguments after its
  variable real.

The arguments are judged by the same `csign` everyone else gets. The patch
adds no numerical evaluation of its own, as the requester ruled in round 5,
and it removes none from `sign`.

## Settled, don't relitigate

- `csign` of an argument is the ordinary `csign`, including its numerical
  evaluation of constants. Where that evaluation gives a wrong sign, as for
  a constant that cancels to near zero, `sign` is wrong on master already.
  That is a separate topic.
- Facts about a variable that has the same name as the variable of a held
  sum or integral count inside it, as they do elsewhere in Maxima.
- `max` and `min` are real wherever they are defined (0008), so
  `csign(max(x, %i))` stays `pnz`.
- An argument whose sign is undefined, such as a string, makes the call count
  as not real: `csign(f("x"))` is `complex`. Nothing promises otherwise.
- `csign(f(e))` costs at least as much as `csign(e)`. Expressions for which
  `csign` is slow on master, such as deeply nested `cos`, stay slow inside a
  function call, and deep nests of unknown functions cost more than on
  master (numbers below). The requester has accepted this slowdown, so
  report speed only where plausible input gets much slower.
- Older bugs that the patch neither causes nor worsens on ordinary input are
  out of scope: `beta_incomplete` and `gamma_incomplete_generalized` (round
  7, 3.1 and 3.2), a `conjugate` rule that calls `bessel_j(1/2, -1)` real,
  and `limit(x*%i*a, x, inf)`, which gives `infinity` on master and still
  does.
- Machinery from earlier rounds that is gone is not missing.

## What to check

1. The reported cases: `csign` of `expintegral_e1(-1)`,
   `exp(expintegral_e1(-1))`, `zeta(%i) - zeta(-%i)`, `psi[0](%i)` and
   `bessel_j(0, 1 + %i)` is not `pnz` or `pos`, and `csign`, `rectform` and
   `conjugate` agree on unknown functions.
2. Regressions against `ec96b05`: an answer that master got right and the
   patch gets wrong, a new error or question, a hang, or a large slowdown,
   on input someone would plausibly write. Integration, limits, `solve`,
   `abs` and `sqrt` all use `csign`.
3. Each commit's state builds and passes the suites its handover names.

## What the author already did (verify, don't trust)

- Full suite with share tests on the final state: 22,903 tests, only
  `rtestprintf` problem 38 fails, as on master. Each commit's state passed
  the suites its handover names.
- The numeric fuzz set of earlier rounds (1,216 constant expressions, each
  checked against its float value) gives the same results, line for line, as
  round 8: 1,113 right, 17 imprecise, 1 wrong (rounding noise that `sign` has
  on master too), 79 skipped. Master gets 536 of them wrong. The 80 symbolic
  A/B inputs give the same 4 changes against master as in round 8, all
  corrections.
- Timing, interleaved with `ec96b05`, four runs each. The core suite: 68 to
  84 s, master 70 to 88 s, within the noise. Deep nests cost more, since
  `csign` now takes the sign of each argument: `f(f(...f(x)))` 100 deep 0.6
  to 0.8 ms per call (master 0.015 to 0.018 ms), `f(f(f(x) + 1) + 1)` 40
  deep 21 to 26 ms (master 0.04 to 0.05 ms), and `f(w)` with `w` ten levels
  of `cos` deep 31 to 47 ms (master 0.003 to 0.005 ms), as much as `csign(w)`
  itself takes on master. The requester accepts this slowdown (see
  "Settled").

Use your own inputs. Repeating the author's would not test anything new.

## Report

For each finding: whether it is a regression against `ec96b05` or older,
whether it should block landing or can wait for a follow-up, which commit,
a minimal reproducer with the old and new output (both executed), and a
suggested fix if one is obvious. Please keep blockers to regressions on
plausible input. End with a short list of what you checked and found fine.
