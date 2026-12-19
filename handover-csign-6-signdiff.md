# Handover 6: SIGNDIFF compares values as real numbers only where they are

## 1. Summary

**csign() no longer takes `f(a) - f(b)` for an increasing `f` to have the sign of `a - b`, or `abs(a) - a` to be `pz`, unless it finds the values real.**

Both rules in `SIGNDIFF` hold only for real values. In complex mode they made `csign(log(x) - log(-x))` real, and after handover 3, which makes rectform and imagpart follow csign, `imagpart(f(log(x) - log(y)))` was 0. Now csign takes such a difference to be complex unless it finds the compared values real. sign() is unchanged. One limit in `rtest_limit_gruntz` relied on the old answer, so the Gruntz code gets a small rule for a negative base to an integer power.

Landing order: apply on top of handover 5 (`handover-csign-5-orthopoly.md`). The patch calls `REAL-ARG-P` from handover 2, and its tests assume the rectform of handover 3, so it does not apply to master `ec96b05` on its own. It is otherwise independent of handovers 4 and 5.

## 2. Reproducer/Demo

**Old** (with handovers 1 to 5 applied, executed on a build of that state):

```
(%i1) display2d:false
(%i2) csign(log(x)-log(-x))
(%o2) pnz
(%i3) csign(log(x)-log(y))
(%o3) pnz
(%i4) imagpart(f(log(x)-log(y)))
(%o4) 0
(%i5) imagpart(elliptic_f(log(x)-log(-x),1/2))
(%o5) 0
(%i6) declare(z,complex)
(%i7) csign(abs(z)-z)
(%o7) pz
(%i8) imagpart(f(abs(z)-z))
(%o8) 0
(%i9) abs(abs(log(x))-log(x))
(%o9) abs(log(x))-log(x)
(%i10) assume(a > 0)
(%i11) limit(abs(log(x-a)-log(x+a))*x,x,minf)
(%o11) 2*a
(%i12) csign(log(a+1)-log(a))
(%o12) pos
(%i13) sign(abs(log(x+1)-log(x)))
(%o13) pos
```

**New** (with this patch, executed on a build of exactly this state):

```
(%i1) display2d:false
(%i2) csign(log(x)-log(-x))
(%o2) complex
(%i3) csign(log(x)-log(y))
(%o3) complex
(%i4) imagpart(f(log(x)-log(y)))
(%o4) 'imagpart(f(log(x)-log(y)))
(%i5) imagpart(elliptic_f(log(x)-log(-x),1/2))
(%o5) 'imagpart(elliptic_f(log(x)-log(-x),1/2))
(%i6) declare(z,complex)
(%i7) csign(abs(z)-z)
(%o7) complex
(%i8) imagpart(f(abs(z)-z))
(%o8) 'imagpart(f(abs(z)-z))
(%i9) abs(abs(log(x))-log(x))
(%o9) abs(abs(log(x))-log(x))
(%i10) assume(a > 0)
(%i11) limit(abs(log(x-a)-log(x+a))*x,x,minf)
(%o11) -2*a
(%i12) csign(log(a+1)-log(a))
(%o12) pos
(%i13) sign(abs(log(x+1)-log(x)))
(%o13) pos
```

(Executed with `batch`, `display2d` false, renumbered.)

`elliptic_f(log(x) - log(-x), 1/2)` at `x = 1` is `elliptic_f(-%i*%pi, 1/2)`, about `-1.732074410286345*%i`. `abs(abs(log(x)) - log(x))` at `x = -1` is `abs(%pi - %i*%pi)`, not `%pi - %i*%pi`. `abs(log(x - 1) - log(x + 1))*x` at `x = -10^12` is about `-2`, so the limit for `a = 1` is `-2`.

Internals: `SIGNDIFF` asks `REAL-VALUES-P` before it uses either rule. Under `$CSIGN` that is `REAL-ARG-P` of each compared value (`f(a)` and `f(b)`, or `a` for `abs(a) - a`). Where that fails, `SIGNDIFF` returns `$COMPLEX` right away. Falling through to the rest of `SIGN-MPLUS` gives the same answers on every input tried, but takes longer. `SIGN-MABS` also binds `*COMPLEXSIGN*`, under sign() too, so a new special `*IN-CSIGN*`, bound by `$CSIGN`, keeps the rules as they were there, and sign() results stay the same. `REAL-ARG-P` calls `$CSIGN`, which binds `SIGN`, `MINUS`, `ODDS` and `EVENS` afresh, and it only looks at proper subexpressions, so it neither clobbers the caller nor recurses without end.

In the Gruntz code, `MRV-SIGN-MEXPT` handed `1/(log(x + a) - log(x + 1))` with `a < 0` to csign, which said `neg` through the rule above. That answer is wrong for csign, since `x + a` may be negative for a very negative `a`, but right for large `x`, which is all Gruntz needs. Now csign says `complex`, the Gruntz code gave up, and the next method asked `Is a+1 positive, negative or zero?` (`rtest_limit_gruntz` problem 118). The Gruntz code already knows the base is negative for large `x`, so the new rule takes a negative base to an integer power to have the sign of `(-1)^power`, as the rule above it does for a positive base. Over the whole suite it fires only for that problem.

**Found in review, round 10, not fixed.** Two results got worse. Neither has a fix inside `SIGNDIFF` or the `limit` rule, and fixing either would go beyond this patch.

1. With `w : log(x + 1) - log(1 - x)`, `limit(sqrt(w^2), x, inf)` was `-%i*%pi` and is now `%i*%pi`, and `integrate(sqrt(w^2), x, 2, 3)` was `4*log(4) - 3*log(3) - 2*log(2) - %i*%pi` and is now its negative. The old values are right, but only by luck. Without this patch csign calls `w` real, so `sqrt(w^2)` becomes `abs(w)`, which is wrong for `x > 1`. Then limit and integrate get `abs(w)` wrong as well, in a way that cancels the first mistake: `limit(abs(w), x, inf)` is `-%i*%pi` and `integrate(abs(w), x, 2, 3)` is `4*log(4) - 3*log(3) - 2*log(2) - %i*%pi`, though `abs(w)` is real and positive. With this patch they are `abs(log(-1))` and a noun form. `sqrt(w^2)` now stays as it is and reaches an older bug of limit and integrate with `sqrt` near its branch cut. The same bug shows without this patch for `v : 1/x - %i*%pi`, which csign already finds complex: `limit(sqrt(v^2), x, inf)` gives `%i*%pi` instead of `-%i*%pi`, and `integrate(sqrt(v^2), x, 2, 3)` gives about `-4.075 + 0.326*%i` instead of `log(3/2) - %i*%pi`. That bug needs a separate ticket.
2. `assume(p > 0)`, then `limit(abs(log(x + 2) - log(x + p))*x, x, minf)` asks `Is p-2 positive, negative or zero?` after 3.2 s instead of 0.7 s. Before asking, the limit code takes csign of the same 488 differences 18,086 times, and each now costs a csign of both compared values (2.5 of the 3.2 s). Avoiding that would need a cache, the kind of machinery the requester ruled out. Limits that need no question take as long as before, for example `limit((log(x + 2) - log(x + p))*x, x, minf)` and `limit(abs(log(x + 2) - log(x + 1))*x, x, minf)` (about 1 ms each). The second of those was `1` and is now `-1`, which is right.

## 3. Bug report

This is the follow-up ticket drafted in section 3 of handover 3, not filed yet:

**Title:**

```
csign() takes log(x) - log(-x), and abs(z) - z for a complex z, to be real
```

**Body:**

````markdown
`csign` finds `log(x)` complex for an undeclared `x`, but `log(x) - log(-x)` real, and `abs(z) - z` nonnegative for a `z` declared complex:

```
(%i1) csign(log(x));
(%o1) complex
(%i2) csign(log(x) - log(-x));
(%o2) pnz
(%i3) declare(z, complex)$
(%i4) csign(abs(z) - z);
(%o4) pz
(%i5) rectform(log(1) - log(-1));
(%o5) -%i*%pi
```

`log(x) - log(-x)` is `-%i*%pi` at `x = 1`, and `abs(z) - z` is `1 - %i` at `z = %i`, so neither is real. The same mistake makes `abs(abs(log(x)) - log(x))` simplify to `abs(log(x)) - log(x)`, which is not real at `x = -1`.
````

(Outputs from handover 3's executed run on master, `display2d` false, renumbered.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file before any of them. The `src/limit.lisp` block contains tabs. Keep them as they are.

### 4.1 `src/compar.lisp`, `$csign`

Add the special `*IN-CSIGN*` and bind it in `$CSIGN`.

**Replace** this block:

```lisp
(defmfun $csign (z)
  (let ((*complexsign* t)
        (limitp nil))
    ($sign z)))
```

with:

```lisp
(defvar *in-csign* nil
  "True while $CSIGN runs. SIGN-MABS also works in complex mode, but under
  SIGN the values SIGNDIFF compares are taken to be real.")

(defmfun $csign (z)
  (let ((*complexsign* t)
        (*in-csign* t)
        (limitp nil))
    ($sign z)))
```

### 4.2 `src/compar.lisp`, before `signdiff`

Add `REAL-VALUES-P`.

**Insert** this block:

```lisp
;; Whether SIGNDIFF may take the VALUES to be real: always under SIGN, and
;; under CSIGN where csign finds each of them real. Where it may not, SIGNDIFF
;; takes the difference to be complex, as csign takes a sum with a term that
;; is not known to be real.
(defun real-values-p (&rest values)
  (or (not (and *complexsign* *in-csign*))
      (every #'real-arg-p values)))

```

**before** this block:

```lisp
(defun signdiff (x)
  (setq sign '$pnz)
```

### 4.3 `src/compar.lisp`, in `signdiff`

Use the monotonicity and `abs(a) - a` rules only for real values.

**Replace** this block:

```lisp
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$increasing))
                 (sign (sub (cadr lhs) (cadr rhs)))
                 t)
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$decreasing))
                 (sign (sub (cadr rhs) (cadr lhs)))
                 t)
                ((and (not (atom lhs)) (eq (caar lhs) 'mabs)
                      (alike1 (cadr lhs) rhs))
                 (setq sign '$pz minus nil odds nil evens nil) t)
```

with:

```lisp
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$increasing))
                 (if (real-values-p lhs rhs)
                   (sign (sub (cadr lhs) (cadr rhs)))
                   (setq sign '$complex minus nil odds nil evens nil))
                 t)
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$decreasing))
                 (if (real-values-p lhs rhs)
                   (sign (sub (cadr rhs) (cadr lhs)))
                   (setq sign '$complex minus nil odds nil evens nil))
                 t)
                ((and (not (atom lhs)) (eq (caar lhs) 'mabs)
                      (alike1 (cadr lhs) rhs))
                 (setq sign (if (real-values-p rhs) '$pz '$complex)
                       minus nil odds nil evens nil)
                 t)
```

### 4.4 `src/limit.lisp`, in `mrv-sign-mexpt`

A negative base to an integer power has the sign of `(-1)^power`.

**Insert** this block:

```lisp
	  ;; neg^{integer} = (-1)^integer, as pos^{neg, pos} = pos above
	  ((and (eql a -1) (integerp (caddr e)))
	   (if (evenp (caddr e)) 1 -1))
```

**after** this block:

```lisp
	  ((and (eql a 0) (or (eql b 1) (eql b 2))) 0)
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended after the blocks of handover 3, before the closing block that starts with `/* Leave this at the end of the file! */`. The known failures registered for `rtest_sign` all come earlier, so their numbers stay valid.

```
/* csign takes f(a) - f(b) for an increasing f to have the sign of a - b,
   and abs(a) - a to be pz, only where the values are real */
[csign(log(x) - log(-x)), csign(log(x) - log(y)), csign(asin(x) - asin(x - 1)),
 csign(abs(x) - x), csign(x - abs(x))];
[complex, complex, complex, pz, nz]$

block([u],
  local(z),
  declare(z, complex),
  u : [csign(abs(z) - z), csign(z - abs(z)), imagpart(f(abs(z) - z)),
       imagpart(elliptic_f(abs(z) - z, 1/2))],
  is(u = [complex, complex, 'imagpart(f(abs(z) - z)),
          'imagpart(elliptic_f(abs(z) - z, 1/2))]));
true$

is([imagpart(f(log(x) - log(y))), imagpart(elliptic_f(log(x) - log(-x), 1/2))]
   = ['imagpart(f(log(x) - log(y))),
      'imagpart(elliptic_f(log(x) - log(-x), 1/2))]);
true$

block([],
  local(a, b),
  assume(a > 0, b > 0),
  [csign(log(a + 1) - log(a)), csign(log(a) - log(b)),
   imagpart(f(log(a) - log(b))), csign(atan(x) - atan(x - 1))]);
[pos, pnz, 0, pos]$

/* sign takes the values to be real */
[sign(log(x) - log(-x)), sign(abs(x) - x), sign(abs(log(x + 1) - log(x))),
 sign(abs(asin(x + 1) - asin(x)))];
[pnz, pz, pos, pos]$
```

The first three fail without the patch. The last two pass with and without it and guard what should stay. `rtest_limit_gruntz` problem 118 guards the limit rule.

Run on a build of exactly this state: `rtest_sign` 853/853, and `rtest_limit`, `rtest_limit_extra`, `rtest_limit_gruntz`, `rtest_limit_wester`, `rtest_gamma`, `rtest_integrate` and `rtestint` gave no unexpected errors (4,429 tests). The full suite, share tests included, gave 22,908 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails without the patch too. `tests/depcheck.sh` passed.

Without the change to `src/limit.lisp`, `rtest_limit_gruntz` problem 118 fails: the limit asks `Is a+1 positive, negative or zero?`.

**Validation beyond the suite.** 1,776 generated inputs (csign, sign, `is`, rectform, realpart, imagpart, conjugate, carg, abs and sqrt of differences of `log`, `asin`, `atan`, `sinh`, `tanh`, `asinh`, `acosh`, `atanh` and declared increasing or decreasing functions and of `abs(a) - a`, with real, positive, negative and complex arguments, plus 310 limits, gruntz and tlimit calls and 66 integrals), each with a 20 s limit and questions trapped, against a build of handover 5:

- 73 results changed. No new questions, errors or timeouts. 5 questions went away.
- csign, rectform, realpart, imagpart, conjugate and carg: now `complex` or noun forms where the value is not real, and right where the old ones were wrong, e.g. `carg(log(abs(x)) - log(q))` with `q < 0` was `0` and is now `-atan2(%pi, log(abs(x)) - log(-q))`.
- abs and sqrt: no longer simplified where the argument is not real, e.g. `sqrt((log(p + 1) - log(q))^2)` with `p > 0`, `q < 0` was `log(p + 1) - log(q)`. Some answers are weaker but not wrong: `sqrt((log(-3) - log(-p))^2)` stays unsimplified, though the difference is real.
- Limits at `minf` of `abs(...)*x` and `sqrt((...)^2)*x` with log differences had the wrong sign and are now right, checked numerically at `x = -10^12`. Five limits that asked now answer, e.g. `limit(sqrt((log(x + 1) - log(x + b))^2)*x, x, inf)` gives `sqrt(b^2 - 2*b + 1)`.
- Integrals: `integrate(abs(log(x + 1) - log(x)), x, -1, 1)` was `2*log(2) - %i*%pi` and `integrate(abs(log(x + 1) - log(x)), x, -2, -1)` was `-2*log(2)` (the value is `2*log(2)`). Both are now noun forms, as is the indefinite integral, which was an antiderivative only for `x > 0`. With `assume(x > 0)` it is the same as before.
- Still wrong, differently: `integrate(sqrt((log(x + 2) - log(x + 1))^2), x, -2, -1)` was `-%i*%pi` and is now `%i*%pi`. `quad_qags` gives `1.386294361119890` (= `2*log(2)`). The integrator treats `sqrt(w^2)` as `w` or `-w` for a `w` that is not real, with and without the patch.

**Timing**, interleaved runs, first run of each build dropped:

- Full suite with share tests: 139 s, 147 s without the patch, 145 s, 136 s with it. That is within the noise on this machine.
- The 1,768 generated inputs that finish: 22.4, 26.7, 23.5 s without, 20.9, 23.8, 23.7 s with it.
- sign() of ten differences that the rules cover, 3,000 times each: 0.50 to 0.53 s without, 0.49 to 0.57 s with it.
- csign() of the same, 3,000 times each: 0.45 s without, 1.4 to 1.5 s with it. csign now takes the csign of the compared values. Most of it is `abs(log(x + 1) - log(x))`, which without the patch simplified to `log(x + 1) - log(x)` at input and now goes through the general `abs` code for an argument that is not real.
- The worst single input: `limit(abs(log(x - a) - log(x + b))*x, x, inf)` with `a < 0` asks `Is b + a positive, negative or zero?` after 2.6 s, against 1.0 s before. Taking the fall-through instead of returning `$COMPLEX` made it 5 s.

## 6. Proposed Git commit message

```
Fix csign() of log(x) - log(-x) and abs(z) - z

For an increasing function f, csign() took f(a) - f(b) to have the
sign of a - b, and abs(a) - a to be pz. Both hold only for real
values. So csign(log(x) - log(-x)) was pnz, though the difference is
-%i*%pi at x = 1, and csign(abs(z) - z) was pz for a z declared
complex, though it is 1 - %i at z = %i. Since rectform() and
imagpart() follow csign(), imagpart(f(log(x) - log(y))) was 0, and
abs() and sqrt() simplified wrongly, as in abs(abs(log(x)) - log(x)).
limit(abs(log(x - a) - log(x + a))*x, x, minf) with a > 0 gave 2*a
instead of -2*a.

Now csign() uses these rules only where it finds the values real, and
takes the difference to be complex otherwise. sign() takes values to
be real and is unchanged.

The Gruntz limit code asked csign() for the sign of
1/(log(x + a) - log(x + 1)) at large x, which is now complex, so a
limit in rtest_limit_gruntz started to ask about a. It now takes a
negative base to an integer power to have the sign of (-1)^power, as
it already took a positive base to be positive, and asks nothing.

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
