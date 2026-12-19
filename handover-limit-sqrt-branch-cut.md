# Handover: limit() and the branch cut of a root

## 1. Summary

**limit() takes the side of a root's branch cut into account.**

`limit()` took `sqrt(u)`, `u^(1/3)` and other rational powers of the limit of `u` even when `u` tends to a point on the negative real axis, the branch cut of the root, so the result could come from the wrong side of the cut. Bare roots now get the side from the imaginary part of `u`, both in the ordinary limit code and in the Gruntz code. Base: SourceForge master `ec96b05`. The patch also applies cleanly on top of `claude/signdiff-complex` and fixes the motivating case there.

## 2. Reproducer/Demo

### Old behavior (pristine `ec96b05`, executed)

```
(%i1) display2d : false$
(%i3) limit(sqrt((1/x-%i*%pi)^2),x,inf);
(%o3) %i*%pi
(%i4) limit(sqrt(-1-%i/x),x,inf);
(%o4) %i
(%i5) limit(sqrt(-1-%i*x^2),x,0,plus);
(%o5) %i
(%i6) limit((-8-%i/x)^(1/3),x,inf);
(%o6) -2
```

### New behavior (executed)

```
(%i3) limit(sqrt((1/x-%i*%pi)^2),x,inf);
(%o3) -%i*%pi
(%i4) limit(sqrt(-1-%i/x),x,inf);
(%o4) -%i
(%i5) limit(sqrt(-1-%i*x^2),x,0,plus);
(%o5) -%i
(%i6) limit((-8-%i/x)^(1/3),x,inf);
(%o6) 2*(1/2-(sqrt(3)*%i)/2)
```

On `claude/signdiff-complex`, `limit(sqrt((log(x + 1) - log(1 - x))^2), x, inf)` was `%i*%pi` and is now `-%i*%pi`. On master it was already `-%i*%pi`, by luck.

### Internals

`SIMPLIMEXPT`'s last branch already handles a base on the negative real axis: it splits the base with `RISPLIT` and picks the side from the limit of the imaginary part. It was rarely reached. `LIMIT` sends a power to `LIMIT1`, which splits it with `NUMDEN*` into factors whose limits have no side left, and that usually fails. Then `GRUNTZ1` answers, and `MRV-LEADTERM` expands the root as a Taylor series, which is formal and takes the principal value at the limit point.

The patch adds:

- `LIMIT-ROOT-ON-CUT`, called by `LIMIT1` before `NUMDEN*`: for `B^R` with `R` a rational non-integer whose base has a finite limit with `ON-NEGATIVE-REAL-AXISP`, it calls `SIMPLIMEXPT` directly. A failure of the base's limit or of the side check falls back to the old route.
- `LIMITINF-ROOT-ON-CUT`, called first in `LIMITINF` (Gruntz): the same test, with the base's limit from `LIMITINF` and the side from `MRV-SIGN` of the base's imaginary part (`TRISPLIT`). This covers bases whose limit only Gruntz finds, like the `log` difference above.
- In `SIMPLIMEXPT`, when the imaginary part's limit is a plain `0`, `BEHAVIOR` decides the side, as `BRANCH-CUT-LIMIT` already does for the inverse trig functions.

All conditions are exact (`meqp`, `mgrp`, `BEHAVIOR`, `MRV-SIGN`). Where they are unknown, the old route runs.

**Limitation.** Only a bare root is handled. A constant times a root, as in `2*sqrt(u)`, is still split by `NUMDEN*` and expanded formally by Gruntz. The simplifier makes such products out of plain roots too: `((-8)*(1 + %i/x))^(1/3)` becomes `2*(-1 - %i/x)^(1/3)`. `limit(1 + 2*sqrt((1/x - %i*%pi)^2), x, inf)` still gives `2*%i*%pi + 1`. Direct `gruntz()` calls are also unchanged when `GRUNTZ1`'s `SRATSIMP` turns the root into a product.

## 3. Bug report

**Title:**
```
limit() of a root ignores the side from which its argument approaches the branch cut
```

**Body:**
````markdown
For `x > 0`, `1/x - %i*%pi` has positive real part, so `sqrt((1/x - %i*%pi)^2)` is `1/x - %i*%pi`, and its limit as `x` goes to `inf` is `-%i*%pi`. Maxima gives the other side of the branch cut:

```
(%i1) limit(sqrt((1/x - %i*%pi)^2), x, inf);
(%o1) %i*%pi
```

The same happens for simpler roots whose argument tends to the negative real axis from below:

```
(%i2) limit(sqrt(-1 - %i/x), x, inf);
(%o2) %i
(%i3) limit(sqrt(-1 - %i*x^2), x, 0, plus);
(%o3) %i
(%i4) limit((-8 - %i/x)^(1/3), x, inf);
(%o4) -2
```

The correct values are `-%i`, `-%i` and `1 - sqrt(3)*%i`: the principal root is continuous on the negative real axis only from above, and the argument approaches it from below.
````

## 4. Code patching instructions

### src/limit.lisp: `LIMIT1` tries the new root check first

Insert after this block (in `limit1`):

```lisp
	     ((and (not (infinityp val)) (setq ans (simplimsubst val exp)))
	      (return ans))
```

this block (tab-indented like its neighbours):

```lisp
	     ((setq ans (limit-root-on-cut exp var val))
	      (return ans))
```

### src/limit.lisp: new function `LIMIT-ROOT-ON-CUT`

Insert before this line:

```lisp
;; If e/f is free of var (a special), return true. This code 
```

this block:

```lisp
;; When EXP is a root B^R, with R a rational number other than an integer and
;; the limit of B a finite point on the negative real axis, the limit of EXP
;; depends on the side from which B approaches the branch cut. NUMDEN* would
;; split EXP into factors whose limits lose that side, so let SIMPLIMEXPT
;; decide it from the imaginary part of B. Return NIL for any other EXP, and
;; when SIMPLIMEXPT cannot tell the side.
(defun limit-root-on-cut (exp var val)
  (when (and (mexptp exp) (ratnump (caddr exp)))
    (let ((bl (catch 'limit (limit (cadr exp) var val 'think))) (ans))
      (when (and bl (not (eq bl t))
                 (not (amongl '($inf $minf $infinity $ind $und) bl))
                 (on-negative-real-axisp (ridofab bl)))
        (setq ans (catch 'limit
                    (simplimexpt (cadr exp) (caddr exp) (ridofab bl)
                                 (caddr exp))))
        (if (eq ans t) nil ans)))))

```

### src/limit.lisp: `SIMPLIMEXPT` finds the side of a plain zero

Insert after this line (in `simplimexpt`):

```lisp
			(setq ylim (limit y var val 'think))
```

this block (three leading tabs):

```lisp
			;; A zero limit with no side: let BEHAVIOR find the side.
			(when (and (eql ylim 0) (not (eql 0 y)))
			  (setq ylim (case (behavior y var val)
				       (1 '$zeroa)
				       (-1 '$zerob))))
```

### src/limit.lisp: `LIMITINF` tries the new root check first

Replace this block:

```lisp
(defun limitinf (exp var)
  (prog (($exptsubst nil))
	(cond ((freeof var exp)
	       (return exp)))
```

with:

```lisp
(defun limitinf (exp var)
  (prog (($exptsubst nil) (ans))
	(cond ((freeof var exp)
	       (return exp))
	      ((setq ans (limitinf-root-on-cut exp var))
	       (return ans)))
```

### src/limit.lisp: new function `LIMITINF-ROOT-ON-CUT`

Insert before this line:

```lisp
;; user-level function equivalent to $limit.
```

this block:

```lisp
;; The series that MRV-LEADTERM takes of a root B^R, with R a rational number
;; other than an integer, ignores the side from which B approaches a point
;; on the negative real axis, the branch cut of B^R. For such a root, take
;; the side from the sign of the imaginary part of B instead, as VAR tends
;; to inf. Return NIL for any other EXP, and when that sign is not known.
(defun limitinf-root-on-cut (exp var)
  (when (and (mexptp exp) (ratnump (caddr exp)))
    (let ((bl (catch 'taylor-catch (limitinf (cadr exp) var)))
          (r (caddr exp))
          (y) (sgn))
      (when (and bl
                 (not (amongl '($inf $minf $infinity $ind $und) bl))
                 (on-negative-real-axisp bl)
                 (not (eql 0 (setq y (cdr (trisplit (cadr exp))))))
                 (member (setq sgn (catch 'taylor-catch (mrv-sign y var)))
                         '(1 -1)))
        (mul (power (neg bl) r) (power '$%e (mul sgn '$%i '$%pi r)))))))

```

## 5. Proposed test cases

**New**, appended to `tests/rtest_limit.mac` after the pair ending in `[720, 36]$`, before the "Leave this at the end of the file!" block (they become problems 519 to 522). Expected values: 1 and 2 from `sqrt(v^2) = v` for `realpart(v) > 0`, the rest from the principal root just below or above the cut, all confirmed numerically with mpmath.

```
/* A root of a base that tends to a point on the negative real axis takes
   the side of the branch cut from which the base approaches it.
   1/x - %i*%pi has positive real part for x > 0, so the square root of its
   square is 1/x - %i*%pi itself: */
[limit(sqrt((1/x - %i*%pi)^2), x, inf), limit(sqrt((1/x + %i*%pi)^2), x, inf),
 limit(1 + sqrt((1/x - %i*%pi)^2), x, inf)];
[-%i*%pi, %i*%pi, 1 - %i*%pi]$

[limit(sqrt(-1 - %i/x), x, inf), limit(sqrt(-1 + %i/x), x, inf),
 limit(sqrt(-1 - %i*x^2), x, 0, plus), limit(sqrt(-1 - %i*x^2), x, 0)];
[-%i, %i, -%i, -%i]$

/* The principal cube roots of -8 just below and just above the cut: */
[rectform(limit((-8 - %i/x)^(1/3), x, inf)),
 rectform(limit((-8 - %i/x)^(1/3), x, minf))];
[1 - sqrt(3)*%i, 1 + sqrt(3)*%i]$

/* log(x + 1) - log(1 - x) is log((x + 1)/(x - 1)) - %i*%pi for x > 1: */
limit(sqrt((log(x + 1) - log(1 - x))^2), x, inf);
-%i*%pi$
```

Without the fix, 519 to 521 fail on master and 519 to 522 on `claude/signdiff-complex`. With it, `rtest_limit` passes 521/521 on both.

Validation, master and series alike:

- Full suite with share tests: only `share/stringproc/rtestprintf.mac` problem 38 fails (expected), 22,882 tests on master and 22,912 on the series.
- A/B over 440 randomized limits (220 roots on the cut with a known side, 220 general mixes of `sqrt`, `log`, `exp`, `sin`, `atan` at `inf`, `minf`, `0+`, `0-`), each in its own process under a 60 s limit with questions trapped: 79 changed, all roots. 70 went from wrong to right (for 3 of them the numeric check needed a by-hand look because `1/log(x)` converges slowly), and 9 stayed right in another form. None of the mixes changed. No new questions, errors, timeouts or noun forms. 10 root cases are still wrong, all a constant times a root (section 2, Limitation).
- Timing, interleaved, first round discarded: `rtest_limit`, `_extra`, `_gruntz`, `_wester`, `rtestint`, `rtest_integrate`, `rtest_gamma` took 29.0/29.2/29.7 s old and 29.2/28.8/30.5 s new, which is noise. The 440 A/B limits in one process went from 0.38 s to 0.21 s, since fewer of them reach Gruntz.

## 6. Proposed Git commit message

```
limit(): respect the side of a root's branch cut

limit() took a root such as sqrt(u) or u^(1/3) of the limit of u
without asking from which side u approaches the negative real axis,
where the root has its branch cut. So limit(sqrt(-1 - %i/x), x, inf)
gave %i instead of -%i, and limit(sqrt((1/x - %i*%pi)^2), x, inf)
gave %i*%pi instead of -%i*%pi.

The power code of limit() already picks the side from the imaginary
part of u, but LIMIT1 split the root into factors before it got
there, and the Gruntz code expands the root as if it were analytic
there. Both now hand a bare root whose base tends to the cut to that
side check. Where the imaginary part tends to zero with no known
side, its sign near the limit point now decides.

A constant times such a root, as in 2*sqrt(u), can still come out
on the wrong side.

AI-Assisted-By: Claude Opus 5.5
```

## Other bugs found (candidates for separate tickets)

- `limit(2*sqrt(u))` and `1 + 2*sqrt(u)` with `u` tending to the cut still take the wrong side (`NUMDEN*` split plus Gruntz's formal series).
- `gruntz(sqrt(-1 - %i/x), x, inf)` gives `%i` (should be `-%i`), and `tlimit` of it too.
- `limit(sqrt(-1 - %i*x), x, 0)` gives `ind`, though the one-sided limits `-%i` and `%i` differ, so `und` is right.
- The simplifier rewrites `((-8)*(1 + %i/x))^(1/3)` as `2*(-1 - %i/x)^(1/3)`, which is a different branch for `x > 0`. Likely a `radexpand` design choice, but worth a look.
