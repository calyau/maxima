# Handover: integrate() of sqrt(w^2) for a non-real linear w

## 1. Summary

**Fix wrong definite integrals of sqrt(w^2) when w is linear in x (or 1/x)
with non-real coefficients.**

The irinte code integrates sqrt(R)/x and 1/(x*sqrt(R)) for a quadratic R
with the real formulas for zero discriminant. These use `abs(e)/e` as the
sign of sqrt(R), which is not 1 or -1 when e is complex. DEN1 and DEN1DEN1
now handle this case first, with a sign factor e/sqrt(R) that holds for
complex coefficients. The commit is a034c56 on `claude/integrate-sqrt-square`,
based on master ec96b05. It cherry-picks cleanly onto
`claude/signdiff-complex` and behaves the same there.

Status of the three reported cases:

- `integrate(sqrt((1/x - %i*%pi)^2), x, 2, 3)`: wrong antiderivative from
  irinte. **Fixed**, on master and on the series.
- `integrate(sqrt((log(x + 2) - log(x + 1))^2), x, -2, -1)`: on master
  csign calls w `pos`, so sqrt(w^2) simplifies to w before integrate sees
  it (the series fixes that). On the series the integrand reaches RISCHINT,
  whose INTSETUP applies RADCAN1, and RADCAN1 turns sqrt(w^2) into w. The
  antiderivative is then one of w. **Not fixed**: this is in the Risch
  front end, not a small local change.
- `integrate(sqrt((log(x + 1) - log(1 - x))^2), x, 2, 3)`: right on master
  by luck (csign again). On the series it goes the same RADCAN1 way as the
  second case, after defint's substitution yx = 1 - x, which flips the
  sign. **Not fixed**, same cause.

None of the three is caused by the endpoint limits alone. The limit bug does
mask the fix on other inputs (see "Other bugs found").

Indefinite integral of sqrt(w^2) as an antiderivative of w: **a bug**, not
accepted practice. Maxima keeps the sign for comparable inputs:
`integrate(sqrt(x^2), x)` gives `x*abs(x)/2`, `integrate(sqrt(x^2-2*x+1), x)`
keeps the `sqrt(x^2-2*x+1)` factor, and `integrate(sqrt(sin(x)^2), x)` stays
a noun rather than giving `-cos(x)`. The documentation of integrate says a
definite integral is computed from the antiderivative assuming the integrand
is continuous on the interval, so an antiderivative that drops the sign
makes definite results wrong. The same drop already happens on master for a
real-variable case: `integrate(sqrt(log(y)^2), y)` gives `y*(log(y)-1)`,
wrong for 0 < y < 1. Note that `radcan(sqrt(x^2))` gives `abs(x)` but
`radcan(sqrt(log(y)^2))` gives `log(y)`.

### Validation

- Full suite with share tests, master + fix: 1 failure of 22,882 tests,
  only `share/stringproc/rtestprintf.mac` problem 38 (expected).
- Series without the fix: 1 of 22,908 (same problem 38). Series with the
  fix: 1 of 22,912 (same).
- rtest_integrate, rtestint, rtest_limit, rtest_gamma, rtest_integrate_special
  run early: all pass (rtest_limit with its 2 registered failures).
  `tests/rtest_defint.mac` does not exist.
- The 4 new tests fail on master and pass with the fix.
- Random A/B, 160 definite integrals (sqrt(w^2)*x^m, sqrt((p/x+q)^2),
  x^m/sqrt(w^2), expanded squares, general complex quadratics, real perfect
  squares), each in its own process under `timeout 60`, stdin empty so
  questions fail, compared with quad_qags (realpart and imagpart, flags all
  0):

  | build        | OK  | wrong | error | noun | no result |
  |--------------|-----|-------|-------|------|-----------|
  | master       | 73  | 69    | 3     | 6    | 9         |
  | master + fix | 111 | 34    | 0     | 6    | 9         |
  | series       | 73  | 69    | 3     | 6    | 9         |
  | series + fix | 111 | 34    | 0     | 6    | 9         |

  Every changed result was read: 37 wrong to right, 1 error to right, 2
  errors to wrong (master divided by `sqrt(0)` in an asinh formula, now the
  antiderivative is right and the endpoint limit goes wrong), 16 wrong to a
  different wrong. No right result turned wrong, no new questions, no Lisp
  errors, no timeouts. Series + fix gives exactly the results of
  master + fix.

  The 34 still wrong: 14 are general (non-square) quadratics with complex
  coefficients, untouched by this patch. Of the 20 squares, 16 have a
  correct antiderivative (checked by substituting the endpoints into
  ANTIDERIV under the interval's assumptions) and go wrong in limit() at a
  regular endpoint. 3 have Re(w) changing sign inside the interval, so the
  integrand jumps and no single antiderivative works. 1 has a purely
  imaginary constant term, which irinte treats as zero.
- Real-coefficient outputs checked unchanged (`sqrt(x^2-2*x+1)/x`,
  `1/(x*sqrt(x^2+2*x+1))`, `abs(y-x)/x`), and a declared complex variable
  takes the old path.
- Timings, interleaved, first run of each discarded.
  rtest_integrate + rtestint + rtest_integrate_special: master 10.97, 10.99,
  10.93 s, fix 10.85, 11.22, 10.86 s. A benchmark of 1500 indefinite and
  definite integrals that all go through DEN1/DEN1DEN1: medians 0.72 s
  master, 0.73 s fix, inside the noise of about 5 %. The extra cost is one
  RATSIMP of the discriminant per call.

### Other bugs found (candidates for separate tickets)

- limit() at a regular point of a sum gives a wrong value while each term's limit is right: `limit(-sqrt(-x^2-2*%i*x+1)*(%i*log((2*%i*x-2)/x)-x)/(x+%i), x, -2)`. It also breaks `limit(-(%i+1)*sqrt(2*%i*x^2+(2*%i+2)*x+1)*log(((2*%i+2)*x+2)/x)/(2*%i*x+%i+1), x, 3)`, which returns terms with both `sqrt(24*%i+7)` and `sqrt(-24*%i-7)`. Possibly the same family as the sibling's sqrt branch-cut limit bug.
- RISCHINT's INTSETUP applies RADCAN1, which turns sqrt(w^2) into w for transcendental w: `integrate(sqrt(log(y)^2), y)` = `y*(log(y)-1)` on master. This causes cases 2 and 3 on the series.
- irinte decides signs from the real parts of complex coefficients (CHECKSIGNTM asks about realpart), so a purely imaginary constant term counts as zero: `integrate(1/(x*sqrt(expand(((2-%i)*x+(1+%i))^2))), x)` drops the `2*%i` term.
- irinte's formulas for general (non-square) quadratics with complex coefficients give wrong antiderivatives, as for `sqrt((1+%i)*x^2+2*x+3)/x` on [1/2, 3].
- defint gives a wrong value when Re(w) changes sign inside the interval, as in `integrate(sqrt((1/x-1-%i)^2), x, 1/3, 3)`: the integrand jumps at x = 1 and the antiderivative is used across the jump.
- `integrate(sqrt((x-%i*y)^2)/x, x)` asks "Is y zero or nonzero?" before integrating (both builds).

## 2. Reproducer/Demo

Old behavior (master ec96b05, executed):

```
(%i1) display2d:false
(%i2) float(rectform(integrate(sqrt((1/x-%i*%pi)^2),x,2,3)))
(%o2) -3.3126472172917243*%i-0.3731098381233331
(%i3) float(rectform(integrate(sqrt((1-%i*x)^2)/x,x,1,2)))
(%o3) -0.9694634846424834*%i-0.3161189411876679
(%i4) integrate(1/(x*sqrt((1-%i*x)^2)),x)
(%o4) (-abs(2*%i*x-2)*log(2/abs(x)-(2*%i*x)/abs(x)))/(2-2*%i*x)
```

New behavior (master + fix, executed):

```
(%i1) display2d:false
(%i2) float(rectform(integrate(sqrt((1/x-%i*%pi)^2),x,2,3)))
(%o2) 0.40546510810816416-3.1415926535897922*%i
(%i3) float(rectform(integrate(sqrt((1-%i*x)^2)/x,x,1,2)))
(%o3) 0.6931471805599456-1.0000000000000002*%i
(%i4) integrate(1/(x*sqrt((1-%i*x)^2)),x)
(%o4) (%i*x*log(2/abs(x)-(2*%i*x)/abs(x)))/sqrt(-x^2-2*%i*x+1)
 -log(2/abs(x)-(2*%i*x)/abs(x))/sqrt(-x^2-2*%i*x+1)
```

The exact values are `log(3/2) - %i*%pi` and `log(2) - %i` (Re(w) > 0
there, so sqrt(w^2) = w). quad_qags agrees with the new results.

Internals: for x > 0 the integrator rewrites sqrt((1/x - %i*%pi)^2) as
sqrt(R)/x with R = -%pi^2*x^2 - 2*%i*%pi*x + 1, whose discriminant is 0.
DEN1NUMN splits the integral into sqrt(R) + a*DEN1DEN1 + b/2*DEN1. Both
pieces took the zero discriminant branch with the factor `abs(e)/e`. The new
branches return e/(2*c*sqrt(R))*log(e) and -e/(2*a*sqrt(R))*log(e/abs(x)),
where e/sqrt(R) is constant on each region where sqrt(R) is analytic. They
use sqrt(R) itself, so they agree with the sqrt(R) term of DEN1NUMN.

## 3. Bug report

**Title:**
```
integrate() of sqrt(w^2) wrong for linear w with non-real coefficients
```

**Body:**
````markdown
Definite integrals of `sqrt(w^2)/x`, `sqrt((p/x+q)^2)` and `1/(x*sqrt(w^2))`, where `w` is linear in `x` with non-real coefficients, come out wrong. For `x` in `[2, 3]`, `1/x - %i*%pi` has positive real part, so `sqrt((1/x - %i*%pi)^2)` equals `1/x - %i*%pi` and the integral is `log(3/2) - %i*%pi`, about `0.405 - 3.142*%i`:

```
(%i1) float(rectform(integrate(sqrt((1/x - %i*%pi)^2), x, 2, 3)));
(%o1) - 3.3126472172917243 %i - 0.3731098381233331
```

The same happens for `integrate(sqrt((1 - %i*x)^2)/x, x, 1, 2)`, which should be `log(2) - %i`. The antiderivative contains `abs(2*%i*x - 2)/(2 - 2*%i*x)` as the sign of the square root, which is not `1` or `-1` for complex arguments:

```
(%i2) integrate(1/(x*sqrt((1 - %i*x)^2)), x);
(%o2) (-abs(2*%i*x-2)*log(2/abs(x)-(2*%i*x)/abs(x)))/(2-2*%i*x)
```
````

## 4. Code patching instructions

### src/irinte.lisp: new predicate NONREAL-SQUARE-P

Tells when R = c*x^2+b*x+a is a square with non-real coefficients.

**Insert** this block **before** the line

```lisp
;; Integrate 1/sqrt(c*x^2+b*x+a).
```

Block:

```lisp
;; True when R = c*x^2+b*x+a is c times the square of a linear form
;; with non-real coefficients, for real X. The formulas below that
;; take D = 0 assume real coefficients.
(defun nonreal-square-p (c b a x)
  (and (not (decl-complexp x))
       (zerop1 ($ratsimp (add (mul b b) (mul -4 c a))))
       (member ($csign (polfoo c b a x)) '($complex $imaginary))))

```

### src/irinte.lisp: DEN1 handles the non-real square first

**Insert** this block **after** the line

```lisp
(defun den1 (c b a x)
```

Block (the second-to-last line starts with a tab):

```lisp
  (when (nonreal-square-p c b a x)
    ;; R = c*(x+b/(2*c))^2. With expr = 2*c*x+b, expr/sqrt(R) is
    ;; constant where sqrt(R) is analytic, and the integral is
    ;; expr/(2*c*sqrt(R))*log(expr).
    (let ((expr (add (mul 2 c x) b)))
      (return-from den1
	(mul* expr (inv (mul 2 c (power (polfoo c b a x) 1//2)))
	      `((%log) ,expr)))))
```

### src/irinte.lisp: DEN1DEN1 handles the non-real square first

**Insert** this block **after** the three lines (inside DEN1DEN1; the second
and third lines start with a tab)

```lisp
    (prog (signdiscrim
	   (signa (checksigntm (simplifya a nil)))
	   exp1)
```

Block (lines start with tabs where the file uses them):

```lisp
       (when (and (not (zerop1 a)) (nonreal-square-p c b a x))
	 ;; del = 0, and exp2/sqrt(R) is constant where sqrt(R) is
	 ;; analytic. The integral is
	 ;;
	 ;;   -exp2/(2*a*sqrt(R))*log(exp2*exp3)
	 (return (mul* -1 exp2 (inv (mul 2 a (power (polfoo c b a x) 1//2)))
		       `((%log) ,(augmult (mul exp3 exp2))))))
```

### tests/rtest_integrate.mac: new tests

**Insert** the tests of section 5, preceded by two blank lines, **before**
the block

```
/**************************************/
/* Leave this at the end of the file! */
```

## 5. Proposed test cases

New, in `tests/rtest_integrate.mac` before the final `[facts(), contexts]`
check (only that last problem's number moves, and the file has no
registered failures). Run: `rtest_integrate` 1126/1126 with the fix, and
problems 1122 to 1125 fail on master.

```
/* sqrt(w^2) for a non-real linear w: R = w^2 has zero discriminant
   but non-real coefficients. sqrt(w^2) is w where Re(w) > 0. */

block([r : integrate(sqrt((1/x - %i*%pi)^2), x, 2, 3)],
  is(cabs(float(rectform(r)) - float(log(3/2) - %i*%pi)) < 1e-12));
true$

block([r : integrate(sqrt((1 - %i*x)^2)/x, x, 1, 2)],
  is(cabs(float(rectform(r)) - float(log(2) - %i)) < 1e-12));
true$

block([r : integrate(1/(x*sqrt((1 - %i*x)^2)), x, 1, 2)],
  is(cabs(float(rectform(r))
          - float(rectform(log(2) - log(1 - 2*%i) + log(1 - %i))))
     < 1e-12));
true$

block([r : integrate(sqrt((x - %i)^2)/x, x, 1/2, 2)],
  is(cabs(float(rectform(r)) - float(3/2 - %i*log(4))) < 1e-12));
true$
```

The expected values are derived by hand from sqrt(w^2) = w where Re(w) > 0
(partial fractions for the third), and agree with quad_qags. The tests
compare numbers because the symbolic results are long sums of logs and
square roots that do not simplify to the closed form.

## 6. Proposed Git commit message

```
Fix integrate() of sqrt(w^2) for non-real w

For a linear w with non-real coefficients, the irinte code integrates
sqrt(w^2)/x and 1/(x*sqrt(w^2)) with the real formulas for a quadratic
with zero discriminant. Those use abs(e)/e as the sign of sqrt(R),
which is not 1 or -1 when e is complex, so definite integrals came out
wrong. integrate(sqrt((1/x - %i*%pi)^2), x, 2, 3) gave about
-0.373-3.313*%i instead of log(3/2)-%i*%pi.

DEN1 and DEN1DEN1 now treat this case first: when the discriminant is
zero by ratsimp and csign finds R non-real for real x, they return
e/sqrt(R) times a logarithm, where e/sqrt(R) is constant on each region
where sqrt(R) is analytic. The test is exact, so it also catches a
purely imaginary leading coefficient, which the realpart sign tests of
irinte do not see as a zero discriminant. Real coefficients and a
complex variable take the old paths.

AI-Assisted-By: Claude Opus 5.5
```
