# Handover 4 of 4: orthopoly functions that are complex for real arguments

## 1. Summary

**orthopoly tells csign(), rectform() and conjugate() where its functions are real. Needs the agreement of Barton Willis, orthopoly's maintainer.**

`legendre_q`, `assoc_legendre_q` and `assoc_legendre_p` are complex outside [-1, 1], `spherical_hankel1` and `spherical_hankel2` for any real argument, and `spherical_harmonic` unless its order is 0. csign() took all of them to be real for real arguments, so `abs(spherical_hankel1(n, x)^2)` simplified to `spherical_hankel1(n, x)^2`. After handover 2, `rectform(legendre_q(n, x))` with `x > 1` would also return `legendre_q(n, x)`.

Landing order: apply on top of handover 3, ideally together with handover 2.

## 2. Reproducer/Demo

**Old** (after handover 3, executed on the build with handovers 1 to 4 and the `orthopoly.lisp` from before this patch, which is the same state):

```
(%i1) display2d:false
(%i2) load(orthopoly)
(%i3) assume(x > 1)
(%i4) csign(legendre_q(n,x))
(%o4) pnz
(%i5) rectform(float(legendre_q(0,2.0)))
(%o5) 1.5707963267948966*%i+0.5493061443340549
(%i6) rectform(legendre_q(n,x))
(%o6) legendre_q(n,x)
(%i7) csign(spherical_hankel1(n,x))
(%o7) pnz
(%i8) abs(spherical_hankel1(n,x)^2)
(%o8) spherical_hankel1(n,x)^2
(%i9) csign(spherical_harmonic(n,m,a,b))
(%o9) pnz
```

**New** (with this patch, executed):

```
(%i1) display2d:false
(%i2) load(orthopoly)
(%i3) assume(x > 1)
(%i4) csign(legendre_q(n,x))
(%o4) complex
(%i5) rectform(float(legendre_q(0,2.0)))
(%o5) 1.5707963267948966*%i+0.5493061443340549
(%i6) rectform(legendre_q(n,x))
(%o6) 'realpart(legendre_q(n,x))+%i*'imagpart(legendre_q(n,x))
(%i7) csign(spherical_hankel1(n,x))
(%o7) complex
(%i8) abs(spherical_hankel1(n,x)^2)
(%o8) abs(spherical_hankel1(n,x))^2
(%i9) csign(spherical_harmonic(n,m,a,b))
(%o9) complex
```

`%o5` shows that `legendre_q(0, 2.0)` is complex, so `%o4` and `%o6` of the old run were wrong.

The polynomial families (`legendre_p`, `chebyshev_t`, `jacobi_p`, ...) and `spherical_bessel_j`, `spherical_bessel_y` keep the default, real for real arguments: orthopoly defines them only for an integer degree, where that holds, and returns a noun form otherwise.

Internals: the patch gives `legendre_q`, `assoc_legendre_q`, `assoc_legendre_p` and `spherical_harmonic` the `REAL-VALUED-TEST` properties that handover 1 introduced, using its helpers `REAL-ARG-P`, `POS-ARG-P` and `NONNEG-ARG-P`, and declares the two Hankel functions complex in the global context, guarded so that loading orthopoly twice adds no second fact.

## 3. Bug report

No existing ticket found (searched the tracker for these function names with csign and rectform).

**Title:**
```
csign() takes legendre_q, spherical_hankel1 and other orthopoly functions to be real where they are complex
```

**Body:**
````markdown
`csign` takes `legendre_q(n, x)` to be real for `x > 1`, where it is complex:

```
(%i1) load(orthopoly)$
(%i2) assume(x > 1)$
(%i3) csign(legendre_q(n, x));
(%o3) pnz
(%i4) rectform(float(legendre_q(0, 2.0)));
(%o4) 1.5707963267948966*%i+0.5493061443340549
```

The same holds for `assoc_legendre_q` and `assoc_legendre_p` outside [-1, 1], for `spherical_hankel1` and `spherical_hankel2` at any real argument, and for `spherical_harmonic` unless its order is 0. `abs` simplifies on the strength of it:

```
(%i5) csign(spherical_hankel1(n, x));
(%o5) pnz
(%i6) abs(spherical_hankel1(n, x)^2);
(%o6) spherical_hankel1(n,x)^2
```
````

(Outputs from the executed master run, `display2d` false, renumbered.)

## 4. Code patching instructions

### 4.1 `share/orthopoly/orthopoly.lisp`: say where the functions are real

**Append** this block at the very end of the file, after a blank line. The file currently ends with this form, followed by a few blank lines, which stay where they are:

```lisp
	(t (merror "A weight for ~:M isn't known to Maxima" fn))))
```

```lisp
;; Where these functions are real. CSIGN, RECTFORM and CONJUGATE take any
;; other function of this package to be real for real arguments (REAL-CALL-P
;; in src/compar.lisp).

;; legendre_q(n, x) and assoc_legendre_q(n, m, x) are real for real n and m
;; and -1 < x < 1.
(defun real-legendre-q (e)
  (let ((x (car (last e))))
    (and (every #'real-arg-p (cdr e))
         (pos-arg-p (add 1 x))
         (pos-arg-p (sub 1 x)))))

;; assoc_legendre_p(n, m, x) has the factor (1 - x^2)^(m/2), which is real
;; for -1 <= x <= 1 or an even m.
(defun real-assoc-legendre-p (e)
  (destructuring-bind (n m x) (cdr e)
    (and (real-arg-p n)
         (real-arg-p m)
         (real-arg-p x)
         (or ($evenp m)
             ($featurep m '$even)
             (and (nonneg-arg-p (add 1 x)) (nonneg-arg-p (sub 1 x)))))))

;; spherical_harmonic(n, m, theta, phi) has the factor exp(%i*m*phi).
(defun real-spherical-harmonic (e)
  (and (every #'real-arg-p (cdr e))
       (eql (third e) 0)))

(putprop '$legendre_q 'real-legendre-q 'real-valued-test)
(putprop '$assoc_legendre_q 'real-legendre-q 'real-valued-test)
(putprop '$assoc_legendre_p 'real-assoc-legendre-p 'real-valued-test)
(putprop '$spherical_harmonic 'real-spherical-harmonic 'real-valued-test)

(let ((context '$global))
  (dolist (f '($spherical_hankel1 $spherical_hankel2))
    (unless (kindp f '$complex)
      (true* `(kind ,f $complex)))))
```

## 5. Proposed test cases

**New**, appended to `share/orthopoly/rtest_orthopoly.mac` (no known failures are registered for it). Fill in the bug number once filed.

```
/* Bug #NNNN: "csign() takes legendre_q, spherical_hankel1 and other orthopoly functions to be real where they are complex" */

block([x, y],
  local(x, y),
  assume(-1 < y, y < 1, x > 1),
  map(csign, [legendre_q(n, y), legendre_q(n, x), assoc_legendre_q(n, m, y), assoc_legendre_q(n, m, x),
    assoc_legendre_p(n, m, y), assoc_legendre_p(n, m, x), assoc_legendre_p(n, 2, x), spherical_harmonic(n, 0, y, x),
    spherical_harmonic(n, m, y, x), spherical_hankel1(n, x), spherical_hankel2(n, x)]));
[pnz, complex, pnz, complex, pnz, complex, pnz, pnz, complex, complex, complex]$

block([x, y],
  local(x, y),
  assume(-1 < y, y < 1, x > 1),
  [rectform(legendre_q(n, y)), conjugate(legendre_q(n, y)), imagpart(assoc_legendre_p(n, m, y)),
   is(rectform(legendre_q(n, x)) = legendre_q(n, x)), is(conjugate(legendre_q(n, x)) = legendre_q(n, x)),
   is(conjugate(spherical_hankel1(n, x)) = spherical_hankel1(n, x)), abs(spherical_hankel1(n, x)^2)]);
[legendre_q(n, y), legendre_q(n, y), 0, false, false, false, abs(spherical_hankel1(n, x))^2]$
```

Run on the build with handovers 1 to 4: appended to a scratch copy of the current `rtest_orthopoly.mac` with the facts check, all 213 tests passed. The full suite, share tests included, failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
orthopoly: tell csign() where functions are real

csign() takes a function to be real for real arguments unless told
otherwise, so it called legendre_q(n, x) with x > 1 and
spherical_hankel1(n, x) real, and abs(spherical_hankel1(n, x)^2)
simplified to spherical_hankel1(n, x)^2. But legendre_q,
assoc_legendre_q and assoc_legendre_p are complex outside [-1, 1],
spherical_hankel1 and spherical_hankel2 are complex for real
arguments, and spherical_harmonic is real only for order 0. Now
csign(), rectform() and conjugate() know this.

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
