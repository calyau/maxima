# Handover 5 of 5: orthopoly functions that are complex for real arguments

## 1. Summary

**orthopoly tells csign(), rectform() and conjugate() where its functions are real. Needs the agreement of Barton Willis, orthopoly's maintainer.**

`legendre_q` and `assoc_legendre_q` are complex outside [-1, 1], and so is `assoc_legendre_p` unless its degree is an integer and its order even. `spherical_hankel1` and `spherical_hankel2` are complex for real arguments in general, and are declared complex, though they are real at some points, such as `spherical_hankel1(0, %pi/2)` = `2/%pi`. `spherical_harmonic` is complex in general. It now counts as real where its order or its angle phi is 0, which is sufficient but not necessary: `spherical_harmonic(n, 1, a, %pi)` is real too, and csign still says `complex` for it. csign() took all of them to be real for real arguments, so `abs(spherical_hankel1(n, x)^2)` simplified to `spherical_hankel1(n, x)^2`. After handover 3, `rectform(legendre_q(n, x))` with `x > 1` also returns `legendre_q(n, x)`.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. Apply this one on top of handover 4, ideally together with handover 3.

## 2. Reproducer/Demo

**Old** (with handovers 1 to 4 applied, executed on a build of that state):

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

**New** (with this patch, executed on a build of exactly this state):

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

Master gives the same as the old run, except `%o6`, which is the realpart and imagpart noun form there, as in the new run. Handover 3 makes rectform follow csign, so without this handover `rectform(legendre_q(n, x))` would turn wrong.

Internals: `legendre_q`, `assoc_legendre_q`, `assoc_legendre_p` and `spherical_harmonic` get `REAL-VALUED-TEST` properties, and `spherical_hankel1` and `spherical_hankel2` are declared complex. The polynomial families and `spherical_bessel_j` and `spherical_bessel_y` are defined only for an integer degree, where they are real for real arguments, so they keep the default.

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

The same holds for `assoc_legendre_q` and `assoc_legendre_p` outside [-1, 1], for `spherical_hankel1` and `spherical_hankel2` at any real argument, and for `spherical_harmonic` in general. `abs` simplifies on the strength of it:

```
(%i5) csign(spherical_hankel1(n, x));
(%o5) pnz
(%i6) abs(spherical_hankel1(n, x)^2);
(%o6) spherical_hankel1(n,x)^2
```
````

(Outputs from the executed run on master, `display2d` false, renumbered.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it. The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `share/orthopoly/orthopoly.lisp`

**Append** the code below at the very end of the file, after this block, after a blank line:

```lisp
	(t (merror "A weight for ~:M isn't known to Maxima" fn))))
```

Append:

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

;; assoc_legendre_p(n, m, x) is real for real n and m and -1 <= x <= 1. For an
;; integer n it is (1 - x^2)^(m/2) times a polynomial, which is real for any
;; real x when m is even.
(defun real-assoc-legendre-p (e)
  (destructuring-bind (n m x) (cdr e)
    (and (real-arg-p n)
         (real-arg-p m)
         (real-arg-p x)
         (or (and (maxima-integerp n)
                  (or ($evenp m) ($featurep m '$even)))
             (and (nonneg-arg-p (add 1 x)) (nonneg-arg-p (sub 1 x)))))))

;; spherical_harmonic(n, m, theta, phi) has the factor exp(%i*m*phi). It is
;; real where m or phi is 0, and taken to be real nowhere else.
(defun real-spherical-harmonic (e)
  (destructuring-bind (n m theta phi) (cdr e)
    (declare (ignore n theta))
    (and (every #'real-arg-p (cdr e))
         (or (eql m 0) (zerop1 phi)))))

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

**New**, appended to `share/orthopoly/rtest_orthopoly.mac`, in the file's own style (`;` after the expected values, facts set and removed by their own tests). No known failures are registered for it.

```
/* csign, rectform and conjugate know where these functions are real */

(assume(-1 < y, y < 1, x > 1), 0);
0;

map(csign, [legendre_q(n, y), legendre_q(n, x), assoc_legendre_q(n, m, y),
  assoc_legendre_q(n, m, x), assoc_legendre_p(n, m, y),
  assoc_legendre_p(n, m, x), assoc_legendre_p(n, 2, x),
  spherical_harmonic(n, 0, y, x), spherical_harmonic(n, m, y, x),
  spherical_hankel1(n, x), spherical_hankel2(n, x)]);
[pnz, complex, pnz, complex, pnz, complex, complex, pnz, complex, complex, complex];

[rectform(legendre_q(n, y)), conjugate(legendre_q(n, y)),
  imagpart(assoc_legendre_p(n, m, y))];
[legendre_q(n, y), legendre_q(n, y), 0];

[is(rectform(legendre_q(n, x)) = legendre_q(n, x)),
  is(conjugate(legendre_q(n, x)) = legendre_q(n, x)),
  is(conjugate(spherical_hankel1(n, x)) = spherical_hankel1(n, x))];
[false, false, false];

block([k],
  local(k),
  declare(k, integer),
  [csign(assoc_legendre_p(k, 2, x)), csign(assoc_legendre_p(1/2, 2, x)),
   csign(spherical_harmonic(n, m, y, 0)), csign(spherical_harmonic(n, m, y, 1))]);
[pnz, complex, pnz, complex];

(forget(-1 < y, y < 1, x > 1), 0);
0;
```

Run on a build of exactly this state: `rtest_orthopoly` passed 216 of 216. The full suite, share tests included, on a build of the final state (all five handovers) gave 22,952 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
orthopoly: tell csign() where functions are real

csign(), rectform() and conjugate() take a function to be real for real
arguments unless told otherwise. But legendre_q and assoc_legendre_q are
complex outside [-1, 1], and so is assoc_legendre_p unless its degree is
an integer and its order even. legendre_q(0, 2.0) has imaginary part
%pi/2. spherical_hankel1 and spherical_hankel2 are complex for real
arguments in general, though real at some points, such as
spherical_hankel1(0, %pi/2) = 2/%pi, and spherical_harmonic is complex
in general. So csign(legendre_q(n, x)) for x > 1 was pnz, and
abs(spherical_hankel1(n, x)^2) simplified to spherical_hankel1(n, x)^2.
Now csign(), rectform() and conjugate() know where these functions are
real. spherical_harmonic counts as real where its order or its angle phi
is 0, though it is also real at some other points, such as phi = %pi.

The polynomial families, spherical_bessel_j and spherical_bessel_y are
defined only for an integer degree, where they are real for real
arguments, so they keep the default.

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
