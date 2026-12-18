# Handover 2 of 4: rectform() and conjugate() follow csign() on unknown functions

## 1. Summary

**rectform(), realpart(), imagpart() and conjugate() take an unknown function to be real for real arguments, as csign() does.**

After handover 1, `csign(f(x))` is `pnz` and `csign(f(%i))` is `complex`, but rectform and conjugate still treated every unknown function call as possibly complex, so `rectform(f(x))` gave realpart/imagpart nouns. Now all of them decide by `REAL-CALL-P`.

Landing order: apply on top of handover 1. Land handover 4 (orthopoly) with this one or right after it, see the end of section 2.

## 2. Reproducer/Demo

**Old** (after handover 1, executed on a build of exactly that state):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(f(x))
(%o3) pnz
(%i4) rectform(f(x))
(%o4) 'realpart(f(x))+%i*'imagpart(f(x))
(%i5) conjugate(f(x))
(%o5) conjugate(f(x))
(%i6) csign(f(z))
(%o6) complex
(%i7) rectform(f(z))
(%o7) 'realpart(f(z))+%i*'imagpart(f(z))
```

**New** (with this patch, executed on a build of exactly this state):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(f(x))
(%o3) pnz
(%i4) rectform(f(x))
(%o4) f(x)
(%i5) conjugate(f(x))
(%o5) f(x)
(%i6) csign(f(z))
(%o6) complex
(%i7) rectform(f(z))
(%o7) 'realpart(f(z))+%i*'imagpart(f(z))
```

Internals: `RISPLIT` used to fall back to realpart/imagpart nouns for any function call it had no rule for, and `SIMP-CONJUGATE` to a `conjugate` noun. Both now return the call itself when `REAL-CALL-P` says it is real. `REAL-CALL-P` also learns that a function declared complex is never real, which `RISPLIT` checked on its own before. The separate `REAL-VALUED-TEST` clause that handover 1 added to `RISPLIT` becomes redundant and goes.

**Side effect until handover 4 lands.** orthopoly functions are not declared yet, so with this patch alone `rectform(legendre_q(n, x))` with `x > 1` returns `legendre_q(n, x)` (`%o6`), though the value is complex (`%o5`). Master returns realpart/imagpart nouns there. Executed on the state after handovers 1 to 3, with the old `orthopoly.lisp`:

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

## 3. Bug report

Already filed as bug #5612, with this title. No new ticket is needed. For reference:

**Title:**
```
csign() and rectform() disagree on whether an unknown function is real
```

**Body:**
````markdown
`csign` takes a function it knows nothing about to be real for real arguments, but `rectform` and `conjugate` take it to be possibly complex:

```
(%i1) csign(f(x));
(%o1) pnz
(%i2) rectform(f(x));
(%o2) 'realpart(f(x))+%i*'imagpart(f(x))
(%i3) conjugate(f(x));
(%o3) conjugate(f(x))
```

Either `f(x)` is real, and then `rectform(f(x))` should be `f(x)`, or it is not, and then `csign(f(x))` should not be `pnz`. `abs`, `sqrt` and others use `csign`, so the two views give inconsistent results.
````

(Outputs from the executed runs above, `display2d` false.)

## 4. Code patching instructions

The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `src/compar.lisp`: REAL-CALL-P: a function declared complex is never real

**Replace** this block:

```lisp
;; Whether the call X of a function, or of a subscripted function, is real as
;; far as Maxima can tell. A function declared real, or with the REAL-VALUED
;; property, is real for every argument, one with the REAL-VALUED-TEST
;; property where its test says so. Any other function is taken to be real
;; for real arguments, as undeclared functions are, but not for others. A
;; subscripted variable is real.
(defun real-call-p (x)
  (let* ((subfunp (mqapplyp x))
         (op (if subfunp (subfunname x) (caar x)))
         (test (safe-get op 'real-valued-test)))
    (cond ((or ($subvarp x)
               (safe-get op 'real-valued)
               (and (symbolp op) (decl-realp op)))
           t)
          (test (funcall test x))
```

with:

```lisp
;; Whether the call X of a function, or of a subscripted function, is real as
;; far as Maxima can tell. A function declared real, or with the REAL-VALUED
;; property, is real for every argument, one declared complex for none, and
;; one with the REAL-VALUED-TEST property where its test says so. Any other
;; function is taken to be real for real arguments, as undeclared functions
;; are, but not for others. A subscripted variable is real. CSIGN, RECTFORM
;; and CONJUGATE all decide by this.
(defun real-call-p (x)
  (let* ((subfunp (mqapplyp x))
         (op (if subfunp (subfunname x) (caar x)))
         (test (safe-get op 'real-valued-test)))
    (cond ((or ($subvarp x)
               (safe-get op 'real-valued)
               (and (symbolp op) (decl-realp op)))
           t)
          ((and (symbolp op) (decl-complexp op))
           nil)
          (test (funcall test x))
```

### 4.2 `src/compar.lisp`: update a comment

**Replace** this block:

```lisp
;; nothing about the sign. REAL-CALL-P reads it, and so do RISPLIT and
;; SIMP-CONJUGATE.
```

with:

```lisp
;; nothing about the sign. REAL-CALL-P and SIMP-CONJUGATE read it.
```

### 4.3 `src/conjugate.lisp`: a call that is real for its arguments is its own conjugate

**Insert** this block, with a blank line before it, **after** this block near the end of `SIMP-CONJUGATE` (the second line starts with a tab, a space and a tab):

```lisp
	((setq f (and ($subvarp (mop e)) (get (caar (mop e)) 'specsimp) (get (caar (mop e)) 'conjugate-function)))
	 	 (funcall f (append (margs (mop e)) (margs e))))
```

```lisp
	;; Any other function that is real for these arguments, as csign
	;; finds.
	((real-call-p e) e)
```

### 4.4 `src/rpart.lisp`: drop the clause that 4.6 makes redundant

**Delete** this block in `RISPLIT`:

```lisp
          ((let ((test (safe-get (mop l) 'real-valued-test)))
             (and test (funcall test l)))
           ;; A function that is real for these arguments, as csign finds.
           (cons l 0))
```

### 4.5 `src/rpart.lisp`: drop a stale comment

**Delete** this block in `RISPLIT`:

```lisp
;;; A MAJOR ASSUMPTION:
;;;  All random functions are pure real, regardless of argument.
;;;  This is evidently assumed by some of the integration functions.
;;;  Perhaps the best compromise is to return 'realpart/'imagpart
;;;   under the control of a switch set by the integrators.  First
;;;   all such dependencies must be found in the integ
```

### 4.6 `src/rpart.lisp`: a call that is real for its arguments is its own real part

**Replace** this block in `RISPLIT`:

```lisp
          (($subvarp l)
           ;; return a real answer for subscripted variable
           (cons l 0))
```

with:

```lisp
          ((real-call-p l)
           ;; A subscripted variable, or a function that is real for these
           ;; arguments, as csign finds.
           (cons l 0))
```

### 4.7 `src/testsuite.lisp`: rtest_limit_gruntz problem 30 now passes

**Replace** this line:

```lisp
          ((mlist simp) 20 25 28 29 30 36 37 39 86))
```

with:

```lisp
          ((mlist simp) 20 25 28 29 36 37 39 86))
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended after the blocks of handover 1, before the closing block that starts with `/* Leave this at the end of the file! */`:

```
/* Bug #5612: "csign() and rectform() disagree on whether an unknown function is real" */

block([z],
  local(z),
  declare(z, complex),
  [csign(f(x)), rectform(f(x)), realpart(f(x)), imagpart(f(x)), conjugate(f(x)), csign(f(z)),
   is(rectform(f(z)) = f(z)), is(conjugate(f(z)) = f(z)), is(rectform(f(%i)) = f(%i))]);
[pnz, f(x), f(x), 0, f(x), complex, false, false, false]$
```

**Modified**, `tests/rtestconjugate.mac`: undeclared functions of a real argument are now real, so their conjugate is the call itself.

Old:

```
/* Test for bug 1488359 */

is(op(conjugate(f[6](x))) = 'conjugate);
true$
```

New:

```
/* Test for bug 1488359 */

conjugate(f[6](x));
f[6](x)$
```

Old:

```
/* Bug #4505: "rectform(psi(x))"
   Test that conjugate ignores subscripted functions without a subscript (psi)
   and non-subscripted functions with a subscript (atan). */
conjugate(psi(x));
'conjugate(psi(x));
conjugate(atan[i](x));
'conjugate(atan[i](x));
```

New:

```
/* Bug #4505: "rectform(psi(x))"
   Test that conjugate ignores subscripted functions without a subscript (psi)
   and non-subscripted functions with a subscript (atan). */
conjugate(psi(x));
psi(x);
conjugate(atan[i](x));
atan[i](x);
```

**Modified**, `tests/rtest_integrate.mac`, the test with `declare(r, complex)`. Its expected value is simplified outside the block, where `r` is not complex, so `conjugate(r(x))` there now simplifies to `r(x)`. The comparison moves into the block. The results themselves are unchanged.

Old:

```
block([r, x],
  local(r),
  declare(r, complex),
  [integrate(conjugate(r(x)), r(x)), integrate(r(x)*conjugate(r(x)), r(x))]);
['integrate(conjugate(r(x)), r(x)), 'integrate(r(x)*conjugate(r(x)), r(x))]$
```

New:

```
block([r, x],
  local(r),
  declare(r, complex),
  is([integrate(conjugate(r(x)), r(x)), integrate(r(x)*conjugate(r(x)), r(x))]
     = ['integrate(conjugate(r(x)), r(x)), 'integrate(r(x)*conjugate(r(x)), r(x))]));
true$
```

**Now passing**: `tests/rtest_limit_gruntz.mac` problem 30, `limit(psi[0](psi[0](psi[0](x))), x, inf)` gives the expected `inf`. Hunk 4.7 removes it from the known failures.

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate`, `rtest_integrate` and `rtest_limit_gruntz` in full gave no unexpected errors (2,376 tests). The new block, reindented as above, ran as a scratch file on the build with handovers 1 to 4 and passed. The full suite there, share tests included, failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Make csign(), rectform() and conjugate() agree

csign() takes a function it knows nothing about to be real for real
arguments, but rectform(), realpart(), imagpart() and conjugate() took
it to be possibly complex. So csign(f(x)) was pnz, while rectform(f(x))
was 'realpart(f(x))+%i*'imagpart(f(x)) and conjugate(f(x)) stayed
unevaluated. Now they all follow csign(): rectform(f(x)) and
conjugate(f(x)) are f(x), and f(z) for a complex z, or f(%i), is still
left alone.

Some tests expected the old noun forms and were updated.
rtest_limit_gruntz problem 30 now passes.

This fixes bug #5612.

AI-Assisted-By: Claude Opus 5.5
```
