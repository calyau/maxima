# Handover 3 of 5: rectform() and conjugate() follow csign() on unknown functions

## 1. Summary

**rectform(), realpart(), imagpart() and conjugate() take an unknown function to be real for real arguments, as csign() does.**

After handover 2, `csign(f(x))` is `pnz` and `csign(f(%i))` is `complex`, but rectform and conjugate still treated every unknown function call as possibly complex, so `rectform(f(x))` gave realpart and imagpart noun forms. Now all of them decide by `REAL-CALL-P`, and a function declared complex is complex for every argument in all of them.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`, on branch `claude/sign-any-complex-1797620996`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. Apply this one on top of handover 2. Land handover 5 (orthopoly) together with this one, or soon after: until then, `rectform(legendre_q(n, x))` with `x > 1` returns `legendre_q(n, x)`, which is complex there.

## 2. Reproducer/Demo

**Old** (with handovers 1 and 2 applied, executed on a build of that state):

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

Master gives the same, except that `%o6` is `pnz` there. Handover 2 fixed that.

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

Internals: the clause for subscripted variables at the end of `RISPLIT` and a new clause at the end of `SIMP-CONJUGATE` call `REAL-CALL-P`, which now also answers false for a function declared complex. Unlike csign, they consult no facts about the call itself, so after `assume(f(z) > 0)` for a `z` declared complex, `csign(f(z))` is `pos` while `rectform(f(z))` stays a noun form. The documentation of `rectform` says so. The `REAL-VALUED-TEST` clause that handover 2 added to `RISPLIT` is subsumed by it and goes away, along with an old comment saying that rectform takes all functions to be real.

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

(Outputs from the executed runs above, `display2d` false, renumbered.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it. The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `doc/info/MathFunctions.texi.m4`, in `@deffn {Function} conjugate (@var{x})`

**Replace** this block:

```
Returns the complex conjugate of @var{x}.
```

with:

```
Returns the complex conjugate of @var{x}. A function call that is real,
as described under @mrefcomma{rectform} is its own conjugate.
```

### 4.2 `doc/info/MathFunctions.texi.m4`, in `@deffn {Function} rectform (@var{expr})`

**Insert** the code below right after this block, after a blank line:

```
directly, use @mrefdot{real_imag_part}
```

Insert:

```
A function call counts as real where @mref{csign} finds it real from
the function and its arguments. A function declared real is real for every
argument. Any other function is taken to be real for real arguments, unless
it is declared complex or known not to be real there, as
@code{log_gamma(x)} is for a negative @var{x}. So @code{rectform(f(x))}
returns @code{f(x)}, but @code{rectform(f(%i))} returns
@code{realpart(f(%i)) + %i imagpart(f(%i))}. @mrefcomma{realpart}
@mref{imagpart} and @mref{conjugate} decide in the same way. Unlike
@mrefcomma{csign} they don't consult facts from @mref{assume} about the
call itself: after @code{assume(f(z) > 0)}, for a @var{z} declared
complex, @code{csign(f(z))} returns @code{pos}, but @code{rectform(f(z))}
returns a noun form.
```

### 4.3 `src/compar.lisp`, in or after `(defun pos-integer-arg-p (a)`

**Replace** this block:

```lisp
;; property, is real for every argument, one with the REAL-VALUED-TEST
;; property where its test says so, for a call that is not subscripted. Any
;; other function is taken to be real for real arguments, as undeclared
;; functions are, but not for others. A subscripted variable is real. A call
;; that binds a variable, such as 'integrate(f(x), x, a, b), is decided by
;; REAL-DUMMY-CALL-P. The outermost call binds *SIGN-MEMO* and *REAL-MEMO*.
```

with:

```lisp
;; property, is real for every argument, one declared complex for none, and
;; one with the REAL-VALUED-TEST property where its test says so, for a call
;; that is not subscripted. Any other function is taken to be real for real
;; arguments, as undeclared functions are, but not for others. A subscripted
;; variable is real. A call that binds a variable, such as
;; 'integrate(f(x), x, a, b), is decided by REAL-DUMMY-CALL-P. CSIGN,
;; RECTFORM and CONJUGATE all decide by this. The outermost call binds
;; *SIGN-MEMO* and *REAL-MEMO*.
```

### 4.4 `src/compar.lisp`, in or after `(defun real-call-p-1 (x)`

**Insert** the code below right after this block:

```lisp
               (and (symbolp op) (decl-realp op)))
           t)
```

Insert:

```lisp
          ((and (symbolp op) (decl-complexp op))
           nil)
```

### 4.5 `src/compar.lisp`, in or after `(defun real-dummy-call-p (x)`

**Replace** this block:

```lisp
;; sign. REAL-CALL-P reads it, and so do RISPLIT and SIMP-CONJUGATE.
```

with:

```lisp
;; sign. REAL-CALL-P and SIMP-CONJUGATE read it.
```

### 4.6 `src/conjugate.lisp`, in or after `(defun simp-conjugate (e f z)`

**Insert** the code below right after this block, after a blank line:

```lisp
	 	 (funcall f (append (margs (mop e)) (margs e))))
```

Insert:

```lisp
	;; Any other function that is real for these arguments, as csign
	;; finds.
	((real-call-p e) e)
```

### 4.7 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Replace** this block:

```lisp
           (cons l 0))
          ((let ((test (safe-get (mop l) 'real-valued-test)))
             (and test (not (decl-complexp (mop l))) (funcall test l)))
           ;; A function that is real for these arguments, as csign finds.
           (cons l 0))
```

with:

```lisp
           (cons l 0))
```

### 4.8 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Replace** this block:

```lisp
                 (mul (div 1 2) '$%i (sub conjugate l)))))))
;;; A MAJOR ASSUMPTION:
;;;  All random functions are pure real, regardless of argument.
;;;  This is evidently assumed by some of the integration functions.
;;;  Perhaps the best compromise is to return 'realpart/'imagpart
;;;   under the control of a switch set by the integrators.  First
;;;   all such dependencies must be found in the integ
```

with:

```lisp
                 (mul (div 1 2) '$%i (sub conjugate l)))))))
```

### 4.9 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Replace** this block:

```lisp
          (($subvarp l)
           ;; return a real answer for subscripted variable
```

with:

```lisp
          ((real-call-p l)
           ;; A subscripted variable, or a function that is real for these
           ;; arguments, as csign finds.
```

### 4.10 `src/testsuite.lisp`, in or after `(defparameter $testsuite_files`

**Replace** this block:

```lisp
          ((mlist simp) 20 25 28 29 30 36 37 39 86))
```

with:

```lisp
          ((mlist simp) 20 25 28 29 36 37 39 86))
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended after the blocks of handover 2, before the closing block that starts with `/* Leave this at the end of the file! */`:

```
/* Bug #5612: "csign() and rectform() disagree on whether an unknown function is real" */

block([z],
  local(z),
  declare(z, complex),
  [csign(f(x)), rectform(f(x)), realpart(f(x)), imagpart(f(x)), conjugate(f(x)),
   csign(f(z)), is(rectform(f(z)) = f(z)), is(conjugate(f(z)) = f(z)),
   is(rectform(f(%i)) = f(%i))]);
[pnz, f(x), f(x), 0, f(x), complex, false, false, false]$

/* A variable bound in a held call is not the variable of the same name outside it */
block(
  assume(x > 0),
  [is(imagpart('limit(log(x), x, -1)) = 0), is(imagpart('at(sqrt(x), x = -1)) = 0),
   is(conjugate('integrate(sqrt(x), x, -2, -1)) = 'integrate(sqrt(x), x, -2, -1))],
  [%%, forget(x > 0)][1]);
[false, false, false]$
```

**Modified**, `tests/rtestconjugate.mac`: undeclared functions of a real argument are now real, so their conjugate is the call itself.

Old:

```
is(op(conjugate(f[6](x))) = 'conjugate);
true$
```

New:

```
conjugate(f[6](x));
f[6](x)$
```

Old:

```
'conjugate(psi(x));
conjugate(atan[i](x));
'conjugate(atan[i](x));
```

New:

```
psi(x);
conjugate(atan[i](x));
atan[i](x);
```

**Modified**, `tests/rtest_integrate.mac`, the test with `declare(r, complex)`. Its expected value is simplified outside the block, where `r` is not complex, so `conjugate(r(x))` there now simplifies to `r(x)`. The comparison moves into the block. The results themselves are unchanged.

Old:

```
  [integrate(conjugate(r(x)), r(x)), integrate(r(x)*conjugate(r(x)), r(x))]);
['integrate(conjugate(r(x)), r(x)), 'integrate(r(x)*conjugate(r(x)), r(x))]$
```

New:

```
  is([integrate(conjugate(r(x)), r(x)), integrate(r(x)*conjugate(r(x)), r(x))]
     = ['integrate(conjugate(r(x)), r(x)), 'integrate(r(x)*conjugate(r(x)), r(x))]));
true$
```

**Now passing**: `tests/rtest_limit_gruntz.mac` problem 30, `limit(psi[0](psi[0](psi[0](x))), x, inf)`, gives the expected `inf`. Hunk 4.10 removes it from the known failures.

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate`, `rtest_integrate`, `rtest_limit_gruntz` and `rtest_maxmin` gave no unexpected errors (2,515 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,915 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
rectform(), conjugate(): agree with csign()

csign() takes a function it knows nothing about to be real for real
arguments, as it does with undeclared variables. rectform(),
realpart(), imagpart() and conjugate() took the same function to be
complex for all arguments. So csign(f(x)) was pnz while rectform(f(x))
was 'realpart(f(x))+%i*'imagpart(f(x)) and conjugate(f(x)) stayed a
noun form. Now they all decide as csign() does. rectform(f(x)) and
conjugate(f(x)) are f(x), while rectform(f(%i)) and conjugate(f(z))
for a z declared complex stay noun forms. A function declared complex
is complex for every argument in all of them.

Tests in rtestconjugate for bugs 1488359 and #4505 expected noun forms
for conjugate(f[6](x)), conjugate(psi(x)) and conjugate(atan[i](x)),
which are now the function itself. A test in rtest_integrate simplified
its expected value outside the block that declares r complex, and now
compares inside it. limit(psi[0](psi[0](psi[0](x))), x, inf) now gives
inf, so it leaves the known failures of rtest_limit_gruntz.

This fixes bug #5612.

AI-Assisted-By: Claude Opus 5.5
```
