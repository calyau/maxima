# Handover 3 of 5: rectform() and conjugate() follow csign() on unknown functions

## 1. Summary

**rectform(), realpart(), imagpart() and conjugate() take an unknown function to be real for real arguments, as csign() does.**

After handover 2, `csign(f(x))` is `pnz` and `csign(f(%i))` is `complex`, but rectform and conjugate still treated every unknown function call as possibly complex, so `rectform(f(x))` gave realpart and imagpart noun forms. Now all of them decide about a function call by `REAL-CALL-P`, and a function declared complex is complex for every argument in all of them. rectform also splits a held integral, derivative, sum or Laplace transform only where csign finds the arguments after its variable real, so for a `z` declared complex `imagpart('integrate(x, x, 0, z))` is a noun form, not 0.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. Apply this one on top of handover 2. Land handover 5 (orthopoly) together with this one, or soon after: until then, `rectform(legendre_q(n, x))` with `x > 1` returns `legendre_q(n, x)`, which is complex there.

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

Internals: the clause for subscripted variables at the end of `RISPLIT` now calls `REAL-CALL-P`, which covers them too. `SIMP-CONJUGATE` gets two clauses: one early, for a function with a `REAL-VALUED-TEST` that finds the call real, ahead of the function's own conjugate rule, and one at the end, for any other call that `REAL-CALL-P` finds real. The clause of `RISPLIT` for held integrals, derivatives, sums and Laplace transforms also requires `REAL-ARG-P` of the arguments after the variable. Unlike csign, rectform and conjugate consult no facts about the call itself, so after `assume(f(z) > 0)` for a `z` declared complex, `csign(f(z))` is `pos` while `rectform(f(z))` stays a noun form. The documentation of `rectform` says so.

**Known limitation**, found in review: two shortcuts in `SIGNDIFF` compare values as real numbers without knowing that they are real. For an increasing function such as `log` it takes `log(a) - log(b)` to have the sign of `a - b`, and it takes `abs(a) - a` to be `pz`. So csign takes `log(x) - log(-x)`, and `abs(z) - z` for a `z` declared complex, to be real, though they are `-%i*%pi` at `x = 1` and `1 - %i` at `z = %i`. That is so on master too. rectform and imagpart now rely on it, so `imagpart(f(log(x) - log(y)))` and `imagpart(f(abs(z) - z))` are 0, where master kept noun forms. The fix belongs in `SIGNDIFF`, as a separate change with its own tests. Section 3 drafts a ticket for it. On a build of the final state:

```
(%i1) display2d:false
(%i2) csign(log(x)-log(-x))
(%o2) pnz
(%i3) imagpart(f(log(x)-log(y)))
(%o3) 0
(%i4) declare(z,complex)
(%i5) csign(abs(z)-z)
(%o5) pz
(%i6) imagpart(f(abs(z)-z))
(%o6) 0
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

(Outputs from the executed runs above, `display2d` false, renumbered.)

**Follow-up ticket** for the known limitation in section 2, not filed yet:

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

`SIGNDIFF` in `src/compar.lisp` takes `f(a) - f(b)` for an increasing `f` to have the sign of `a - b`, and `abs(a) - a` to be `pz`. Both hold only for real values. In complex mode it should use them only where the values are known to be real. rectform and imagpart of a function call follow csign, so `imagpart(f(log(x) - log(y)))` is 0, which is wrong at `x = -1, y = 1`.
````

(Outputs from an executed run on master, `display2d` false, renumbered.)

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

### 4.3 `src/conjugate.lisp`, in or after `(defun simp-conjugate (e f z)`

**Insert** the code below right after this block, after a blank line:

```lisp
	((and (symbolp (mop e)) (get (mop e) 'real-valued)) e)
```

Insert:

```lisp
	((and (safe-get (mop e) 'real-valued-test) (real-call-p e))
	 ;; A function that is real for these arguments, as csign finds.
	 e)
```

### 4.4 `src/conjugate.lisp`, in or after `(defun simp-conjugate (e f z)`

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

### 4.5 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Replace** this block:

```lisp
		(freel (cddr l) '$%i))
```

with:

```lisp
		(freel (cddr l) '$%i)
		(every #'real-arg-p (cdddr l)))
```

### 4.6 `src/rpart.lisp`, in or after `(defun risplit (l)`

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

### 4.7 `src/testsuite.lisp`, in or after `(defparameter $testsuite_files`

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
/* SF bug #5612: rectform, imagpart and conjugate agree with csign */
[rectform(f(x)), conjugate(f(x)), imagpart(f[1](x)), rectform(f(%i)),
 conjugate(f(%i))];
[f(x), f(x), 0, 'realpart(f(%i)) + %i*'imagpart(f(%i)), conjugate(f(%i))]$

block([u],
  declare(z, complex),
  u : [imagpart(f(z)), imagpart('integrate(x, x, 0, z)),
       csign('integrate(x, x, 0, z))],
  remove(z, complex),
  is(u = ['imagpart(f(z)), 'imagpart('integrate(x, x, 0, z)), complex]));
true$

block([u],
  assume(m < 1),
  u : [rectform(elliptic_kc(m)), conjugate(elliptic_kc(m)),
       rectform(expintegral_e1(-1))],
  forget(m < 1),
  u);
[elliptic_kc(m), elliptic_kc(m),
 'realpart(expintegral_e1(-1)) + %i*'imagpart(expintegral_e1(-1))]$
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

**Now passing**: `tests/rtest_limit_gruntz.mac` problem 30, `limit(psi[0](psi[0](psi[0](x))), x, inf)`, gives the expected `inf`. Hunk 4.7 removes it from the known failures.

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate`, `rtest_integrate`, `rtest_limit_gruntz`, `rtest_maxmin`, `rtestsum`, `rtest_laplace` and `rtest_hypgeo` gave no unexpected errors (3,297 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,903 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
rectform(), conjugate(): agree with csign()

csign() takes a function it knows nothing about to be real for real
arguments, as it does with undeclared variables. rectform(), realpart(),
imagpart() and conjugate() took the same function to be complex for all
arguments. So csign(f(x)) was pnz while rectform(f(x)) was
'realpart(f(x))+%i*'imagpart(f(x)) and conjugate(f(x)) stayed a noun
form. Now they decide about function calls as csign() does.
rectform(f(x)) and conjugate(f(x)) are f(x), while rectform(f(%i)) and
conjugate(f(z)) for a z declared complex stay noun forms. rectform()
splits a held integral, derivative, sum or Laplace transform only where
csign() finds its arguments after the variable real, so for a z
declared complex imagpart('integrate(x, x, 0, z)) is now a noun form,
not 0.

Tests in rtestconjugate for bugs 1488359 and #4505 expected noun forms
for conjugate(f[6](x)), conjugate(psi(x)) and conjugate(atan[i](x)),
which are now the function itself. A test in rtest_integrate simplified
its expected value outside the block that declares r complex, and now
compares inside it. limit(psi[0](psi[0](psi[0](x))), x, inf) now gives
inf, so it leaves the known failures of rtest_limit_gruntz.

This fixes bug #5612.

AI-Assisted-By: Claude Opus 5.5
```
