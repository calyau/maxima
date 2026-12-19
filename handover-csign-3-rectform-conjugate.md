# Handover 3 of 5: rectform() and conjugate() follow csign() on unknown functions

## 1. Summary

**rectform(), realpart(), imagpart() and conjugate() take an unknown function to be real for real arguments, as csign() does.**

After handover 2, `csign(f(x))` is `pnz` and `csign(f(%i))` is `complex`, but rectform and conjugate still treated every unknown function call as possibly complex, so `rectform(f(x))` gave realpart and imagpart noun forms. Now all of them decide about a function call by `REAL-CALL-P`, and a function declared complex is complex for every argument in all of them. They also bind the variable of a held sum or definite integral as csign does, an integer in a sum from an integer, so `imagpart('sum((-1)^k, k, 1, n))` is `0`. They split such a call only where its limits are real, and only where no fact or property mentions the variable, since simplifying the result again would apply them to the variable inside it. The agreement stops at function calls: where a held sum or integral cannot be split, imagpart and conjugate return noun forms although csign may find it real, as `conjugate('sum(k, k, 1, n))` does on master too.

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

Internals: the clause for subscripted variables at the end of `RISPLIT` and a new clause at the end of `SIMP-CONJUGATE` call `REAL-CALL-P`, which now also answers false for a function declared complex. Unlike csign, they consult no facts about the call itself, so after `assume(f(z) > 0)` for a `z` declared complex, `csign(f(z))` is `pos` while `rectform(f(z))` stays a noun form. The documentation of `rectform` says so. The `REAL-VALUED-TEST` clause that handover 2 added to `RISPLIT` is subsumed by it and goes away, along with an old comment saying that rectform takes all functions to be real. `RISPLIT-HELD`, the clause of `RISPLIT` for held sums, integrals and Laplace transforms, and `CONJUGATE-BOUND`, for sums and products, split only where the limits, or the parameter of the transform, are real by `REAL-ARG-P`, and find the split by `BOUND-RESULT`. `CONJUGATE-SUM` and `CONJUGATE-PRODUCT` decided that with `$FEATUREP`, which goes by `$IMAGPART` and so can rest on a numerical value: after `assume(x < %pi)`, `featurep(log(31415926535897932/10^16 - x), real)` is `true` by the fact `x < 3.141592653589793`, though the logarithm is not real for `x` just below `%pi`. That binds the variable by `CALL-WITH-BOUND-VARIABLE`, as csign does. The split goes back into an expression, and simplifying it later sees the outer variable again, with its facts, declarations and properties such as `scalar` or `mainvar`. So `BOUND-RESULT` splits only a variable with no `mprops` and that no fact mentions (`FACT-MENTIONS-P`: a fact on the symbol itself or on an expression in `DOBJECTS` that contains it, in any context). Otherwise `RISPLIT` goes on to its later clauses, which can still find the whole call real by `REAL-CALL-P`. `CONJUGATE-SUM` and `CONJUGATE-PRODUCT` then return the call itself if `REAL-CALL-P` finds it real, as for `'sum(k, k, 1, 4)` with `k` declared integer, and a noun form otherwise.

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

### 4.5 `src/compar.lisp`, in or after `(defun call-with-bound-variable (fn body v &optional integerp)`

**Replace** this block:

```lisp
;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, apart from poles and
;; other points where it is undefined, else NIL. It says nothing about the
;; sign. REAL-CALL-P reads it, and so do RISPLIT and SIMP-CONJUGATE.
```

with:

```lisp
;; FN of BODY as CALL-WITH-BOUND-VARIABLE finds it, for a result that goes back
;; into an expression, or NIL. Simplifying the expression later sees V again,
;; with whatever facts, declarations and properties it has, and could undo
;; what the new variable gave. So there is a result only for a variable V that
;; can be bound and has no properties, and that no fact mentions.
(defun bound-result (fn body v integerp)
  (and (symbolp v)
       v
       (not (get v 'sysconst))
       (null (get v 'mprops))
       (not (fact-mentions-p v))
       (call-with-bound-variable fn body v integerp)))

;; Whether the fact database has a fact about the symbol V, or about an
;; expression in which V occurs, in any context.
(defun fact-mentions-p (v)
  (or (get v 'data)
      (some #'(lambda (node) (not (freeof v (car node)))) dobjects)))

;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, apart from poles and
;; other points where it is undefined, else NIL. It says nothing about the
;; sign. REAL-CALL-P and SIMP-CONJUGATE read it.
```

### 4.6 `src/conjugate.lisp`, in or after `(defun conjugate-sum (e)`

**Replace** this block:

```lisp
  (if (and ($featurep (third e) '$real) ($featurep (fourth e) '$real)) 
    (take '(%sum) (take '($conjugate) (first e)) (second e) (third e) (fourth e))
    (list '($conjugate simp) (simplifya (cons '(%sum) e) t))))

(defun conjugate-product (e)
  (if (and ($featurep (third e) '$real) ($featurep (fourth e) '$real)) 
    (take '(%product) (take '($conjugate) (first e)) (second e) (third e) (fourth e))
    (list '($conjugate simp) (simplifya (cons '(%product) e) t))))
```

with:

```lisp
  (let ((c (conjugate-bound e)))
    (if c
      (take '(%sum) c (second e) (third e) (fourth e))
      (let ((s (simplifya (cons '(%sum) e) t)))
        (if (and (not (atom s)) (eq (caar s) '%sum) (real-call-p s))
          s
          (list '($conjugate simp) s))))))

(defun conjugate-product (e)
  (let ((c (conjugate-bound e)))
    (if c
      (take '(%product) c (second e) (third e) (fourth e))
      (let ((s (simplifya (cons '(%product) e) t)))
        (if (and (not (atom s)) (eq (caar s) '%product) (real-call-p s))
          s
          (list '($conjugate simp) s))))))

;; The conjugate of the body of the sum or product whose arguments are E, or
;; NIL. Its limits must be real, and its variable takes real values from the
;; lower limit on, integer ones from an integer, as BOUND-RESULT finds it.
(defun conjugate-bound (e)
  (and (real-arg-p (third e))
       (real-arg-p (fourth e))
       (bound-result #'(lambda (b) (take '($conjugate) b)) (first e) (second e)
                     (apparently-integer (third e)))))
```

### 4.7 `src/conjugate.lisp`, in or after `(defun simp-conjugate (e f z)`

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

### 4.8 `src/rpart.lisp`, in or after `(defun risplit-expt-sqrt-pow (base sp power)`

**Insert** the code below right after this block, after a blank line:

```lisp
             (risplit-expt-general-form r theta alpha beta))))))))
```

Insert:

```lisp
;; RISPLIT of the call L of %INTEGRATE, %DERIVATIVE, %LAPLACE or %SUM, which is
;; linear in its first argument, by splitting that argument, or NIL. A
;; derivative and an indefinite integral bind no variable. The other calls bind
;; one, and the split holds when the limits of the sum or integral, or the
;; parameter of the transform, are real. The variable then takes real values,
;; integer ones in a sum from an integer, and BOUND-RESULT finds the split.
(defun risplit-held (l)
  (let* ((v (caddr l))
         (others (cdddr l))
         (ris (if (or (eq (caar l) '%derivative) (null others))
                  (risplit (cadr l))
                  (and (every #'real-arg-p others)
                       (bound-result
                        #'risplit (cadr l) v
                        (and (eq (caar l) '%sum)
                             (apparently-integer (car others))))))))
    (and ris
         (cons (simplify (list* (ncons (caar l)) (car ris) (cddr l)))
               (simplify (list* (ncons (caar l)) (cdr ris) (cddr l)))))))
```

### 4.9 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Replace** this block:

```lisp
		(freel (cddr l) '$%i))
	   (let ((ris (risplit (cadr l))))
	     (cons (simplify (list* (ncons (caar l)) (car ris) (cddr l)))
		   (simplify (list* (ncons (caar l)) (cdr ris) (cddr l))))))
```

with:

```lisp
		(freel (cddr l) '$%i)
		(risplit-held l)))
```

### 4.10 `src/rpart.lisp`, in or after `(defun risplit (l)`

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

### 4.11 `src/rpart.lisp`, in or after `(defun risplit (l)`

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

### 4.12 `src/rpart.lisp`, in or after `(defun risplit (l)`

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

### 4.13 `src/testsuite.lisp`, in or after `(defparameter $testsuite_files`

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


/* The index of a held sum from an integer is an integer, and not the variable
   the facts are about */
block([r],
  assume(k > 0),
  r : [csign('sum(elliptic_kc(1 - k), k, -2, -1)),
       is(imagpart('sum(elliptic_kc(1 - k), k, -2, -1)) = 0),
       is(conjugate('sum(elliptic_kc(1 - k), k, -2, -1)) = 'sum(elliptic_kc(1 - k), k, -2, -1))],
  forget(k > 0),
  r);
[complex, false, false]$

imagpart('sum((-1)^k, k, 1, n));
0$

block([w, u, r],
  assume(x > 0),
  w : 'sum(f(sqrt(x)), x, -2, -1),
  u : imagpart(w),
  forget(x > 0),
  f(t) := t,
  r : [ev(u, nouns), imagpart(ev(w, nouns))],
  remfunction(f),
  r);
[sqrt(2) + 1, sqrt(2) + 1]$

block([r],
  assume(x > 0),
  r : is(imagpart('integrate(struve_h(1/2, x), x, -2, -1)) = 0),
  forget(x > 0),
  r);
false$


/* A sum or product from a noninteger: the terms are %i, -%i and %i */
block([w : 'sum((-1)^k, k, 1/2, 5/2), p : 'product((-1)^k, k, 1/2, 5/2)],
  [ev(imagpart(w), nouns), ev(conjugate(w), nouns),
   ev(imagpart(p), nouns), ev(conjugate(p), nouns)]);
[1, -%i, 1, -%i]$

/* No split over limits that are not real */
block([z, u],
  local(z),
  declare(z, complex),
  u : imagpart('sum(k, k, z, z + 1)),
  [ev(subst(z = %i, u), nouns), is(imagpart('integrate(x, x, 0, z)) = 0)]);
[2, false]$

/* A bound variable declared scalar */
block([u, r],
  local(u),
  declare(u, scalar),
  assume(u > 0),
  r : [is(imagpart('limit(log(u), u, -1)) = 0),
       is(imagpart('sum(elliptic_kc(1 - u), u, -2, -1)) = 0)],
  forget(u > 0),
  r);
[false, false]$

/* Simplifying the result again sees the facts about k */
block([w, u, r],
  assume(k > 0),
  w : 'sum(elliptic_kc(1 - k), k, -2, -1),
  u : conjugate(w),
  r : [is(expand(u) = w), is(ratsimp(u) = w), is(expand(imagpart(w)) = 0)],
  forget(k > 0),
  r);
[false, false, false]$

block([w, v, r],
  assume(k > 0),
  w : 'sum(f(sqrt(k)), k, -2, -1),
  v : expand(conjugate(w)),
  forget(k > 0),
  f(t) := t,
  r : ev(v, nouns),
  remfunction(f),
  r);
-sqrt(2)*%i - %i$

/* imagpart and conjugate leave nothing behind of the variable they bind */
block([p : props],
  for r thru 3 do (imagpart('sum(k, k, 1, n)), conjugate('sum(k, k, 1, 3))),
  is(props = p));
true$

/* A fact about an expression in the bound variable */
block([w, v, r],
  assume(k^2 > 5),
  w : 'sum(f(sqrt(k^2 - 5)), k, 1, 2),
  v : expand(conjugate(w)),
  forget(k^2 > 5),
  f(t) := t,
  r : ev(v, nouns),
  remfunction(f),
  r);
-3*%i$

/* Nested sums, 20 deep, with and without declared indices */
block([ks : makelist(concat(m, i), i, 1, 20),
       js : makelist(concat(n, i), i, 1, 20), u, w, r],
  apply('declare, [ks, integer]),
  u : apply(f, ks),
  for k in ks do u : apply(nounify(sum), [u, k, 1, 2]),
  w : apply(f, js),
  for j in js do w : apply(nounify(sum), [w, j, 1, 2]),
  r : [imagpart(u), csign(u), imagpart(w), is(conjugate(w) = w)],
  apply('remove, [ks, integer]),
  r);
[0, pnz, 0, true]$

/* A held sum that is real is its own conjugate */
block([w, r],
  declare(k, integer),
  w : 'sum(k, k, 1, 4),
  r : [is(conjugate(w) = w), imagpart(w)],
  remove(k, integer),
  r);
[true, 0]$

/* A fact whose constant factor only a numerical value signs */
block([a : 67*10^14*sqrt(2) - 9475230867899737, u],
  assume(a*x > 0),
  u : [is(imagpart(f(log(x))) = 0), is(conjugate(f(log(x))) = f(log(x)))],
  forget(a*x > 0),
  u);
[false, false]$

/* The limits of a held sum or product must be known to be real */
block([r : 31415926535897932/10^16, b, u],
  assume(x < %pi),
  b : log(r - x),
  u : map(lambda([w], [is(imagpart(w) = 0), is(conjugate(w) = w)]),
          ['sum(f(k), k, b, b + 1), 'product(f(k), k, b, b + 1),
           'sum(k, k, b, b + 1)]),
  forget(x < %pi),
  u);
[[false, false], [false, false], [false, false]]$

/* The same, evaluated where the fact holds */
block([r : 31415926535897932/10^16, w, u, v],
  assume(x < %pi),
  w : 'sum(k, k, log(r - x), log(r - x) + 1),
  [u, v] : [imagpart(w), conjugate(w)],
  forget(x < %pi),
  [ev(subst(x = r + 10^-17, u), nouns),
   imagpart(ev(subst(x = r + 10^-17, v), nouns))]);
[2*%pi, -2*%pi]$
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

**Now passing**: `tests/rtest_limit_gruntz.mac` problem 30, `limit(psi[0](psi[0](psi[0](x))), x, inf)`, gives the expected `inf`. Hunk 4.13 removes it from the known failures.

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate`, `rtest_integrate`, `rtest_limit_gruntz`, `rtest_maxmin`, `rtestsum`, `rtest_laplace` and `rtest_hypgeo` gave no unexpected errors (3,353 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,959 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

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
conjugate(f(z)) for a z declared complex stay noun forms. A function
declared complex is complex for every argument in all of them. They also
treat the variable of a held sum or definite integral as csign() does,
so imagpart('sum((-1)^k, k, 1, n)) is now 0 where it was
'sum(sin(%pi*k), k, 1, n). They split such a call only where csign()
finds its limits real, so for a z declared complex
imagpart('integrate(x, x, 0, z)) is now a noun form, not 0. conjugate()
of a held sum or product decided that with featurep(), which can rest on
a numerical value. Where a fact or a property mentions the variable,
they don't split the call, since simplifying the result again would
apply them to the variable inside it. imagpart() then gives 0, and
conjugate() the call itself, if csign() finds the call real.

Tests in rtestconjugate for bugs 1488359 and #4505 expected noun forms
for conjugate(f[6](x)), conjugate(psi(x)) and conjugate(atan[i](x)),
which are now the function itself. A test in rtest_integrate simplified
its expected value outside the block that declares r complex, and now
compares inside it. limit(psi[0](psi[0](psi[0](x))), x, inf) now gives
inf, so it leaves the known failures of rtest_limit_gruntz.

This fixes bug #5612.

AI-Assisted-By: Claude Opus 5.5
```
