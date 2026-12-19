# Handover 2 of 5: csign() of function calls with non-real values

## 1. Summary

**csign() no longer calls a function call real when its arguments, or the function's real domain, say otherwise.**

csign() took any function call without a sign rule to be real, so `zeta(%i)-zeta(-%i)`, `psi[0](%i)` and `expintegral_e1(-1)` came out `pnz`, and `exp(expintegral_e1(-1))`, a negative number, `pos`. Now an undeclared function counts as real only for real arguments, special functions that are complex for some real arguments carry a test for where they are real, and a few without a simple test are declared complex. rectform() and conjugate() use the same tests for those special functions. Handover 3 makes them follow csign() for all functions.

`limit(x*%i*a, x, inf)` was `infinity`, which is wrong for `a = 0`. It now asks whether `a` is zero, as `limit(x*a, x, inf)` asks for the sign of `a`, and returns 0 or `infinity`. The same goes for `limit(%i*(a + x)/x, x, 0, plus)`, which is `%i` for `a = 0`.

A held call that binds a variable, such as `'limit(log(x), x, -1)` or `'integrate(f(x), x, a, b)`, is real if its limits are real and its arguments are real for every value the variable takes, a real one, or an integer in a sum or product from an integer. Facts about a variable of the same name outside the call don't count.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. Apply this one on top of handover 1.

## 2. Reproducer/Demo

**Old** (with handover 1 applied, executed on a build of that state, the same as on master):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(zeta(z))
(%o3) pnz
(%i4) csign(zeta(%i)-zeta(-%i))
(%o4) pnz
(%i5) csign(psi[0](%i))
(%o5) pnz
(%i6) csign(bessel_j(0,1+%i))
(%o6) pnz
(%i7) csign(expintegral_e1(-1))
(%o7) pnz
(%i8) csign(exp(expintegral_e1(-1)))
(%o8) pos
(%i9) rectform(exp(float(expintegral_e1(-1))))
(%o9) -1.8406518070136217e-17*%i-0.15030062613115514
(%i10) abs(expintegral_e1(-1)^2)
(%o10) expintegral_e1(-1)^2
(%i11) csign(f(x))
(%o11) pnz
(%i12) csign(f(%i))
(%o12) pnz
```

**New** (with this patch, executed on a build of exactly this state):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(zeta(z))
(%o3) complex
(%i4) csign(zeta(%i)-zeta(-%i))
(%o4) complex
(%i5) csign(psi[0](%i))
(%o5) complex
(%i6) csign(bessel_j(0,1+%i))
(%o6) complex
(%i7) csign(expintegral_e1(-1))
(%o7) complex
(%i8) csign(exp(expintegral_e1(-1)))
(%o8) complex
(%i9) rectform(exp(float(expintegral_e1(-1))))
(%o9) -1.8406518070136217e-17*%i-0.15030062613115514
(%i10) abs(expintegral_e1(-1)^2)
(%o10) 'realpart(expintegral_e1(-1))^2+'imagpart(expintegral_e1(-1))^2
(%i11) csign(f(x))
(%o11) pnz
(%i12) csign(f(%i))
(%o12) complex
```

`%o9` shows that `exp(expintegral_e1(-1))` is negative (the imaginary part is rounding noise), so the old `pos` in `%o8` was wrong, and so was the old `%o10`, which relied on it.

The limit, **old** (the SIGN-ANY base, the same as on master) and **new** (this patch), each answered from standard input:

```
(%i1) display2d:false
(%i2) limit(x*%i*a,x,inf)
(%o2) infinity
(%i3) limit((%i*(a+x))/x,x,0,plus)
(%o3) infinity
```

New, answering `zero` to both questions, then in a second run `nonzero` (standard input is not echoed):

```
(%i1) display2d:false
(%i2) limit(x*%i*a,x,inf)
Is a zero or nonzero?
(%o2) 0
(%i3) limit((%i*(a+x))/x,x,0,plus)
Is a zero or nonzero?
(%o3) %i
```

```
(%i1) display2d:false
(%i2) limit(x*%i*a,x,inf)
Is a zero or nonzero?
(%o2) infinity
(%i3) limit((%i*(a+x))/x,x,0,plus)
Is a zero or nonzero?
(%o3) infinity
```

Internals:

- `SIGN-ANY` falls back on the fact database, which leaves an unknown function call at `pnz`. In complex mode it now asks the new predicate `REAL-CALL-P` whether the call is known to be real, and answers `complex` if not, with the call in `ODDS` so that `asksign` asks about the call.
- `REAL-CALL-P` takes a call to be real if the function is declared real or has the `REAL-VALUED` property, if its `REAL-VALUED-TEST` property says so for these arguments, or else if every argument is real (`REAL-ARG-P`). Points where a function is undefined, such as poles, count as real, as for `tan`. A call of an operator in `DUMMY-VARIABLE-OPERATORS` (`'integrate`, `'sum`, `'limit`, `'at`, ...) goes to `REAL-DUMMY-CALL-P`. Its other arguments, such as the limits, must be real. It then decides the body by `CALL-WITH-BOUND-VARIABLE`, which replaces the bound variable with an uninterned symbol of the same name in a context of its own, so that no fact or declaration about the outer variable applies, makes it an integer in a sum or product whose lower limit is one by `APPARENTLY-INTEGER`, as `MEVALSUMARG` does, and puts the variable back with `SUBST`. It makes the integer by `MKIND`, not `declare`, which would add the new symbol to `props` for good. An indefinite integral binds nothing, and for `'at` the values given to the variables must be real.
- `COMPLEX-MODE-SIGN` takes the sign of an argument in complex mode. An error there, as from the numerical evaluation of a constant at a pole, gives `complex`. It binds `*EXACT-SIGNS*`, and then `SIGN1` and `SIGNDIFF` never evaluate a constant numerically: its sign comes from its form, the exact facts of the fact database and exact comparisons of numbers only. `LEARN` adds a derived fact for the numerical value of a constant in a fact, as `x < 3.141592653589793` for `x < %pi`, and Maxima keeps the fact that each of `%e`, `%pi`, `%phi`, `%gamma` and `%catalan` equals its numerical value. `MFACT` now marks such facts approximate (`*APPROXIMATE-FACT*`), `CNTP` hides them from every search of the database while `*EXACT-SIGNS*` is true, and `LEARN` adds none while it is true, as for the temporary fact of `ABSARG1`. Each of the five constants also gets the exact fact that it is positive. `assume()` can file a fact with the help of a numerical value in two more ways: `SPLITPROD` cancels a constant factor of an inequality by its sign, so that `assume(a*x > 0)` files `x > 0` for a positive `a`, and `LEARN-ABS` derives facts from one with `abs()` after a csign test. `WITH-FACT-SPLIT`, which `DADDGR`, `DADDGQ`, `DADDEQ` and `DADDNQ` now use, splits the fact a second time with `*EXACT-SIGNS*` bound and marks the fact approximate if the two splits differ (`NUMERICAL-SPLIT-P`), and `LEARN-ABS` marks its facts approximate unless an exact csign passes its test. So after `assume((sqrt(2) - 1)*y > 0)`, `csign(y)` stays `pos` but `csign(f(log(y)))` is `complex`, since nothing exact signs `sqrt(2) - 1`. `ABSARG1` assumes `arg # 0` while it works and forgot the fact that `assume` returned. For a constant `arg` that fact says `-arg # 0`, which `forget` splits into `arg # 0`, a fact that is not there. Under `*EXACT-SIGNS*` such a fact is learned, not found redundant, so it stayed: `csign(f(sin(x + sqrt(392 - 8*sqrt(2626)))))` left `notequal(8*sqrt(2626) - 392, 0)` in `facts()`. `ABSARG1` now forgets the pattern it assumed. Both specials are in `globals.lisp`, since `db.lisp` reads `*EXACT-SIGNS*`. A float value can have the wrong sign after cancellation, as `67*10^14*sqrt(2) - 9475230867899737` has (it is about -0.173, its float value 20.0), or be rounded to zero or to a real value, as with `acosh(1 - 10^-18)`, and there is none for `asin(exp(1000))`. So none of these is taken to be real or in a real domain, and neither is `1 + %i*(log(2) - 69314718055994531/10^17)*x` or `elliptic_pi(2, %pi/4 + 10^-18, 1/2)`, just beyond a pole. Where nothing exact decides, the call counts as not known to be real: `csign(f(bessel_y(0, %pi - 3)))` is `complex`, though the value is real. `REAL-ARG-P` decides an argument that `SIGN` would hand to `SIGN-ANY`, such as a call with no sign rule, by `REAL-SIGN-ANY-CALL-P` directly, without taking its sign. That falls back on the fact database (`DCOMP`) only and takes no sign, so a chain such as `f(f(...f(%i)...))` is not signed again at every level. Any other argument is real if its sign in complex mode is real. `POS-ARG-P` and `NONNEG-ARG-P` take that sign too. While the outermost `REAL-CALL-P` runs, both keep their results in `EQ` hash tables, `*SIGN-MEMO*` and `*REAL-MEMO*`, since nested calls such as `f(f(f(x)+1)+1)` would otherwise look at the same subexpression exponentially often. Timed on 300 `csign` calls each of `f` nested 100 deep, of `g(k, ..., x)` nested 100 deep, and of a sum of both with two more calls around them: master took 1.6 to 1.7, 2.6 to 2.7 and 35 to 36 ms, the final state 6.3 to 6.9, 7.6 to 8.3 and 56 to 58 ms, over six runs each. With a non-real argument innermost, 1000 calls on `f` nested 100 deep around `%i` or `log_gamma(x)` took 0.6 ms per 100 calls on master and 2.3 to 2.4 ms in the final state, over four runs each.
- In complex mode under `*EXACT-SIGNS*`, `SIGNDIFF` takes `f(a) - f(b)` for an increasing or decreasing `f` to have the sign of `a - b` or `b - a`, and `abs(a) - a` to be `pz`, only if the values are known to be real (`SIGNDIFF-REAL-P`): `log(x) - log(2)` is `%i*%pi` at `x = -2`, and `abs(z) - z` is `1 - %i` at `z = %i`. A plain csign keeps both shortcuts, as on master, so `csign(log(x) - log(y))` stays `pnz`. Gruntz relies on that in `rtest_limit_gruntz` problem 118, which asks about `a + 1` without it.
- `SIGN-SIN` and `SIGN-COS` in complex mode take the rectangular form of their argument only if it is not known to be real, and `SIGN-FROM-SUM-RANGE` tries `REAL-ARG-P` on a constant term before `$IMAGPART`. The rectangular form of a constant such as `asinh(1 + 10^-12)` has the square root of a large integer, whose factoring made `csign(f(sin(1 + asinh(1 + 10^-12))))` take about half a second.
- `REAL-ARG-P` decides a call of sin or cos by `REAL-SIN/COS-P`: real if `REAL-CALL-P-1` finds its argument real, which takes no sign of the call, and otherwise as its sign in complex mode says. The results go into `*REAL-MEMO*`, which it binds if no outer `REAL-CALL-P` has. `SIGN-SIN` and `SIGN-COS` compare the argument with multiples of `%pi`, each comparison signs the argument again, and `REAL-ARG-P` took that sign at every level, so the work doubled per level: `csign(f(w))` for `w` ten levels of `cos` deep took over 100 ms, and thirty levels did not finish. Over four runs each, `csign(f(w))` with `w` ten levels of `cos` deep now takes 0.012 to 0.014 ms (master 0.002 ms, which takes no sign of the argument of `f`), and with `w` thirty levels deep 0.03 to 0.06 ms (master 0.003 to 0.005 ms). `csign(w)` for eleven levels of `sin`, or ten of `cos`, takes 22 to 25 ms, master 20 to 21 ms.
- In `SIMPLIMTIMES`, csign answers `T` for any product with `%i` outside `abs`, which says nothing about zero. On `$limit`'s second try, the one that may ask, it now asks whether `abs` of the product is zero. If it is, every factor is free of the limit variable, and the factors are those of the expression itself, the limit is 0. Otherwise it declines as before. `SIMPLIMIT` passes the factors of the expression, and binds `*SIMPLIMIT-FACTORS*` to them so that `SIMPLIMTIMES` can tell. Other callers, such as `LIMIT2`, pass limits of the factors, which can vanish when the expression does not: for `%i*(a + x)/x` they are `%i*a` and `1/x`. Asking on the first try made other limits ask needless questions, such as problem 809 of `rtest16`, which master answers with `-w`.
- `RISPLIT` (rectform) and `SIMP-CONJUGATE` read `REAL-VALUED-TEST` too, unless the function is declared complex. A declaration overrides what Maxima knows about a function, as in csign.

## 3. Bug report

No new ticket is needed. This fixes the rest of bug #5226 (on master, `gamma`, `tan`, `erfc` and `lambert_w` of a complex `z` already give `complex`, while `zeta`, `psi[0]`, `bessel_j`, `expintegral_e1`, `z!` and `f(z)` did not) and bug #5863, apart from its `max(x, %i)` case. Handover 4 explains why `csign(max(x, %i))` stays `pnz`: `max` is defined only for real arguments. Neither ticket shows the special-function cases, so the text below could go to #5863 as a comment.

**Title:**

```
csign() takes special functions to be real where they are complex: csign(exp(expintegral_e1(-1))) is pos
```

**Body:**

````markdown
`csign` takes a function call to be real whatever its arguments are, so it returns `pnz` for calls that are not real:

```
(%i1) declare(z, complex)$
(%i2) csign(zeta(z));
(%o2) pnz
(%i3) csign(zeta(%i) - zeta(-%i));
(%o3) pnz
(%i4) csign(bessel_j(0, 1 + %i));
(%o4) pnz
```

The same happens for special functions that are real only for some real arguments. `expintegral_e1(-1)` has imaginary part `-%pi`, so `exp(expintegral_e1(-1))` is negative, yet `csign` says `pos`, and `abs` simplifies on that basis:

```
(%i5) csign(exp(expintegral_e1(-1)));
(%o5) pos
(%i6) rectform(exp(float(expintegral_e1(-1))));
(%o6) -1.8406518070136217e-17*%i-0.15030062613115514
(%i7) abs(expintegral_e1(-1)^2);
(%o7) expintegral_e1(-1)^2
```

Other examples are `log_gamma(x)`, `bessel_y(0, x)` and `bessel_k(0, x)` for negative `x`, `gamma_incomplete(1/2, -1)`, `inverse_erf(2)`, `elliptic_kc(2)` and `hankel_1(0, 1)`.
````

(The transcript lines are from the executed runs above, renumbered. `display2d` was false.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it. The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `doc/info/Database.texi`, in `@deffn {Function} csign (@var{expr})`

**Insert** the code below right after this block:

```
@code{declare(z,imaginary)} has been evaluated beforehand.
```

Insert:

```
Likewise, a function is taken to be real-valued for real arguments
unless it is declared otherwise or known not to be: @code{csign(f(x))}
returns @code{pnz}, but @code{csign(f(%i))} and
@code{csign(log_gamma(x))} return @code{complex}.
```

### 4.2 `src/compar.lisp`, in or after `(defun learn (pat flag)`

**Insert** the code below right after this block:

```lisp
        ;; Check for constant expression in pattern.
        ((and (not limitp)
```

Insert:

```lisp
              (not *exact-signs*)
```

### 4.3 `src/compar.lisp`, in or after `(defun learn-abs (pat flag)`

**Replace** this block:

```lisp
  (let (tmp pats)
```

with:

```lisp
  (let (tmp pats approximate)
```

### 4.4 `src/compar.lisp`, in or after `(defun learn-abs (pat flag)`

**Replace** this block:

```lisp
               ;; Test this only when learning, too.
               (or (not flag)
                   (let ((d (if (member (caar pat) '(mlessp mleqp))
                                (sub (cadr pat) (caddr pat))
                                (sub (caddr pat) (cadr pat)))))
                     (member ($csign (sub d ($substitute (neg tmp) tmp d)))
                             '($pos $pz $zero))))
```

with:

```lisp
               ;; Test this only when learning, too. The derived facts are
               ;; approximate if only a numerical value decides the test.
               (or (not flag)
                   (let* ((d (if (member (caar pat) '(mlessp mleqp))
                                 (sub (cadr pat) (caddr pat))
                                 (sub (caddr pat) (cadr pat))))
                          (s (sub d ($substitute (neg tmp) tmp d))))
                     (or (member (let ((*exact-signs* t)) ($csign s))
                                 '($pos $pz $zero))
                         (and (member ($csign s) '($pos $pz $zero))
                              (setq approximate t)))))
```

### 4.5 `src/compar.lisp`, in or after `(defun learn-abs (pat flag)`

**Replace** this block:

```lisp
                          pats)))
      (let ((*derived-fact* t))
```

with:

```lisp
                          pats)))
      (let ((*derived-fact* t)
            (*approximate-fact* (or *approximate-fact* approximate)))
```

### 4.6 `src/compar.lisp`, in or after `(defun learn-numer (pat flag)`

**Replace** this block:

```lisp
      (let ((*derived-fact* t))
```

with:

```lisp
      (let ((*derived-fact* t) (*approximate-fact* t))
```

### 4.7 `src/compar.lisp`, in or after `(defun sign1 (x)`

**Insert** the code below right after this block:

```lisp
     (cond ((or (numberp x) (ratnump x)))
```

Insert:

```lisp
	   (*exact-signs*)
```

### 4.8 `src/compar.lisp`, in or after `(defun sign-from-sum-range (x)`

**Replace** this block:

```lisp
              ((and (constp term) (zerop1 ($imagpart term)))
```

with:

```lisp
              ((and (constp term)
                    (or (real-arg-p term) (zerop1 ($imagpart term))))
```

### 4.9 `src/compar.lisp`, in or after `(defun sign-any (x)`

**Replace** this block:

```lisp
	 (if (and $assume_pos
		  (member sign '($pnz $pz $pn) :test #'eq)
		  (if $assume_pos_pred
		      (let ((*x* x))
			(declare (special *x*))
			(is '(($assume_pos_pred) *x*)))
		      (mapatom x)))
	     (setq sign '$pos))
	 (setq minus nil evens nil
	       odds (if (not (member sign '($pos $neg $zero) :test #'eq))
			(ncons x)))))))
```

with:

```lisp
	 (cond ((and *complexsign*
		     (member sign '($pnz $pn))
		     (not (atom x))
		     (not (real-call-p x)))
		;; The facts leave open whether the call is real, and nothing
		;; shows that it is.
		(setq sign '$complex minus nil evens nil odds (ncons x)))
	       (t
		(if (and $assume_pos
			 (member sign '($pnz $pz $pn) :test #'eq)
			 (if $assume_pos_pred
			     (let ((*x* x))
			       (declare (special *x*))
			       (is '(($assume_pos_pred) *x*)))
			     (mapatom x)))
		    (setq sign '$pos))
		(setq minus nil evens nil
		      odds (if (not (member sign '($pos $neg $zero) :test #'eq))
			       (ncons x)))))))))

;; While REAL-CALL-P runs, tables of what COMPLEX-MODE-SIGN and REAL-ARG-P
;; have found, keyed by EQ, so that a subexpression shared by the arguments of
;; several calls is looked at once.
(defvar *sign-memo* nil)
(defvar *real-memo* nil)

;; The sign of E in Complex Mode, which tells whether E is real. An error gives
;; $COMPLEX. The sign of a constant comes from its form only, by *EXACT-SIGNS*.
;; A numerical value can have the wrong sign, after cancellation, or be rounded
;; to zero or to a real value, and that would decide whether E is real or in a
;; function's real domain.
(defun complex-mode-sign (e)
  (multiple-value-bind (memo found)
      (if *sign-memo* (gethash e *sign-memo*) (values nil nil))
    (if found
        memo
        (let ((sgn (let ((*complexsign* t) ($errormsg nil)
                         (*exact-signs* t))
                     (or (car (errcatch (sign* e))) '$complex))))
          (when *sign-memo*
            (setf (gethash e *sign-memo*) sgn))
          sgn))))

;; Whether the argument A of a function call is real as far as Complex Mode
;; can tell. An atom that has no sign, such as a string, and und and ind are
;; left to the function. A call that SIGN hands to SIGN-ANY is decided as
;; SIGN-ANY decides it, without the work of taking its sign, and a call of
;; sin or cos as REAL-SIN/COS-P decides it. Any other expression is real if its
;; sign says so.
(defun real-arg-p (a)
  (cond ((atom a)
         (or (not (symbolp a))
             (member a '($und $ind))
             (not (member (complex-mode-sign a) '($complex $imaginary)))))
        ((sign-any-call-p a)
         (multiple-value-bind (memo found)
             (if *real-memo* (gethash a *real-memo*) (values nil nil))
           (if found
               memo
               (let ((real (real-sign-any-call-p a)))
                 (when *real-memo*
                   (setf (gethash a *real-memo*) real))
                 real))))
        ((member (caar a) '(%sin %cos))
         (if *real-memo*
             (real-sin/cos-p a)
             (let ((*sign-memo* (make-hash-table :test 'eq))
                   (*real-memo* (make-hash-table :test 'eq)))
               (real-sin/cos-p a))))
        (t (not (member (complex-mode-sign a) '($complex $imaginary))))))

;; Whether the call A of sin or cos is real in Complex Mode. It is for a real
;; argument, which takes far less work to find than the sign of A, which
;; compares the argument with multiples of %pi. Otherwise the sign decides.
(defun real-sin/cos-p (a)
  (multiple-value-bind (memo found) (gethash a *real-memo*)
    (if found
        memo
        (setf (gethash a *real-memo*)
              (or (real-call-p-1 a)
                  (not (member (complex-mode-sign a)
                               '($complex $imaginary))))))))

;; Whether SIGN takes the sign of the expression X, not an atom, in SIGN-ANY.
(defun sign-any-call-p (x)
  (and (not (mnump x))
       (not (specrepp x))
       (symbolp (caar x))
       (not (get (caar x) 'sign-function))
       (not (and ($subvarp (mop x)) (get (mop (mop x)) 'sign-function)))
       (not (kind-any-of (caar x) '($posfun $oddfun)))))

;; Whether the call X, which SIGN-ANY signs, is real in Complex Mode. A
;; declaration decides first, then REAL-CALL-P, then the facts, as in SIGN-ANY.
;; A numerical value of the call never decides.
(defun real-sign-any-call-p (x)
  (let ((op (if (mqapplyp x) (subfunname x) (caar x))))
    (cond ((decl-complex-kind op) nil)
          ((real-call-p-1 x) t)
          (t (member (dcomp x 0) '($pos $neg $zero $pz $nz))))))

(defun pos-arg-p (a)
  (eq (complex-mode-sign a) '$pos))

(defun nonneg-arg-p (a)
  (member (complex-mode-sign a) '($pos $pz $zero)))

(defun pos-integer-arg-p (a)
  (and (maxima-integerp a) (pos-arg-p a)))

;; Whether the call X of a function, or of a subscripted function, is real as
;; far as Maxima can tell. A function declared real, or with the REAL-VALUED
;; property, is real for every argument, one with the REAL-VALUED-TEST
;; property where its test says so, for a call that is not subscripted. Any
;; other function is taken to be real for real arguments, as undeclared
;; functions are, but not for others. A subscripted variable is real. A call
;; that binds a variable, such as 'integrate(f(x), x, a, b), is decided by
;; REAL-DUMMY-CALL-P. The outermost call binds *SIGN-MEMO* and *REAL-MEMO*.
(defun real-call-p (x)
  (if *sign-memo*
      (real-call-p-1 x)
      (let ((*sign-memo* (make-hash-table :test 'eq))
            (*real-memo* (make-hash-table :test 'eq)))
        (real-call-p-1 x))))

(defun real-call-p-1 (x)
  (let* ((subfunp (mqapplyp x))
         (op (if subfunp (subfunname x) (caar x)))
         (test (and (not subfunp) (safe-get op 'real-valued-test))))
    (cond ((or ($subvarp x)
               (safe-get op 'real-valued)
               (and (symbolp op) (decl-realp op)))
           t)
          ((member op dummy-variable-operators)
           (real-dummy-call-p x))
          (test (funcall test x))
          (t (every #'real-arg-p
                    (if subfunp
                        (append (subfunsubs x) (subfunargs x))
                        (cdr x)))))))

;; Whether the call X of an operator that binds a variable, such as
;; 'integrate(f(x), x, a, b) or 'at(f(x), x = a), is real: whether its
;; arguments are real for any value the variable takes. Facts about a variable
;; of the same name say nothing about those values, so the test takes the body
;; with the variable replaced by a new one and leaves out the places that name
;; it. The other arguments, such as the limits, must be real, and then the
;; variable is real, and an integer in a sum or product from an integer, as
;; APPARENTLY-INTEGER finds it. An indefinite integral binds no variable.
(defun real-dummy-call-p (x)
  (let ((op (caar x))
        (args (cdr x)))
    (cond ((and (eq op '%integrate) (null (cddr args)))
           (every #'real-arg-p args))
          ((eq op '%at)
           (let* ((eqs (if ($listp (cadr args)) (cdadr args) (list (cadr args))))
                  (vars (mapcar #'(lambda (e) (and (mequalp e) (cadr e))) eqs))
                  (body (car args)))
             (and (every #'(lambda (v) (and v (symbolp v))) vars)
                  (every #'real-arg-p (mapcar #'caddr eqs))
                  (progn
                    (dolist (v vars)
                      (setq body (maxima-substitute (gensym) v body)))
                    (real-arg-p body)))))
          (t
           (and (symbolp (cadr args))
                (not (get (cadr args) 'sysconst))
                (every #'real-arg-p (cddr args))
                (call-with-bound-variable
                 #'real-arg-p (car args) (cadr args)
                 (and (member op '(%sum %product))
                      (apparently-integer (caddr args)))))))))

;; FN of BODY, in which the symbol V is bound and takes real values, integer
;; ones if INTEGERP. Facts about a variable of the same name say nothing about
;; the values V takes, so FN gets BODY with V replaced by a new variable of the
;; same name, in a context of its own, which has no facts but that one, and V
;; goes back into the result without simplification, which would apply them
;; again.
(defun call-with-bound-variable (fn body v &optional integerp)
  (let ((g (make-symbol (symbol-name v))))
    (subst v g
           (with-new-context (context)
             (when integerp
               (mkind g '$integer))
             (funcall fn (maxima-substitute g v body))))))

;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, apart from poles and
;; other points where it is undefined, else NIL. It says nothing about the
;; sign. REAL-CALL-P reads it, and so do RISPLIT and SIMP-CONJUGATE.
;; A function whose real domain has no simple test is declared complex
;; instead, among the kind declarations at the end of this file.
(defun real-if-last-arg-nonneg (e)
  (nonneg-arg-p (car (last e))))

(defun real-bessel-j-or-i (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n)
         (or (nonneg-arg-p z)
             (and (maxima-integerp n) (real-arg-p z))))))

(defun real-bessel-y-or-k (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n) (nonneg-arg-p z))))

(defun real-gamma-incomplete (e)
  (destructuring-bind (a &rest zs) (cdr e)
    (and (real-arg-p a)
         (every #'real-arg-p zs)
         (or (pos-integer-arg-p a) (every #'nonneg-arg-p zs)))))

;; Whether 1 - K*sin(t)^2, under the integral of an elliptic integral with
;; amplitude PHI, stays nonnegative for t from 0 to PHI because |PHI| <= %pi/2
;; and K*sin(PHI)^2 <= 1.
(defun sin-squared-bounded-p (k phi)
  (and (nonneg-arg-p (sub (div '$%pi 2) (take '(mabs) phi)))
       (nonneg-arg-p (sub 1 (mul k (power (take '(%sin) phi) 2))))))

;; beta_incomplete(a, b, z) is real for real a and b and z in [0, 1], below 0
;; when a is a positive integer, and above 1 when b is one.
(defun real-beta-incomplete (e)
  (destructuring-bind (a b &rest zs) (cdr e)
    (and (real-arg-p a)
         (real-arg-p b)
         (every #'real-arg-p zs)
         (or (pos-integer-arg-p a) (every #'nonneg-arg-p zs))
         (or (pos-integer-arg-p b)
             (every #'(lambda (z) (nonneg-arg-p (sub 1 z))) zs)))))

(mapc #'(lambda (s) (putprop (first s) (second s) 'real-valued-test))
  (list
   (list '%expintegral_e1 'real-if-last-arg-nonneg)
   (list '%expintegral_e
         #'(lambda (e) (and (real-arg-p (cadr e)) (nonneg-arg-p (caddr e)))))
   (list '%expintegral_li 'real-if-last-arg-nonneg)
   (list '%expintegral_ci 'real-if-last-arg-nonneg)
   (list '%expintegral_chi 'real-if-last-arg-nonneg)
   (list '%log_gamma 'real-if-last-arg-nonneg)
   (list '%plog 'real-if-last-arg-nonneg)
   (list '%bessel_j 'real-bessel-j-or-i)
   (list '%bessel_i 'real-bessel-j-or-i)
   (list '%struve_h 'real-bessel-j-or-i)
   (list '%struve_l 'real-bessel-j-or-i)
   (list '%bessel_y 'real-bessel-y-or-k)
   (list '%bessel_k 'real-bessel-y-or-k)
   (list '%gamma_incomplete 'real-gamma-incomplete)
   (list '%gamma_incomplete_lower 'real-gamma-incomplete)
   (list '%gamma_incomplete_regularized 'real-gamma-incomplete)
   (list '%gamma_incomplete_generalized 'real-gamma-incomplete)
   (list '%beta_incomplete 'real-beta-incomplete)
   (list '%beta_incomplete_regularized 'real-beta-incomplete)
   (list '%beta_incomplete_generalized 'real-beta-incomplete)
   (list '%inverse_erf
         #'(lambda (e) (and (pos-arg-p (add 1 (cadr e)))
                            (pos-arg-p (sub 1 (cadr e))))))
   (list '%inverse_erfc
         #'(lambda (e) (and (pos-arg-p (cadr e))
                            (pos-arg-p (sub 2 (cadr e))))))
   (list '%elliptic_kc #'(lambda (e) (pos-arg-p (sub 1 (cadr e)))))
   (list '%elliptic_ec #'(lambda (e) (nonneg-arg-p (sub 1 (cadr e)))))
   (list '%elliptic_f
         #'(lambda (e) (destructuring-bind (phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (pos-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%elliptic_e
         #'(lambda (e) (destructuring-bind (phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (nonneg-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%elliptic_pi
         #'(lambda (e) (destructuring-bind (n phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (pos-arg-p (sub 1 n))
                                  (sin-squared-bounded-p n phi))
                              (or (pos-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%jacobi_theta
         #'(lambda (e) (destructuring-bind (j z q) (cdr e)
                         (and (real-arg-p j)
                              (real-arg-p z)
                              (real-arg-p q)
                              (or (member j '(3 4)) (nonneg-arg-p q))))))
   ;; Below zero, the last argument of carlson_rc and carlson_rj gives the
   ;; Cauchy principal value, which is real.
   (list '%carlson_rc
         #'(lambda (e) (and (nonneg-arg-p (cadr e)) (real-arg-p (caddr e)))))
   (list '%carlson_rf #'(lambda (e) (every #'nonneg-arg-p (cdr e))))
   (list '%carlson_rd #'(lambda (e) (every #'nonneg-arg-p (cdr e))))
   (list '%carlson_rj
         #'(lambda (e) (and (every #'nonneg-arg-p (butlast (cdr e)))
                            (real-arg-p (car (last e))))))))
```

### 4.10 `src/compar.lisp`, in or after `(defun sign-mplus (x &aux s o e m)`

**Insert** the code below right after this block, after a blank line:

```lisp
	(t (setq sign s evens e odds o minus m))))
```

Insert:

```lisp
;; Whether SIGNDIFF may compare the values in L as real numbers. Where
;; COMPLEX-MODE-SIGN decides whether something is real, they must be known to
;; be real: log(x) - log(2) has the sign of x - 2 only where log(x) is real,
;; and abs(z) - z is not real for z = %i.
(defun signdiff-real-p (&rest l)
  (or (not (and *complexsign* *exact-signs*))
      (every #'real-arg-p l)))
```

### 4.11 `src/compar.lisp`, in or after `(defun signdiff (x)`

**Insert** the code below right after this block:

```lisp
                      (member (constp rhs) '(numer symbol) :test #'eq)
```

Insert:

```lisp
                      (not *exact-signs*)
```

### 4.12 `src/compar.lisp`, in or after `(defun signdiff (x)`

**Replace** this block:

```lisp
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
```

with:

```lisp
                      (kindp (caar lhs) '$increasing)
                      (signdiff-real-p lhs rhs))
                 (sign (sub (cadr lhs) (cadr rhs)))
                 t)
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$decreasing)
                      (signdiff-real-p lhs rhs))
                 (sign (sub (cadr rhs) (cadr lhs)))
                 t)
                ((and (not (atom lhs)) (eq (caar lhs) 'mabs)
                      (alike1 (cadr lhs) rhs)
                      (signdiff-real-p rhs))
```

### 4.13 `src/compar.lisp`, in or after `(defun sign-sin (e) ; e = sin(x)`

**Replace** this block:

```lisp
       ;; the argument to sin.
       (when *complexsign*
```

with:

```lisp
       ;; the argument to sin, unless it is known to be real.
       (when (and *complexsign* (not (real-arg-p x)))
```

### 4.14 `src/compar.lisp`, in or after `(defun sign-cos (e) ; e = cos(x)`

**Replace** this block:

```lisp
       ;; the argument to cos.
       (when *complexsign* 
```

with:

```lisp
       ;; the argument to cos, unless it is known to be real.
       (when (and *complexsign* (not (real-arg-p x)))
```

### 4.15 `src/compar.lisp`, in or after `(defun dmark (x m)`

**Replace** this block:

```lisp
(defun daddgr (flag x)
  (with-compsplt (lhs rhs x)
```

with:

```lisp
;; Call FORMS with LHS and RHS bound to the splitting of X by SPLIT, as
;; WITH-COMPSPLT does. The facts that FORMS learn are approximate if the split
;; is (NUMERICAL-SPLIT-P).
(defmacro with-fact-split ((lhs rhs x &optional (split 'compsplt)) &body forms)
  (let ((v (gensym)))
    `(let ((,v ,x))
       (multiple-value-bind (,lhs ,rhs) (,split ,v)
         (let ((*approximate-fact*
                (or *approximate-fact*
                    (numerical-split-p #',split ,v ,lhs ,rhs))))
           ,@forms)))))

;; Whether SPLIT split X into LHS and RHS by a sign that only a numerical value
;; decides, as SPLITPROD does when it cancels a constant factor: whether the
;; split differs where the signs of constants are exact.
(defun numerical-split-p (split x lhs rhs)
  (and (not *exact-signs*)
       (multiple-value-bind (l r)
           (let ((*exact-signs* t))
             (funcall split x))
         (not (and (alike1 l lhs) (alike1 r rhs))))))

(defun daddgr (flag x)
  (with-fact-split (lhs rhs x)
```

### 4.16 `src/compar.lisp`, in or after `(defun daddgr (flag x)`

**Replace** this block:

```lisp
(defun daddgq (flag x)
  (with-compsplt (lhs rhs x)
```

with:

```lisp
(defun daddgq (flag x)
  (with-fact-split (lhs rhs x)
```

### 4.17 `src/compar.lisp`, in or after `(defun daddeq (flag x)`

**Replace** this block:

```lisp
  (with-compsplt-eq (lhs rhs x)
    (mdata flag 'meqp lhs rhs)
    (list '($equal) lhs rhs)))

(defun daddnq (flag x)
  (with-compsplt-eq (lhs rhs x)
```

with:

```lisp
  (with-fact-split (lhs rhs x compsplt-eq)
    (mdata flag 'meqp lhs rhs)
    (list '($equal) lhs rhs)))

(defun daddnq (flag x)
  (with-fact-split (lhs rhs x compsplt-eq)
```

### 4.18 `src/compar.lisp`, in or after `(defun mfact (r x y)`

**Insert** the code below right after this block:

```lisp
    (when *derived-fact* (putprop f t 'derived))
```

Insert:

```lisp
    (when *approximate-fact* (putprop f t 'approximate))
```

### 4.19 `src/compar.lisp`, in or after `(defun initialize-numeric-constant (c)`

**Replace** this block:

```lisp
    (learn `((mequal) ,c ,(mget c '$numer)) t)))
```

with:

```lisp
    ;; C equals its numerical value only approximately, and signs ignore that
    ;; fact while *EXACT-SIGNS* is true. Every constant in
    ;; *BUILTIN-NUMERIC-CONSTANTS* is positive.
    (let ((*approximate-fact* t))
      (learn `((mequal) ,c ,(mget c '$numer)) t))
    (learn `((mgreaterp) ,c 0) t)))
```

### 4.20 `src/compar.lisp`, in or after `(eval-when (:load-toplevel :execute)`

**Insert** the code below right after this block:

```lisp
	  (kind %lambert_w $complex)
```

Insert:

```lisp
	  (kind %generalized_lambert_w $complex)
	  (kind %hankel_1 $complex)
	  (kind %hankel_2 $complex)
	  (kind %inverse_jacobi_sn $complex) (kind %inverse_jacobi_cn $complex)
	  (kind %inverse_jacobi_dn $complex) (kind %inverse_jacobi_ns $complex)
	  (kind %inverse_jacobi_nc $complex) (kind %inverse_jacobi_nd $complex)
	  (kind %inverse_jacobi_sc $complex) (kind %inverse_jacobi_sd $complex)
	  (kind %inverse_jacobi_cs $complex) (kind %inverse_jacobi_ds $complex)
	  (kind %inverse_jacobi_cd $complex) (kind %inverse_jacobi_dc $complex)
```

### 4.21 `src/conjugate.lisp`, in or after `(defun simp-conjugate (e f z)`

**Insert** the code below right after this block, after a blank line:

```lisp
	((and (symbolp (mop e)) (get (mop e) 'real-valued)) e)
```

Insert:

```lisp
	((let ((test (safe-get (mop e) 'real-valued-test)))
	   (and test (not (decl-complexp (mop e))) (funcall test e)))
	 ;; A function that is real for these arguments, as csign finds.
	 e)
```

### 4.22 `src/db.lisp`, in or after `(defun cntxt (dat con)`

**Replace** this block:

```lisp
(defun cntp (f)
  (cond ((not (setq f (sel f con))))
```

with:

```lisp
;; Whether the datum F is in a context that is active. An approximate fact
;; is in none while *EXACT-SIGNS* is true.
(defun cntp (f)
  (cond ((and *exact-signs* (zl-get f 'approximate)) nil)
	((not (setq f (sel f con))))
```

### 4.23 `src/globals.lisp`

**Insert** the code below right after this block, after a blank line:

```lisp
  "While T, MFACT marks new facts as derived, which $FACTS does not list.")
```

Insert:

```lisp
(defvar *approximate-fact* nil
  "While T, MFACT marks new facts as approximate: they hold for a numerical
  value of a constant, such as %pi = 3.141592653589793, not for the constant.")

(defvar *exact-signs* nil
  "When true, SIGN1 and SIGNDIFF never evaluate a constant numerically, LEARN
  learns no facts from numerical values, and the fact database ignores the
  approximate ones. A sign comes from the form of an expression and from exact
  facts only.")
```

### 4.24 `src/limit.lisp`, in or after `(defun abeq1 (bl)`

**Insert** the code below right after this block, after a blank line:

```lisp
	(t (equal (getsignl (m1- `((mabs) ,bl))) 0))))
```

Insert:

```lisp
;; While SIMPLIMIT takes the limit of a product, the list of its factors. Only
;; then are the terms that SIMPLIMTIMES gets the factors of the expression
;; itself, not limits taken already, as LIMIT2 passes them.
(defvar *simplimit-factors* nil)
```

### 4.25 `src/limit.lisp`, in or after `(defun simplimit (exp var val)`

**Replace** this block:

```lisp
    ((mtimesp exp)  (simplimtimes (cdr exp)))
```

with:

```lisp
    ((mtimesp exp)
     (let ((*simplimit-factors* (cdr exp)))
       (simplimtimes (cdr exp))))
```

### 4.26 `src/limit.lisp`, in or after `(defun simplimtimes (exp)`

**Replace** this block:

```lisp
        (constant-zero nil) (constant-infty nil) (ind-prod 1))
```

with:

```lisp
        (constant-zero nil) (constant-infty nil) (ind-prod 1)
        (prod-varies nil))
```

### 4.27 `src/limit.lisp`, in or after `(defun simplimtimes (exp)`

**Replace** this block:

```lisp
           (setq prod (m* prod y)))
```

with:

```lisp
           (setq prod (m* prod y)
                 prod-varies (or prod-varies (among var term))))
```

### 4.28 `src/limit.lisp`, in or after `(defun simplimtimes (exp)`

**Replace** this block:

```lisp
            (if (and (member (csign prod) '($pnz $pz $nz))
                     (not (eq t (mnqp 0 ($imagpart prod)))))
              (throw 'limit t)
              '$infinity))
```

with:

```lisp
            ;; CSIGN answers T for any PROD with %i outside abs(), which says
            ;; nothing about zero either: %i*a vanishes for a = 0. Declining
            ;; can leave such a limit unevaluated, so on the second try of
            ;; $LIMIT, which may ask (*GETSIGNL-ASKSIGN-OK*), ask whether PROD
            ;; vanishes. If it does, the product vanishes when EXP holds the
            ;; factors of the expression itself and all those in PROD are free
            ;; of VAR. Else decline: the terms may be limits of an expression
            ;; that does not vanish, as for %i*(a+x)/x as x -> 0.
            (let ((sgn (csign prod)))
              (cond ((not (and (member sgn '($pnz $pz $nz t))
                               (not (eq t (mnqp 0 ($imagpart prod))))))
                     '$infinity)
                    ((or (not (eq sgn t)) (not *getsignl-asksign-ok*))
                     (throw 'limit t))
                    ((not (eq ($asksign (take '(mabs) prod)) '$zero))
                     '$infinity)
                    ((or prod-varies (not (eq exp *simplimit-factors*)))
                     (throw 'limit t))
                    (t 0))))
```

### 4.29 `src/rpart.lisp`, in or after `(defun absarg1 (arg)`

**Replace** this block:

```lisp
	       (let ((fact (assume `(($notequal) ,arg 0))))
	       (unwind-protect
			(absarg arg)
			(forget fact)))))
```

with:

```lisp
	       (let* ((pat `(($notequal) ,arg 0))
		      (fact (assume pat)))
	       (unwind-protect
			(absarg arg)
			;; Forget PAT, not FACT. For a constant ARG, FACT says
			;; -ARG # 0, which FORGET splits into ARG # 0, a fact
			;; that is not there.
			(unless (atom fact) (forget pat))))))
```

### 4.30 `src/rpart.lisp`, in or after `(defun risplit (l)`

**Insert** the code below right after this block:

```lisp
           ;; under its name, as csign takes it.
```

Insert:

```lisp
           (cons l 0))
          ((let ((test (safe-get (mop l) 'real-valued-test)))
             (and test (not (decl-complexp (mop l))) (funcall test l)))
           ;; A function that is real for these arguments, as csign finds.
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended before the closing block that starts with `/* Leave this at the end of the file! */`. The known failures registered for `rtest_sign` all come earlier, so their numbers stay valid.

```
/* Bug #5226: "csign(gamma(z)) is pnz for a z declared complex"
   Bug #5863: "csign of a function call ignores non-real arguments: csign(zeta(z)) is pnz for a complex z" */

block([z],
  local(z),
  declare(z, complex),
  map(lambda([e], member(csign(e), [complex, imaginary])),
      [zeta(z), psi[0](z), bessel_j(0, z), z!, f(z), f(%i), zeta(%i) - zeta(-%i),
       psi[0](%i), bessel_j(0, 1 + %i), airy_ai(1 + %i)]));
[true, true, true, true, true, true, true, true, true, true]$

block([x],
  local(x),
  [csign(zeta(x)), csign(psi[0](x)), csign(bessel_j(0, x)), csign(f(x)), csign(airy_ai(x))]);
[pnz, pnz, pnz, pnz, pnz]$

/* Functions that are not real for every real argument */

block([x],
  local(x),
  map(lambda([e], member(csign(e), [complex, imaginary])),
      [expintegral_e1(-1), log_gamma(-1/2), bessel_y(0, -1), bessel_k(0, -1),
       bessel_j(1/2, -1), expintegral_ci(-1), inverse_erf(2),
       gamma_incomplete(1/2, -1), elliptic_kc(2), hankel_1(0, 1),
       expintegral_e1(x), log_gamma(x), bessel_y(0, x)]));
[true, true, true, true, true, true, true, true, true, true, true, true, true]$

/* exp(expintegral_e1(-1)) = -exp(-expintegral_ei(1)) */
[is(csign(exp(expintegral_e1(-1))) = pos),
 is(abs(expintegral_e1(-1)^2) = expintegral_e1(-1)^2)];
[false, false]$

block([x, m],
  local(x, m),
  assume(x > 0, m < 1),
  [map(lambda([e], member(csign(e), [complex, imaginary])),
       [expintegral_e1(x), log_gamma(x), bessel_k(0, x), bessel_j(1/2, x),
        gamma_incomplete(1/2, x), bessel_j(2, -x), elliptic_kc(m)]),
   rectform(log_gamma(x)), rectform(struve_h(1/2, x)), rectform(elliptic_kc(m)),
   rectform(inverse_erf(1/2)), conjugate(elliptic_kc(m)), conjugate(inverse_erf(1/2))]);
[[false, false, false, false, false, false, false],
 log_gamma(x), struve_h(1/2, x), elliptic_kc(m), inverse_erf(1/2),
 elliptic_kc(m), inverse_erf(1/2)]$


/* Where special functions are real: poles and principal values */

block([x],
  local(x),
  [csign(expintegral_e1(x^2)), csign(log_gamma(abs(x))), csign(bessel_y(1, x^2)),
   csign(gamma_incomplete(a, x^2)), csign(expintegral_e1(-x^2))]);
[pnz, pnz, pnz, pnz, complex]$

[csign(carlson_rc(1, -1)), csign(carlson_rj(1, 2, 3, -1)), csign(elliptic_f(3/10, 2)),
 csign(elliptic_e(3/10, 2)), csign(elliptic_pi(2, 3/10, 1/2)), csign(elliptic_f(3/2, 2))];
[pos, neg, pos, pos, pos, complex]$

/* jacobi_theta(1, z, q) and jacobi_theta(2, z, q) have the factor q^(1/4) */
[csign(jacobi_theta(1, 1, -1/3)), csign(jacobi_theta(2, 1, -1/3)),
 csign(jacobi_theta(3, 1, -1/3)), csign(jacobi_theta(4, 1, -1/3)),
 csign(jacobi_theta(1, 1, 1/3)), is(imagpart(jacobi_theta(1, 1, -1/3)) = 0)];
[complex, complex, pos, pos, pos, false]$

/* a is a tiny negative number that sign() rounds to zero */
block([a : log(2) - 69314718055994531/10^17],
  [is(imagpart(struve_h(-4/3, a)) = 0), is(imagpart(carlson_rf(a, 1, 2)) = 0),
   is(imagpart(beta_incomplete(1/2, 1/2, a)) = 0)]);
[false, false, false]$

/* A declaration overrides what is known about a function */
block([r],
  assume(y < 1),
  declare(elliptic_kc, complex),
  r : [conjugate(elliptic_kc(y)), csign(elliptic_kc(y)),
       is(rectform(elliptic_kc(y)) = elliptic_kc(y))],
  remove(elliptic_kc, complex),
  forget(y < 1),
  r);
[conjugate(elliptic_kc(y)), complex, false]$

/* No error for a subscripted function, or for an argument whose sign is an error */
[length(errcatch(csign(bessel_j[1](x, y)))),
 length(errcatch(imagpart(f(gamma_incomplete_generalized(0, -2, -1))))),
 length(errcatch(rectform(f(carlson_rf(0, 0, 2)))))];
[1, 1, 1]$

/* The question is about abs(f(%i)), not about 1 */
with_answers([zero(abs(f(%i))) = nonzero], asksign(abs(f(%i)^2)));
pos$

/* f(%i)^2 and %i*a may be zero */
[with_answers([zero(abs(f(%i))) = nonzero], limit(x*f(%i)^2, x, inf)),
 with_answers([zero(a) = zero], limit(x*%i*a, x, inf))];
[infinity, 0]$

[with_answers([zero(a) = nonzero], limit(x*%i*a, x, inf)), limit(x*(1 + %i), x, inf)];
[infinity, infinity]$

/* When the factor that may vanish does, a product with factors free of x vanishes */
[with_answers([zero(abs(f(%i))) = zero], limit(x*f(%i)^2, x, inf)),
 with_answers([zero(abs(b + %i*a)) = zero], limit(x*(b + %i*a), x, inf))];
[0, 0]$

with_answers([zero(abs(b + %i*a)) = nonzero], limit(x*(b + %i*a), x, inf));
infinity$

/* A sum that need not be real: the question is about abs() of it */
with_answers([zero(abs(log_gamma(a) - log(2))) = nonzero], asksign(abs(log_gamma(a) - log(2))));
pos$

/* A constant that SIGN1 rounds to zero makes no product with it nonnegative */
block([a : log(2) - 69314718055994531/10^17],
  [is(imagpart(struve_h(-4/3, a*x^2)) = 0), is(imagpart(beta_incomplete(1/10, 1/2, a*x^2)) = 0)]);
[false, false]$

/* A numerical value does not make a call real where its domain test fails:
   gamma_incomplete_generalized(-1, -2, 4/3) has imaginary part %pi */
block([g : gamma_incomplete_generalized(-1, -2, 4/3)],
  [is(imagpart(struve_h(1, g)) = 0), is(imagpart(elliptic_e(g, 1/2)) = 0)]);
[false, false]$

/* The variable that a call binds is not the variable the facts are about */
block([r],
  assume(x > 0),
  r : [csign('limit(log(x), x, -1)), csign('at(sqrt(x), x = -1)), csign('integrate(sqrt(x), x, -2, -1)),
       csign('sum(f(k), k, 1, n))],
  forget(x > 0),
  r);
[complex, complex, complex, pnz]$


/* When the question says the factor vanishes, the other terms remain */
with_answers([zero(a) = zero], limit(%i*(a + x)/x, x, 0, plus));
%i$

with_answers([zero(a) = zero], limit(%i*(a + x)/x^2, x, 0, plus));
infinity$

with_answers([zero(a) = zero], limit(%i*(a + sin(x))/x, x, 0, plus));
%i$

with_answers([zero(a) = nonzero], limit(%i*(a + x)/x, x, 0, plus));
infinity$

/* A constant call that is not real is not taken to be real because the sign
   of an expression around it is real:
   gamma_incomplete_generalized(-1, -2, 4/3) has imaginary part %pi */
block([g : gamma_incomplete_generalized(-1, -2, 4/3)],
  [is(imagpart(struve_h(1, g + 1)) = 0), is(imagpart(elliptic_e(g + 1, 1/2)) = 0),
   csign(f(g)), csign(f(g + 1)), csign(f(2*g)), csign(f(sin(g)))]);
[false, false, complex, complex, complex, complex]$

/* A product with a factor that SIGN1 rounds to zero is not zero */
block([a : log(2) - 69314718055994531/10^17],
  is(imagpart(elliptic_f(a*%i*x, 1/2)) = 0));
false$

/* A complex variable is not free in a call that binds it */
block([z],
  local(z),
  declare(z, complex),
  [csign('integrate(z, z, 0, 1)), csign('sum(z, z, 1, 3)), csign('limit(z, z, 2)),
   csign('integrate(z, z)), csign('at(f(z), z = 1)), csign('at(f(z), z = %i)),
   csign('at(f(z, y), [z = 1, y = 2])), csign('at(f(z, y), [z = %i, y = 2]))]);
[pnz, pnz, pnz, complex, pnz, complex, pnz, complex]$

/* The index of a held sum or product from an integer is an integer */
[csign('sum((-1)^k, k, 1, n)), csign('product((-1)^k, k, 1, n))];
[pnz, pnz]$

/* The index of a sum or product from a noninteger need not be an integer:
   the terms here are %i, -%i and %i */
[csign('sum((-1)^k, k, 1/2, 5/2)), csign('product((-1)^k, k, 1/2, 5/2))];
[complex, complex]$

/* A variable bound over limits that are not real is not real */
block([z],
  local(z),
  declare(z, complex),
  [csign('sum(k, k, z, z + 1)), csign('integrate(x, x, 0, z))]);
[complex, complex]$

/* A bound variable declared scalar or mainvar is bound all the same */
block([u, v, r],
  local(u, v),
  declare(u, scalar, v, mainvar),
  assume(u > 0, v > 0),
  r : [csign('limit(log(u), u, -1)), csign('limit(log(v), v, -1))],
  forget(u > 0, v > 0),
  r);
[complex, complex]$

/* csign leaves nothing behind of the variable it binds */
block([p : props],
  for r thru 3 do csign('sum(k, k, 1, n)),
  is(props = p));
true$

/* A sum with a term that a bigfloat value would round to zero */
block([a : log(2) - 69314718055994531/10^17],
  is(imagpart(elliptic_f(1 + %i*a*x, 1/2)) = 0));
false$

/* Just beyond a pole the value is not real, whatever a bigfloat says */
block([w : elliptic_pi(2, %pi/4 + 10^-18, 1/2)],
  [is(imagpart(w) = 0), block([fpprec : 50], is(imagpart(w) = 0))]);
[false, false]$

/* A call that is not constant inside arithmetic gets its sign from SIGN-ANY */
block([h],
  local(h),
  declare(h, imaginary),
  [csign(f(h(x)^2)), csign(f(%i*h(x)))]);
[pnz, pnz]$

/* Constants that are not real, though their float value is real or zero, or
   there is none */
block([a : asin(exp(1000))/1000, b : 10^9*acosh(1 - 10^-18), w],
  w : elliptic_f(a, 1/2),
  [csign(f(a)), is(imagpart(w) = 0), is(conjugate(w) = w), is(abs(w^2) = w^2),
   csign(f(b)), is(imagpart(elliptic_f(b, 1/2)) = 0),
   is(imagpart(elliptic_f(acos(1 + 10^-16), 1/2)) = 0)]);
[complex, false, false, false, complex, false, false]$

/* A constant whose float value has the wrong sign: it is about -0.173 */
block([a : 67*10^14*sqrt(2) - 9475230867899737],
  [is(imagpart(elliptic_kc(1 - a)) = 0),
   is(conjugate(elliptic_kc(1 - a)) = elliptic_kc(1 - a)),
   is(imagpart(struve_h(1/2, a)) = 0)]);
[false, false, false]$

/* A small positive constant */
csign(f(log_gamma(log(1 + 10^-8))));
pnz$

/* A difference of values of an increasing function has the sign of the
   difference of the arguments only where the values are real */
block([a : log(x) - log(2), b : asin(x) - asin(1/3), c : atanh(x) - atanh(1/3)],
  [csign(f(a)), csign(f(b)), csign(f(c)),
   is(imagpart(elliptic_f(a, 1/2)) = 0), is(abs(f(a)^2) = f(a)^2)]);
[complex, complex, complex, false, false]$

/* abs(z) - z is not real for a complex z */
block([r],
  declare(z, complex),
  r : is(imagpart(elliptic_f(abs(z) - z, 1/2)) = 0),
  remove(z, complex),
  r);
false$

/* A fact about x and %pi says nothing about x and a number close to %pi */
block([r : 31415926535897932/10^16, u],
  assume(x < %pi),
  u : is(imagpart(elliptic_kc(1 + x - r)) = 0),
  forget(x < %pi),
  u);
false$

/* A fact about x and a constant whose float value has the wrong sign */
block([a : 67*10^14*sqrt(2) - 9475230867899737, u],
  assume(x > a),
  u : is(imagpart(elliptic_kc(1 - x)) = 0),
  forget(x > a),
  u);
false$

/* A fact whose constant factor only a numerical value signs:
   9475230867899737^2 > 2*(67*10^14)^2, so a < 0 */
block([a : 67*10^14*sqrt(2) - 9475230867899737, u],
  assume(a*x > 0),
  u : [is(imagpart(elliptic_kc(1 - x)) = 0), csign(f(log(x)))],
  forget(a*x > 0),
  u);
[false, complex]$

/* A fact derived by a numerical sign from one with abs: x = -10, y = 0
   satisfies the assumption */
block([c : 67*10^14*sqrt(2) - 9475230867899737, u],
  assume(c*abs(x) + y < 1),
  u : csign(f(log(1 - c*x - y))),
  forget(c*abs(x) + y < 1),
  u);
complex$

/* cos of a real argument, nested 30 deep */
block([w : x],
  for i thru 30 do w : cos(w),
  csign(f(w)));
pnz$

/* A fact assumed for a while about a constant of unknown sign goes again:
   392 - 8*sqrt(2626) is about -17.96 */
block([c : 392 - 8*sqrt(2626)],
  [csign(f(sin(x + sqrt(c)))), facts()]);
[complex, []]$
```

**Modified**, `tests/rtest_abs.mac`, the two tests under `/* SF bug #2549: "function sqrt gives incorrect result" */`. There `z` is declared complex, so `f(z)` is not known to be real, and neither is `z(q)` or its derivative. Both old expectations simplify as if they were real, and both are wrong. With `f(z) = %i`, `sqrt(f(z)^2*conjugate(f(z))^2)` is `1`, but `abs(f(z))*sqrt(conjugate(f(z))^2)` is `%i`. With `z(q) = %i*q`, the derivative is `%i`, and the same happens. The expressions are now left alone. The comment saying "at least this result is not incorrect" holds for the new result.

Old:

```
abs('diff(z(q),q,1))*sqrt(conjugate('diff(z(q),q,1))^2);

sqrt(f(z)^2*conjugate(f(z))^2);
abs(f(z))*sqrt(conjugate(f(z))^2);
```

New:

```
sqrt(('diff(z(q),q,1))^2*conjugate('diff(z(q),q,1))^2);

sqrt(f(z)^2*conjugate(f(z))^2);
sqrt(f(z)^2*conjugate(f(z))^2);
```

**Modified**, `tests/rtest_elliptic.mac`, the test that checks `jacobi_epsilon(u, m)` at `x = 0.3 + 0.2*%i, m = 0.5 + 0.5*%i`. `cabs` of the difference of noun forms no longer evaluates to a number, so the test applies `float` first. It passes on master too.

Old:

```
    block([d : cabs(rectform(subst(vals, jacobi_epsilon(u, m))
                             - jacobi_epsilon(subst(vals, u), subst(vals, m))))],
```

New:

```
    block([d : cabs(float(rectform(subst(vals, jacobi_epsilon(u, m))
                             - jacobi_epsilon(subst(vals, u), subst(vals, m)))))],
```

Run on a build of exactly this state: `rtest_sign`, `rtest_abs`, `rtest_elliptic`, `rtestconjugate`, `rtest_limit`, `rtest_limit_extra`, `rtest16`, `rtest_integrate`, `rtest_gamma`, `rtest_expintegral`, `rtest_limit_gruntz`, `rtest_maxmin`, `rtestsum`, `rtest_laplace` and `rtest_hypgeo` gave no unexpected errors (7,531 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,959 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Fix csign() of functions with non-real values

csign() took a function call without a sign rule to be real whatever its
arguments were. So csign(zeta(%i) - zeta(-%i)), csign(psi[0](%i)) and
csign(bessel_j(0, 1 + %i)) were pnz, and so were csign(zeta(z)),
csign(z!) and csign(f(z)) for a z declared complex. Special functions
that are complex for some real arguments counted as real everywhere.
csign(expintegral_e1(-1)) was pnz, and csign(exp(expintegral_e1(-1))), a
negative number, was pos. abs() and sqrt() simplified on that basis, as
in abs(expintegral_e1(-1)^2) = expintegral_e1(-1)^2. A held call such as
'limit(log(x), x, -1) counted as real when facts said x > 0, though they
say nothing about the x inside it.

Now csign() returns complex for such a call unless it can show that the
call is real. A function is still taken to be real for real arguments,
so csign(f(x)) stays pnz while csign(f(%i)) is complex. Special
functions such as log_gamma, bessel_y, gamma_incomplete, the elliptic
integrals and the Carlson functions now tell csign() where they are
real, and a few with no simple rule, such as hankel_1, are declared
complex. The variable that a held integral, sum, product, limit or at()
binds is a new variable inside it, real if the limits are, and an
integer in a sum or product from an integer, so that csign('sum((-1)^k,
k, 1, n)) stays pnz. rectform() and conjugate() use the same rules, so
for m < 1, rectform(elliptic_kc(m)) is now elliptic_kc(m). Whether an
argument is real, or in a function's real domain, is decided exactly,
never from a numerical value, which can have the wrong sign after
cancellation or be rounded to zero. Where nothing exact decides it, as
for %pi - 3 > 0, the call counts as not known to be real. Facts that
hold only for a numerical value play no part in it: those Maxima keeps
for its constants, such as %pi = 3.141592653589793, and those that
assume() files with the help of one, as when assume(a*x > 0) files x > 0
for a constant a that only a float value shows to be positive. log(x) -
log(2) has the sign of x - 2 there only if both logarithms are real.

limit(x*%i*a, x, inf) was infinity, which is wrong for a = 0. Now it
asks whether a is zero, as limit(x*a, x, inf) asks for the sign of a,
and returns 0 or infinity. The same goes for limit(%i*(a + x)/x, x, 0,
plus), which is %i for a = 0.

Two tests for bug #2549 in rtest_abs, where z is declared complex,
expected sqrt(f(z)^2*conjugate(f(z))^2) and the same expression for
the derivative of z(q) to simplify as if f(z) and the derivative were
real. Both are now left alone. A test in rtest_elliptic now applies
float() before cabs(), so that it still compares numbers.

This fixes bug #5226, and bug #5863 apart from csign(max(x, %i)),
which stays pnz because max() is defined only for real arguments.

AI-Assisted-By: Claude Opus 5.5
```
