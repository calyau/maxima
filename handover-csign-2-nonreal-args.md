# Handover 2 of 5: csign() of function calls with non-real values

## 1. Summary

**csign() no longer calls a function call real when its arguments, or the function's real domain, say otherwise.**

csign() took any function call without a sign rule to be real, so `zeta(%i)-zeta(-%i)`, `psi[0](%i)` and `expintegral_e1(-1)` came out `pnz`, and `exp(expintegral_e1(-1))`, a negative number, `pos`. Now a function counts as real only for real arguments, as csign() of each argument finds them, special functions that are complex for some real arguments carry a test for where they are real, and a few without a simple test are declared complex. Handover 3 makes rectform() and conjugate() follow csign().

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

Internals:

- `SIGN-ANY` falls back on the fact database, which leaves an unknown function call at `pnz`. In complex mode it now asks the new predicate `REAL-CALL-P` whether the call is known to be real, and answers `complex` if not. The call stays in `ODDS`, so `asksign` asks about the call.
- `REAL-CALL-P` takes a call to be real if the function is declared real or has the `REAL-VALUED` property, and not if it is declared complex. Otherwise its `REAL-VALUED-TEST` property decides, or, for a function without one, whether every argument is real (`REAL-ARG-P`). A subscripted variable is real.
- `REAL-ARG-P` is true unless csign of the argument is `complex` or `imaginary`. An error in taking the sign, as for a string, counts as not real (`COMPLEX-MODE-SIGN`). This is the ordinary csign: the patch adds no numerical evaluation of its own, and csign and sign keep agreeing on constants.
- The `REAL-VALUED-TEST` functions check the real domain with `REAL-ARG-P`, `POS-ARG-P` and `NONNEG-ARG-P`. `log_gamma(x)`, for instance, is real for `x >= 0`, and `bessel_j(n, x)` for real `n` and `x >= 0`, or an integer `n` and any real `x`.
- `*REAL-CALL-MEMO*`, an `EQ` hash table that the outermost `REAL-CALL-P` binds, keeps what it found for each call. The sign of a sum looks at its terms more than once, so without the memo the work grew by a factor of about 1.6 for each level of a nesting such as `f(f(f(x) + 1) + 1)`, to 20 ms at 12 levels. Timed against master, interleaved, four runs each: the core suite took 68 to 84 s, master 70 to 88 s, which is within the noise. csign now takes the sign of each argument, which costs time on deep nests: `f(f(...f(x)))` 100 deep takes 0.6 to 0.8 ms per call (master 0.015 to 0.018 ms), `f(f(f(x) + 1) + 1)` 40 deep 21 to 26 ms (master 0.04 to 0.05 ms), and `f(w)` with `w` ten levels of `cos` deep 31 to 47 ms (master 0.003 to 0.005 ms), as much as `csign(w)` itself takes on master, 29 to 48 ms.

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

### 4.2 `src/compar.lisp`, in or after `(defun sign-any (x)`

**Replace** this block:

```lisp
			(ncons x)))))))
```

with:

```lisp
			(ncons x)))
	 ;; In complex mode a call is complex if the facts leave its sign open
	 ;; and nothing shows that it is real.
	 (when (and *complexsign*
		    (member sign '($pnz $pn))
		    (not (atom x))
		    (not (real-call-p x)))
	   (setq sign '$complex))))))

;; While the outermost REAL-CALL-P runs, what it has found for each call, keyed
;; by EQ. Without it, csign would look at the calls in an expression such as
;; f(f(f(x) + 1) + 1) exponentially often.
(defvar *real-call-memo* nil)

;; Whether the call X of a function, or of a subscripted function, is real as
;; far as csign can tell. A function declared real, or with the REAL-VALUED
;; property, is real for every argument, one declared complex for none, and
;; one with the REAL-VALUED-TEST property where its test says so. Any other
;; function is real for real arguments, as csign takes an undeclared variable
;; to be real. A subscripted variable is real. CSIGN, RECTFORM and CONJUGATE
;; all decide by this.
(defun real-call-p (x)
  (if *real-call-memo*
      (multiple-value-bind (real found) (gethash x *real-call-memo*)
        (if found
            real
            (setf (gethash x *real-call-memo*) (real-call-p-1 x))))
      (let ((*real-call-memo* (make-hash-table :test 'eq)))
        (real-call-p x))))

(defun real-call-p-1 (x)
  (let* ((subfunp (mqapplyp x))
         (op (if subfunp (subfunname x) (caar x)))
         (test (and (not subfunp) (safe-get op 'real-valued-test))))
    (cond ((or ($subvarp x)
               (safe-get op 'real-valued)
               (and (symbolp op) (decl-realp op)))
           t)
          ((and (symbolp op) (decl-complexp op))
           nil)
          (test (funcall test x))
          (t (every #'real-arg-p
                    (if subfunp
                        (append (subfunsubs x) (subfunargs x))
                        (cdr x)))))))

;; The csign of E, or $COMPLEX if taking it signals an error.
(defun complex-mode-sign (e)
  (let (($errormsg nil))
    (or (car (errcatch ($csign e))) '$complex)))

(defun real-arg-p (a)
  (not (member (complex-mode-sign a) '($complex $imaginary))))

(defun pos-arg-p (a)
  (eq (complex-mode-sign a) '$pos))

(defun nonneg-arg-p (a)
  (member (complex-mode-sign a) '($pos $pz $zero)))

(defun pos-integer-arg-p (a)
  (and (maxima-integerp a) (pos-arg-p a)))

;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, else NIL. It says
;; nothing about the sign. A function whose real domain has no simple test is
;; declared complex instead, among the kind declarations at the end of this
;; file.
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
         #'(lambda (e) (and (real-arg-p (cadr e))
                            (pos-arg-p (sub 1 (caddr e))))))
   (list '%elliptic_e
         #'(lambda (e) (and (real-arg-p (cadr e))
                            (nonneg-arg-p (sub 1 (caddr e))))))
   (list '%elliptic_pi
         #'(lambda (e) (destructuring-bind (n phi m) (cdr e)
                         (and (real-arg-p phi)
                              (pos-arg-p (sub 1 n))
                              (pos-arg-p (sub 1 m))))))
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

### 4.3 `src/compar.lisp`, in or after `(eval-when (:load-toplevel :execute)`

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

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended before the closing block that starts with `/* Leave this at the end of the file! */`. The known failures registered for `rtest_sign` all come earlier, so their numbers stay valid.

```
/* SF bug #5863: csign of a call whose value is not real */
[csign(expintegral_e1(-1)), csign(exp(expintegral_e1(-1))),
 csign(zeta(%i) - zeta(-%i)), csign(psi[0](%i)), csign(bessel_j(0, 1 + %i))];
[complex, complex, complex, complex, complex]$

/* SF bugs #5226 and #5863: a function is taken to be real for real
   arguments only */
block([u],
  declare(z, complex),
  u : [csign(f(x)), csign(f(%i)), csign(f(z)), csign(zeta(z)), csign(z!),
       csign(f[1](x)), csign(f[z](x))],
  remove(z, complex),
  u);
[pnz, complex, complex, complex, complex, pnz, complex]$

/* Special functions that are real for some real arguments only */
[csign(log_gamma(x)), csign(log_gamma(3)), csign(bessel_y(0, -1)),
 csign(elliptic_kc(2)), csign(elliptic_kc(1/2)), csign(expintegral_e1(1)),
 csign(hankel_1(0, 1))];
[complex, pos, complex, complex, pos, pos, complex]$

/* abs() of the square of a call that need not be real */
[is(abs(expintegral_e1(-1)^2) = expintegral_e1(-1)^2), abs(f(x)^2),
 abs(f(%i)^2)];
[false, f(x)^2, abs(f(%i))^2]$

/* Nested calls must not cause exponential recomputation */
block([w : x], for i thru 40 do w : f(w) + 1, csign(w));
pnz$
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

Run on a build of exactly this state: `rtest_sign`, `rtest_abs`, `rtest_elliptic`, `rtestconjugate`, `rtest_limit`, `rtest_limit_extra`, `rtest16`, `rtest_integrate`, `rtest_gamma`, `rtest_expintegral`, `rtest_limit_gruntz`, `rtest_maxmin`, `rtestsum`, `rtest_laplace` and `rtest_hypgeo` gave no unexpected errors (7,490 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,903 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Fix csign() of functions with non-real values

csign() took a function call without a sign rule to be real whatever its
arguments were. So csign(zeta(%i) - zeta(-%i)), csign(psi[0](%i)) and
csign(bessel_j(0, 1 + %i)) were pnz, and so were csign(zeta(z)) and
csign(f(z)) for a z declared complex. Special functions that are complex
for some real arguments counted as real everywhere:
csign(expintegral_e1(-1)) was pnz, and csign(exp(expintegral_e1(-1)))
was pos. abs() simplified on that basis, as in
abs(expintegral_e1(-1)^2) = expintegral_e1(-1)^2.

Now csign() returns complex for such a call unless it can show that the
call is real. A function is taken to be real for real arguments, as
csign() takes an undeclared variable to be real, so csign(f(x)) stays
pnz while csign(f(%i)) is complex. csign() of each argument decides
whether it is real. Special functions such as log_gamma, bessel_y,
gamma_incomplete, the elliptic integrals and the Carlson functions tell
csign() where they are real, and a few with no simple rule, such as
hankel_1, are declared complex.

Two tests for bug #2549 in rtest_abs, where z is declared complex,
expected sqrt(f(z)^2*conjugate(f(z))^2) and the same expression for the
derivative of z(q) to simplify as if f(z) and the derivative were real.
Both are now left alone. A test in rtest_elliptic now applies float()
before cabs(), so that it still compares numbers.

This fixes bug #5226, and bug #5863 apart from csign(max(x, %i)), which
stays pnz because max() is defined only for real arguments.

AI-Assisted-By: Claude Opus 5.5
```
