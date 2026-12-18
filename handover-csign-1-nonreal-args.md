# Handover 1 of 4: csign() of function calls with non-real arguments

## 1. Summary

**csign() no longer calls a function call real when its arguments, or the function's real domain, say otherwise.**

csign() took any function call without a sign rule to be real, so `zeta(%i)-zeta(-%i)`, `psi[0](%i)` and `expintegral_e1(-1)` came out `pnz` and `exp(expintegral_e1(-1))`, a negative number, `pos`. Now a call counts as real only for real arguments, special functions that are complex for some real arguments carry a test for where they are real, and a few without a simple test are declared complex.

Landing order: this is the first of four handovers (`handover-csign-1` to `-4`) and applies to master as of `ec96b05`. Each later one applies on top of the one before.

## 2. Reproducer/Demo

**Old** (master, `ec96b05`, executed):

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
(%i9) float(exp(expintegral_e1(-1)))
(%o9) 2.718281828459045^expintegral_e1(-1)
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

`%o9` shows that `exp(expintegral_e1(-1))` is negative (the imaginary part is rounding noise), so the old `pos` in `%o8` was wrong, and so was `%o10`, which used it.

Internals: the fallback at the end of `SIGN-ANY` takes the sign from the fact database, which leaves an unknown function call at `pnz`. In complex mode it now asks the new predicate `REAL-CALL-P` whether the call is known to be real, and answers `complex` if not. `REAL-CALL-P` takes a call to be real if the function is declared real or has the `REAL-VALUED` property, if its `REAL-VALUED-TEST` property says so for these arguments, or else if every argument is real. `RISPLIT` (rectform) and `SIMP-CONJUGATE` use the same `REAL-VALUED-TEST` properties.

## 3. Bug report

No new ticket is needed: this is bug #5226, and #5863 is a duplicate of it. Neither shows the special-function cases, so the text below could go to #5863 as a comment.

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

(The transcript lines in the body are from the executed run above, renumbered for the report. `display2d` was false.)

## 4. Code patching instructions

The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `src/compar.lisp`: in SIGN-ANY, answer complex for a call not known to be real

**Replace** this block, at the end of `(defun sign-any (x)`:

```lisp
	 (dcompare x 0)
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
	 (dcompare x 0)
	 (cond ((and *complexsign*
		     (member sign '($pnz $pn))
		     (not (atom x))
		     (not (real-call-p x)))
		;; The facts leave open whether the call is real, and nothing
		;; shows that it is.
		(setq sign '$complex minus nil evens nil odds nil))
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
```

### 4.2 `src/compar.lisp`: add REAL-CALL-P, its helpers and the REAL-VALUED-TEST table

**Insert** this block, followed by a blank line, **before** this line:

```lisp
(defun sign-mtimes (x)
```

```lisp
;; The sign of E in Complex Mode, which tells whether E is real.
(defun complex-mode-sign (e)
  (let ((*complexsign* t))
    (sign* e)))

;; Whether the argument A of a function call is real as far as Complex Mode
;; can tell. An atom that has no sign, such as a string, and und and ind are
;; left to the function.
(defun real-arg-p (a)
  (or (and (atom a) (not (symbolp a)) (not (numberp a)))
      (member a '($und $ind))
      (not (member (complex-mode-sign a) '($complex $imaginary)))))

(defun pos-arg-p (a)
  (eq (complex-mode-sign a) '$pos))

(defun nonneg-arg-p (a)
  (member (complex-mode-sign a) '($pos $pz $zero)))

(defun pos-integer-arg-p (a)
  (and (maxima-integerp a) (pos-arg-p a)))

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
          (t (every #'real-arg-p
                    (if subfunp
                        (append (subfunsubs x) (subfunargs x))
                        (cdr x)))))))

;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, else NIL. It says
;; nothing about the sign. REAL-CALL-P reads it, and so do RISPLIT and
;; SIMP-CONJUGATE.
;; A function whose real domain has no simple test is declared complex
;; instead, among the kind declarations at the end of this file.
(defun real-if-last-arg-pos (e)
  (pos-arg-p (car (last e))))

(defun real-bessel-j-or-i (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n)
         (or (nonneg-arg-p z)
             (and (maxima-integerp n) (real-arg-p z))))))

(defun real-bessel-y-or-k (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n) (pos-arg-p z))))

(defun real-gamma-incomplete (e)
  (destructuring-bind (a &rest zs) (cdr e)
    (and (real-arg-p a)
         (every #'real-arg-p zs)
         (or (pos-integer-arg-p a) (every #'pos-arg-p zs)))))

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
   (list '%expintegral_e1 'real-if-last-arg-pos)
   (list '%expintegral_e
         #'(lambda (e) (and (real-arg-p (cadr e)) (pos-arg-p (caddr e)))))
   (list '%expintegral_li 'real-if-last-arg-pos)
   (list '%expintegral_ci 'real-if-last-arg-pos)
   (list '%expintegral_chi 'real-if-last-arg-pos)
   (list '%log_gamma 'real-if-last-arg-pos)
   (list '%plog 'real-if-last-arg-pos)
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
   (list '%carlson_rc
         #'(lambda (e) (and (nonneg-arg-p (cadr e)) (pos-arg-p (caddr e)))))
   (list '%carlson_rf #'(lambda (e) (every #'nonneg-arg-p (cdr e))))
   (list '%carlson_rd
         #'(lambda (e) (and (nonneg-arg-p (cadr e))
                            (nonneg-arg-p (caddr e))
                            (pos-arg-p (cadddr e)))))
   (list '%carlson_rj
         #'(lambda (e) (and (every #'nonneg-arg-p (butlast (cdr e)))
                            (pos-arg-p (car (last e))))))))
```

### 4.3 `src/compar.lisp`: declare functions without a simple real domain complex

**Insert** this block **after** this line, in the kind declarations near the end of the file:

```lisp
	  (kind %lambert_w $complex)
```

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

### 4.4 `src/conjugate.lisp`: a call real for its arguments is its own conjugate

**Insert** this block, with a blank line before it, **after** this line in `SIMP-CONJUGATE`:

```lisp
	((and (symbolp (mop e)) (get (mop e) 'real-valued)) e)
```

```lisp
	((let ((test (safe-get (mop e) 'real-valued-test)))
	   (and test (funcall test e)))
	 ;; A function that is real for these arguments, as csign finds.
	 e)
```

### 4.5 `src/rpart.lisp`: the same in RISPLIT

**Insert** this block **after** this block in `RISPLIT`:

```lisp
           ;; under its name, as csign takes it.
           (cons l 0))
```

```lisp
          ((let ((test (safe-get (mop l) 'real-valued-test)))
             (and test (funcall test l)))
           ;; A function that is real for these arguments, as csign finds.
           (cons l 0))
```

### 4.6 `doc/info/Database.texi`: document it under csign

**Insert** this block **after** this line:

```
@code{declare(z,imaginary)} has been evaluated beforehand.
```

```
Likewise, a function is taken to be real-valued for real arguments
unless it is declared otherwise or known not to be: @code{csign(f(x))}
returns @code{pnz}, but @code{csign(f(%i))} and
@code{csign(log_gamma(x))} return @code{complex}.
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended before the closing block that starts with `/* Leave this at the end of the file! */`. The known failures registered for `rtest_sign` all come earlier, so their numbers stay valid.

```
/* Bug #5226: "csign(gamma(z)) is pnz for a z declared complex" */
/* Bug #5863: "csign of a function call ignores non-real arguments: csign(zeta(z)) is pnz for a complex z" */

block([z],
  local(z),
  declare(z, complex),
  map(lambda([e], member(csign(e), [complex, imaginary])),
    [zeta(z), psi[0](z), bessel_j(0, z), z!, f(z), f(%i), zeta(%i) - zeta(-%i), psi[0](%i),
     bessel_j(0, 1 + %i), airy_ai(1 + %i)]));
[true, true, true, true, true, true, true, true, true, true]$

block([x],
  local(x),
  [csign(zeta(x)), csign(psi[0](x)), csign(bessel_j(0, x)), csign(f(x)), csign(airy_ai(x))]);
[pnz, pnz, pnz, pnz, pnz]$

/* Functions that are not real for every real argument */

block([x],
  local(x),
  map(lambda([e], member(csign(e), [complex, imaginary])),
    [expintegral_e1(-1), log_gamma(-1/2), bessel_y(0, -1), bessel_k(0, -1), bessel_j(1/2, -1),
     expintegral_ci(-1), inverse_erf(2), gamma_incomplete(1/2, -1), elliptic_kc(2), hankel_1(0, 1),
     expintegral_e1(x), log_gamma(x), bessel_y(0, x)]));
[true, true, true, true, true, true, true, true, true, true, true, true, true]$

/* exp(expintegral_e1(-1)) = -exp(-expintegral_ei(1)) */
[is(csign(exp(expintegral_e1(-1))) = pos), is(abs(expintegral_e1(-1)^2) = expintegral_e1(-1)^2)];
[false, false]$

block([x, m],
  local(x, m),
  assume(x > 0, m < 1),
  [map(lambda([e], member(csign(e), [complex, imaginary])),
     [expintegral_e1(x), log_gamma(x), bessel_k(0, x), bessel_j(1/2, x), gamma_incomplete(1/2, x),
      bessel_j(2, -x), elliptic_kc(m)]),
   rectform(log_gamma(x)), rectform(struve_h(1/2, x)), rectform(elliptic_kc(m)), rectform(inverse_erf(1/2)),
   conjugate(elliptic_kc(m)), conjugate(inverse_erf(1/2))]);
[[false, false, false, false, false, false, false], log_gamma(x), struve_h(1/2, x), elliptic_kc(m),
 inverse_erf(1/2), elliptic_kc(m), inverse_erf(1/2)]$
```

**Modified**, `tests/rtest_abs.mac`, the two tests under `/* SF bug #2549: "function sqrt gives incorrect result" */` (`z` and `f` are declared complex there). The old expectations are wrong: with `f(z) = %i`, `sqrt(f(z)^2*conjugate(f(z))^2)` is `1`, but `abs(f(z))*sqrt(conjugate(f(z))^2)` is `%i`. The expression is now left alone.

Old:

```
sqrt(foo);
/* a better result would be abs('diff(z(q),q,1))^2 but at least this result is not incorrect */
abs('diff(z(q),q,1))*sqrt(conjugate('diff(z(q),q,1))^2);

sqrt(f(z)^2*conjugate(f(z))^2);
abs(f(z))*sqrt(conjugate(f(z))^2);
```

New:

```
sqrt(foo);
/* a better result would be abs('diff(z(q),q,1))^2 but at least this result is not incorrect */
sqrt(('diff(z(q),q,1))^2*conjugate('diff(z(q),q,1))^2);

sqrt(f(z)^2*conjugate(f(z))^2);
sqrt(f(z)^2*conjugate(f(z))^2);
```

**Modified**, `tests/rtest_elliptic.mac`, the test that checks `jacobi_epsilon(u, m)` at `x = 0.3 + 0.2*%i, m = 0.5 + 0.5*%i`. Its `cabs` of a difference of noun forms no longer evaluates to a number, so the test now applies `float` first. It passes on master too.

Old:

```
block([vals : [x = 0.3 + 0.2*%i, m = 0.5 + 0.5*%i], bad : []],
  for u in [elliptic_kc(m), x + 2*elliptic_kc(m), x + elliptic_kc(m),
            x - 3*elliptic_kc(m), elliptic_kc(m)/2, 3*elliptic_kc(m)/2] do
    block([d : cabs(rectform(subst(vals, jacobi_epsilon(u, m))
                             - jacobi_epsilon(subst(vals, u), subst(vals, m))))],
      if not numberp(d) or d > 1e-14 then bad : endcons([u, d], bad)),
  bad);
[];
```

New:

```
block([vals : [x = 0.3 + 0.2*%i, m = 0.5 + 0.5*%i], bad : []],
  for u in [elliptic_kc(m), x + 2*elliptic_kc(m), x + elliptic_kc(m),
            x - 3*elliptic_kc(m), elliptic_kc(m)/2, 3*elliptic_kc(m)/2] do
    block([d : cabs(float(rectform(subst(vals, jacobi_epsilon(u, m))
                             - jacobi_epsilon(subst(vals, u), subst(vals, m)))))],
      if not numberp(d) or d > 1e-14 then bad : endcons([u, d], bad)),
  bad);
[];
```

Run on a build of this state: the new block as a scratch file passed (7/7 with a `kill(all)` header and the facts check), and `rtest_sign`, `rtest_abs` and `rtest_elliptic` in full gave no unexpected errors (1,699 tests). The full suite, share tests included, failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Fix csign() of functions with non-real arguments

csign() took a function call to be real whatever its arguments were,
so csign(zeta(%i)-zeta(-%i)) and csign(psi[0](%i)) were pnz. Special
functions that are complex for some real arguments counted as real
everywhere: csign(exp(expintegral_e1(-1))) was pos, though the value
is negative, and abs(expintegral_e1(-1)^2) simplified to
expintegral_e1(-1)^2.

Now csign() calls a function call complex unless it is known to be
real. An undeclared function is still real for real arguments, so
csign(f(x)) stays pnz, while csign(f(%i)) is complex. Special functions
such as log_gamma, bessel_y, gamma_incomplete and elliptic_kc now say
for which arguments they are real, and rectform() and conjugate() use
the same information.

Two tests in rtest_abs expected a wrong simplification for a complex
argument and were corrected.

This fixes bugs #5226 and #5863.

AI-Assisted-By: Claude Opus 5.5
```
