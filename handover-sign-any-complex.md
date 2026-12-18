# Handover: complete sign answers for non-real expressions

## 1. Summary

**SIGN, SIGN-ANY and SIGN-MEXPT always return a complete sign answer, SIGN-MTIMES keeps the unknown sign of two imaginary factors, and SIGN-MABS asks about abs() itself for a non-real argument.**

In complex mode, these places set only SIGN and left MINUS, ODDS and EVENS from an earlier computation. SIGN-MEXPT also kept the base's ODDS, in both modes, for a power of unknown parity such as `x^n`. This gave wrong results: `csign((-1)^k*x^2)` was `pz`, `abs((-1)^k*x^2)` was `(-1)^k*x^2`, `is((a+b)^n*(-a-b) <= 0)` was `true`, and `asksign(x^n)` asked about `x` and returned its sign. SIGN-MTIMES dropped a pair of imaginary factors from the product's description, so `csign(%i*j*x^2)` with imaginary `j` was `pz` and `abs(%i*j*x^2)` stayed `%i*j*x^2`. Separately, asksign() asked `Is 1 zero or nonzero?` for abs() of a complex expression, because SIGN-MABS copied ODDS and EVENS, which are empty for a non-real result.

## 2. Reproducer/Demo

**Old** (master, executed):

```
(%i1) declare(k,integer,z,complex,w,imaginary)
(%i2) csign((-1)^k*abs(z)^2)
(%o2)                                 pz
(%i3) abs((-1)^k*x^2)
                                        k  2
(%o3)                              (- 1)  x
(%i4) csign((a+b)^k*(-a-b))
(%o4)                                 nz
(%i5) asksign(abs(z+1))
Is 1 zero or nonzero?
(%o5)                                 pos
(%i6) asksign(x*abs(z+1))
Is x positive, negative or zero?
(%o6)                                 pos
(%i7) asksign(abs(tan(w)))
Is 1 zero or nonzero?
(%o7)                                zero
```

The answers were `nonzero`, `pos` and `zero`. `(-1)^k` is `1` or `-1`, so `%o2` to `%o4` are wrong: for odd `k` the first is negative, `abs()` of the second is `x^2`, and for `k = 0` the third is `-a-b`. In `%i6` the answer `pos` makes asksign() return `pos`, although `x*abs(z+1)` is zero for `z = -1`.

Real mode (master, executed, answer `neg`):

```
(%i1) declare(n,integer)
(%i2) sign((a+b)^n*(-a-b))
(%o2)                                 nz
(%i3) is((a+b)^n*(-a-b) <= 0)
(%o3)                                true
(%i4) asksign(x^n)
Is x positive, negative or zero?
(%o4)                                 neg
```

All three are wrong: for `n = 0` the product is `-a-b`, and for even `n`, `x^n` is not negative.

**New** (this patch, executed, same answers):

```
(%i1) declare(k,integer,z,complex,w,imaginary)
(%i2) csign((-1)^k*abs(z)^2)
(%o2)                                 pnz
(%i3) abs((-1)^k*x^2)
                                       2
(%o3)                                 x
(%i4) csign((a+b)^k*(-a-b))
(%o4)                                 pnz
(%i5) asksign(abs(z+1))
Is abs(z + 1) zero or nonzero?
(%o5)                                 pos
(%i6) asksign(x*abs(z+1))
               2
Is x abs(z + 1)  positive, negative or zero?
(%o6)                                 pos
(%i7) asksign(abs(tan(w)))
Is abs(tan(w)) zero or nonzero?
(%o7)                                zero
```

```
(%i1) declare(n,integer)
(%i2) sign((a+b)^n*(-a-b))
(%o2)                                 pnz
(%i3) is((a+b)^n*(-a-b) <= 0)
(%o3)                               unknown
(%i4) asksign(x^n)
    n
Is x  positive, negative or zero?
(%o4)                                 neg
```

Imaginary factors (master, executed, then this patch):

```
(%i1) display2d:false
(%i2) declare(j,imaginary)
(%i3) u:%i*j*abs(x+j)
(%i4) v:abs(u)
(%i5) [csign(u),v,subst([j = %i,x = 0],v),abs(subst([j = %i,x = 0],u))]
(%o5) [pnz,abs(j)*abs(x+j),1,1]
(%i6) [csign(%i*j*x^2),abs(%i*j*x^2),csign(%i*j)]
(%o6) [pz,%i*j*x^2,pnz]
```

```
(%o5) [pnz,abs(j)*abs(x+j),1,1]
(%o6) [pnz,abs(j)*x^2,pnz]
```

`%i*j` is real but of either sign, so `%o6` on master is wrong. Without the SIGN-MTIMES change, the SIGN-MABS change spreads that bug: `%o5` becomes `[pz,%i*j*abs(x+j),-1,1]`, an abs() that returns `-1`.

Internals:

- The sign answer is SIGN plus MINUS, ODDS and EVENS. ODDS and EVENS list the factors whose sign asksign asks about. SIGN-MTIMES reads them from each factor and pairs up equal factors, or factors that are each other's negative, into squares.
- SIGN-MEXPT, complex mode, base of unknown sign, integer exponent of unknown parity: the result is `pnz`, but ODDS still held the base from the base's own sign. For `(-1)^k*x^2` the base is `-1`, so ODDS was empty, and SIGN-MTIMES took the product as `x^2` times a known sign, giving `pz`. For `(a+b)^k*(-a-b)` ODDS held `a+b`, which SIGN-MTIMES paired with `-a-b` into `-(a+b)^2`, giving `nz`. Now ODDS holds the power itself.
- The other complex-mode branches of SIGN-MEXPT, SIGN for `%i`, and SIGN-ANY for symbols and functions declared complex or imaginary now set all four too. Complex and imaginary results put the expression in ODDS, matching the fallback for complex calls in the pending csign series (branch `claude/ecstatic-keller-wbfzxs`). `%i` gets empty ODDS like a number. An imaginary base to an odd power keeps its MINUS and gets the base in ODDS, which is what that MINUS refers to.
- SIGN-MABS now asks about abs() itself when the argument is complex or imaginary. This change is needed: without it, the SIGN-ANY change makes asksign ask `Is w^2*(x-2) ...?` for `abs(w)*(x-2)` with imaginary `w`, which has the wrong sign. On master the stale ODDS was `abs(w)`, left by the DCOMPARE that SIGN1 runs just before.
- Fuzzing (884 random expressions with complex, imaginary and integer symbols and powers): sign(), csign(), is(), abs() and rectform() changed only for the `(-1)^k` products above, all from wrong to right. asksign questions changed from `Is 1 ...` or a question missing a factor to one about the whole abs().
- SIGN-MTIMES, complex mode: a second imaginary factor turned the running sign into `pnz`, but neither factor went into ODDS, and real factors after an unpaired imaginary one were skipped. SIGN-MTIMES-FINISH then saw only squares in the remaining factors and upgraded `pnz` to `pz`. Now an unpaired imaginary factor waits in IM, a pair goes into ODDS as one real factor of unknown sign, real factors are always counted, and a complex or imaginary product gets itself in ODDS. A fuzz of 2,300 products of real, imaginary, complex and integer symbols with abs() factors checks csign() and abs() against 4 numeric substitutions each: master fails 39, the two earlier commits of this series 37 (7 of them new, all with an abs() factor), this patch 0.
- SIGN-MEXPT, any mode: several clauses leave SIGN at the base's sign and so also its ODDS and EVENS. That describes the power only for an odd power or a rational power, which the RATNUMP clause handles. For `x^n` with `n` of unknown parity it said `x^n` has the sign of `x`, which gave the real-mode results above. After the COND, SIGN-MEXPT now checks whether ODDS and EVENS are still the base's (by EQ), and for a `pn` or `pnz` result that isn't an odd or rational power puts the power itself in ODDS.
- Fuzzing the last change on 525 random power-heavy expressions: no change in sign(), csign(), is(), abs() or rectform(). 56 asksign questions now ask about the power instead of its base, as in `Is x^n positive, negative or zero?` rather than `Is x positive, negative or zero?`. The old question gave a wrong result whenever the exponent was even. Users answering asksign questions about such powers will see this change.

## 3. Bug report

**Title:**
```
csign() and abs() wrong for (-1)^k*x^2, asksign() asks "Is 1 zero or nonzero?"
```

**Body:**
````markdown
With `declare(k, integer, z, complex, w, imaginary)`:

```
(%i2) csign((-1)^k*abs(z)^2);
(%o2) pz
(%i3) abs((-1)^k*x^2);
(%o3) (-1)^k*x^2
(%i4) csign((a+b)^k*(-a-b));
(%o4) nz
```

`(-1)^k` is `1` or `-1`, so all three are wrong: the first is negative for odd `k` and nonzero `z`, `abs()` of the second is `x^2`, and the third is `-a-b` for `k = 0`.

For `abs()` of an expression that isn't real, `asksign` asks about the wrong quantity:

```
(%i5) asksign(abs(z+1));
Is 1 zero or nonzero?
(%i6) asksign(x*abs(z+1));
Is x positive, negative or zero?
(%i7) asksign(abs(tan(w)));
Is 1 zero or nonzero?
```

In `%i6`, answering `pos` makes `asksign` return `pos`, although `x*abs(z+1)` is zero for `z = -1`. The questions should be about `abs(z+1)`, `x*abs(z+1)^2` and `abs(tan(w))`.

Powers of unknown parity have the same problem outside complex mode. With `declare(n, integer)`:

```
(%i2) sign((a+b)^n*(-a-b));
(%o2) nz
(%i3) is((a+b)^n*(-a-b) <= 0);
(%o3) true
(%i4) asksign(x^n);
Is x positive, negative or zero?
```

For `n = 0` the product is `-a-b`, which can be positive. In `%i4`, answering `neg` makes `asksign` return `neg`, which is wrong for even `n`.

A product of two imaginary factors is taken for a square. With `declare(j, imaginary)`:

```
(%i2) csign(%i*j*x^2);
(%o2) pz
(%i3) abs(%i*j*x^2);
(%o3) %i*j*x^2
```

`%i*j` is real but can be negative (`j = %i` gives `-1`), so the results should be `pnz` and `abs(j)*x^2`.
````

## 4. Code patching instructions

All hunks are in `src/compar.lisp`, in file order. The blocks use tabs where the file does.

### SIGN, `%i` in complex mode

Set the whole answer. **Replace**

```lisp
	 ;; In Complex Mode the sign of %i is $imaginary.
	 (setq sign '$imaginary))
```

with

```lisp
	 ;; In Complex Mode the sign of %i is $imaginary.
	 (setq sign '$imaginary minus nil odds nil evens nil))
```

### SIGN-ANY, declared imaginary

**Replace**

```lisp
          (if *complexsign*
            (setq sign '$imaginary)
            ;; In non-complex mode, imaginary -> error.
```

with

```lisp
          (if *complexsign*
            (setq sign '$imaginary minus nil evens nil odds (ncons x))
            ;; In non-complex mode, imaginary -> error.
```

### SIGN-ANY, declared complex

**Replace**

```lisp
          ;; A symbol or a (subscripted) function that's declared complex.
          (setq sign '$complex))
```

with

```lisp
          ;; A symbol or a (subscripted) function that's declared complex.
          (setq sign '$complex minus nil evens nil odds (ncons x)))
```

### SIGN-MTIMES, keep a pair of imaginary factors

**Replace**

```lisp
(defun sign-mtimes (x)
  (setq x (cdr x))
  (do ((s '$pos) (m) (o) (e)) ((null x) (sign-mtimes-finish s m o e))
    (sign1 (car x))
    (cond ((eq sign '$zero) (return t))
	  ((and *complexsign* (eq sign '$complex))
	   ;; Found a complex factor.  We don't return immediately
	   ;; because another factor could be zero.
	   (setq s '$complex))
	  ((and *complexsign* (eq s '$complex))) ; continue the loop
	  ((and *complexsign* (eq sign '$imaginary))
	   ;; Found an imaginary factor. Look if we have already one.
	   (cond ((eq s '$imaginary)
		  ;; imaginary*imaginary is real, but $IMAGINARY says nothing
		  ;; about the sign of the imaginary parts, so the sign of
		  ;; their product is unknown.
		  (setq s '$pnz))
		 (t (setq s sign))))
	  ((and *complexsign* (eq s '$imaginary))) ; continue the loop
```

with

```lisp
(defun sign-mtimes (x)
  ;; IM holds an imaginary factor not yet paired with another one.
  (do ((whole x) (x (cdr x)) (s '$pos) (m) (o) (e) (im))
      ((null x)
       (if (or (eq s '$complex) im)
         (setq sign (if (eq s '$complex) '$complex '$imaginary)
               minus nil evens nil odds (ncons whole))
         (sign-mtimes-finish s m o e)))
    (sign1 (car x))
    (cond ((eq sign '$zero) (return t))
	  ((and *complexsign* (eq sign '$complex))
	   ;; Found a complex factor.  We don't return immediately
	   ;; because another factor could be zero.
	   (setq s '$complex))
	  ((and *complexsign* (eq s '$complex))) ; continue the loop
	  ((and *complexsign* (eq sign '$imaginary))
	   (cond (im
		  ;; imaginary*imaginary is real, but $IMAGINARY says nothing
		  ;; about the sign of the imaginary parts, so the sign of
		  ;; their product is unknown. Keep the product in O, so that
		  ;; SIGN-MTIMES-FINISH does not take the rest for a square.
		  (setq o (cons (mul im (car x)) o) s '$pnz im nil))
		 (t (setq im (car x)))))
```

### SIGN-MEXPT, remember the base's ODDS and EVENS

**Replace**

```lisp
	 (sign-expt (sign1 expt)) (sign-base (sign1 base1))
	 (evod (evod expt))
```

with

```lisp
	 (sign-expt (sign1 expt)) (sign-base (sign1 base1))
	 (base-odds odds) (base-evens evens)
	 (evod (evod expt))
```

### SIGN-MEXPT, wrap the main COND

The check below runs after the COND and keeps its value. **Replace**

```lisp
    ;; The variable sign is now equal to sign-base. This is used below
    ;; in some places to avoid an assignment operation for sign.
    (cond ((and (eq sign-base '$zero)
```

with

```lisp
    ;; The variable sign is now equal to sign-base. This is used below
    ;; in some places to avoid an assignment operation for sign.
    (prog1
    (cond ((and (eq sign-base '$zero)
```

The COND is left at its indentation to keep the diff small.

### SIGN-MEXPT, complex base or exponent

**Replace**

```lisp
sign is complex.~%" x))
	   (setq sign '$complex))
```

with

```lisp
sign is complex.~%" x))
	   (setq sign '$complex minus nil evens nil odds (ncons x)))
```

### SIGN-MEXPT, imaginary power of a nonpositive base

**Replace**

```lisp
sign is $imaginary.~%" x))
	   (setq sign '$imaginary))
```

with

```lisp
sign is $imaginary.~%" x))
	   (setq sign '$imaginary minus nil evens nil odds (ncons x)))
```

### SIGN-MEXPT, imaginary base

Odd power: the base in ODDS, which the existing MINUS refers to. Otherwise complex. **Replace**

```lisp
	      (setq sign '$imaginary
	            minus (eq (evod ($expand (div (sub expt 1) 2))) '$odd)))
	     (t (setq sign '$complex))))
```

with

```lisp
	      ;; base^(2*k+1) = base*(base^2)^k with base^2 < 0.
	      (setq sign '$imaginary
	            minus (eq (evod ($expand (div (sub expt 1) 2))) '$odd)
	            odds (ncons base1)
	            evens nil))
	     (t (setq sign '$complex minus nil evens nil odds (ncons x)))))
```

### SIGN-MEXPT, principal branch with domain complex

**Replace**

```lisp
branch is complex.~%" x))
	   (setq sign '$complex))
```

with

```lisp
branch is complex.~%" x))
	   (setq sign '$complex minus nil evens nil odds (ncons x)))
```

### SIGN-MEXPT, base of unknown sign (the `(-1)^k` fix)

**Replace**

```lisp
	   (setq sign (if (maxima-integerp expt-num) '$pnz '$complex)))
```

with

```lisp
	   (setq sign (if (maxima-integerp expt-num) '$pnz '$complex)
		 minus nil evens nil odds (ncons x)))
```

### SIGN-MEXPT, rational exponent in complex mode

**Replace**

```lisp
			   (setq sign-base (setq sign-expt '$complex))))
```

with

```lisp
			   (setq sign-base (setq sign-expt '$complex)
				 minus nil evens nil odds (ncons x))))
```

### SIGN-MEXPT, nonpositive base in complex mode, and the check after the COND

Set the whole answer in complex mode. After the COND, describe the power itself where the base's ODDS and EVENS were left in place. **Replace**

```lisp
		 (*complexsign*
		  (setq sign '$complex))
		 ((eq sign-base '$neg)
		  (setq sign '$pn odds (ncons x) evens nil minus nil))
		 (t (setq sign '$pnz odds (ncons x) evens nil minus nil)))))))
```

with

```lisp
		 (*complexsign*
		  (setq sign '$complex minus nil evens nil odds (ncons x)))
		 ((eq sign-base '$neg)
		  (setq sign '$pn odds (ncons x) evens nil minus nil))
		 (t (setq sign '$pnz odds (ncons x) evens nil minus nil)))))
      ;; A clause that leaves SIGN at SIGN-BASE also leaves ODDS and EVENS
      ;; describing the base. Unless the power is odd, or a rational power
      ;; that the RATNUMP clause has handled, base^expt need not have the
      ;; sign of the base, so let $ASKSIGN ask about X itself.
      (when (and (eq odds base-odds)
                 (eq evens base-evens)
                 (not (eq evod '$odd))
                 (not (ratnump expt))
                 (member sign '($pn $pnz)))
        (setq minus nil evens nil odds (ncons x))))))
```

### SIGN-MABS, keep the argument's sign

**Replace**

```lisp
(defun sign-mabs (x)
  (let ((*complexsign* t))
    (sign (cadr x))
```

with

```lisp
(defun sign-mabs (x)
  (let ((*complexsign* t) arg-sign)
    (sign (cadr x))
    (setq arg-sign sign)
```

### SIGN-MABS, ask about abs() of a non-real argument

**Replace**

```lisp
	   (setq sign '$pos))
	  (t (setq sign '$pz minus nil evens (nconc odds evens) odds nil)))))
```

with

```lisp
	   (setq sign '$pos))
	  ;; A non-real argument leaves no factors in ODDS and EVENS that
	  ;; $ASKSIGN could ask about, so let it ask about abs() itself.
	  ((member arg-sign '($complex $imaginary))
	   (setq sign '$pz minus nil evens (ncons x) odds nil))
	  (t (setq sign '$pz minus nil evens (nconc odds evens) odds nil)))))
```

## 5. Proposed test cases

**New**, `tests/rtest_sign.mac`, **insert before**

```
/**************************************/
/* Leave this at the end of the file! */
```

```
/* asksign of abs() of a non-real argument asks whether abs() is zero, not
   whether 1 is, and keeps that factor in a product */

block([z, w],
  local(z, w),
  declare(z, complex, w, imaginary),
  with_answers([zero(abs(z+1)) = nonzero, zero(abs(tan(w))) = zero],
    [asksign(abs(z+1)), asksign(abs(tan(w)))]));
[pos, zero]$

block([z],
  local(z),
  declare(z, complex),
  with_answers([sign(x*abs(z+1)^2) = pos], asksign(x*abs(z+1))));
pos$

/* abs() of a declared complex or imaginary symbol */

block([z, w],
  local(z, w),
  declare(z, complex, w, imaginary),
  with_answers([zero(abs(z)) = nonzero, sign(abs(w)^2*(x-2)) = neg,
                zero(abs(w)) = zero],
    [asksign(abs(z)), asksign(abs(w)*(x-2)), asksign(abs(z)*abs(w))]));
[pos, neg, zero]$

/* csign of a power with an integer exponent of unknown parity: (-1)^k is
   1 or -1, so the products below can have either sign */

block([k, n, z],
  local(k, n, z),
  declare(k, integer, n, integer, z, complex),
  [csign((-1)^k*x^2), csign((-1)^k*abs(z)^2), csign((a+b)^n*(-a-b))]);
[pnz, pnz, pnz]$

block([k, z],
  local(k, z),
  declare(k, integer, z, complex),
  [abs((-1)^k*x^2) - x^2, abs((-1)^k*abs(z)^2) - abs(z)^2]);
[0, 0]$

/* sign of a power with an integer exponent of unknown parity, in real mode,
   and asksign asks about the power, not its base */

block([n],
  local(n),
  declare(n, integer),
  [sign((a+b)^n*(-a-b)), sign((x-1)^n*(1-x)), is((a+b)^n*(-a-b) <= 0), sign(x^(1/3))]);
[pnz, pnz, unknown, pnz]$

block([n],
  local(n),
  declare(n, integer),
  with_answers([sign(x^n) = neg], asksign(x^n)));
neg$


/* The product of two imaginary factors is real of unknown sign, so a product
   with it is no square */

block([j, k],
  local(j, k),
  declare(j, imaginary, k, imaginary),
  [csign(%i*j*x^2), abs(%i*j*x^2) - abs(j)*x^2, csign(%i*j), csign(j*k*x^2), csign(%i*j*k), csign(j^2)]);
[pnz, 0, pnz, pnz, imaginary, nz]$

block([j, u],
  local(j),
  declare(j, imaginary),
  u : %i*j*abs(x+j),
  [csign(u), abs(u) - abs(j)*abs(x+j), subst([j = %i, x = 0], abs(u))]);
[pnz, 0, 1]$
```

All tests but the third fail on master. The third passes on master and guards the asksign questions that the SIGN-ANY change alone would break.

Results: `rtest_sign` 840/840 (5 expected errors). Full suite with share tests: same as the baseline on master, the only failure is `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Fix wrong sign results for powers and abs()

csign((-1)^k*x^2) with integer k gave pz, and abs() of it returned it
unchanged, although (-1)^k can be -1. sign((a+b)^n*(-a-b)) gave nz and
is((a+b)^n*(-a-b) <= 0) gave true, although the product is -a-b for
n = 0. asksign(x^n) asked about x and returned its sign, which is
wrong for even n. A power whose sign doesn't follow from its base now
gets its own answer, and so do complex and imaginary values in
csign(), instead of reusing part of an older one.

For abs() of an expression that isn't real, asksign() also asked about
the wrong thing: "Is 1 zero or nonzero?" for abs(z+1) with complex z,
and "Is x positive, negative or zero?" for x*abs(z+1), where the
answer pos gave pos although the product vanishes at z = -1. Now it
asks about abs(z+1) and x*abs(z+1)^2.

The product of two imaginary factors was taken for a square, so
csign(%i*j*x^2) with imaginary j gave pz, and abs() of it returned it
unchanged. Now that product counts as real of unknown sign.

AI-Assisted-By: Claude Opus 5.5
```
