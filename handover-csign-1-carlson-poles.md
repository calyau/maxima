# Handover 1 of 5: Carlson integrals at a pole

## 1. Summary

**At a pole, `carlson_rc`, `carlson_rd`, `carlson_rf` and `carlson_rj` signal an error instead of hanging or failing with a Lisp error.**

`bfloat(carlson_rc(1, 0))` never returned, `float(carlson_rf(0, 0, 2))` failed with a Lisp arithmetic error, and `csign(carlson_rf(0, 0, 2))` hung, since csign evaluates a constant numerically. Each Carlson simplifier now checks for its poles before it evaluates numerically: `carlson_rc(x, y)` at `y = 0`, `carlson_rd(x, y, z)` at `z = 0` or `x = y = 0`, `carlson_rf(x, y, z)` where two arguments are 0, and `carlson_rj(x, y, z, p)` at `p = 0` or where two of `x`, `y`, `z` are 0. At each of these the integral diverges.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`, on branch `claude/sign-any-complex-1797620996`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. This one comes first because the csign changes of handover 2 take the sign of arguments such as `carlson_rf(0, 0, 2)`, and one of its tests would hang without this fix.

## 2. Reproducer/Demo

**Old** (master `ec96b05` with the SIGN-ANY handover applied, executed on a build of that state, the same as on master):

```
(%i1) display2d:false
(%i2) float(carlson_rf(0,0,2))
Maxima encountered a Lisp error:
 arithmetic error FLOATING-POINT-INVALID-OPERATION signalled
Operation was (/ 0.0 0.0).
Automatically continuing.
To enable the Lisp debugger set *debugger-hook* to nil.
(%i3) float(carlson_rc(1,0))
Maxima encountered a Lisp error:
 arithmetic error FLOATING-POINT-INVALID-OPERATION signalled
Operation was (/ -0.0 0.0).
Automatically continuing.
To enable the Lisp debugger set *debugger-hook* to nil.
(%i4) bfloat(carlson_rc(1,0))
```

`%i4` did not return.

**New** (with this patch, executed on a build of exactly this state):

```
(%i1) display2d:false
(%i2) float(carlson_rf(0,0,2))
carlson_rf: carlson_rf(0.0, 0.0, 2.0) is undefined.
 -- an error. To debug this try: debugmode(true);
(%i3) float(carlson_rc(1,0))
carlson_rc: carlson_rc(1.0, 0.0) is undefined.
 -- an error. To debug this try: debugmode(true);
(%i4) bfloat(carlson_rc(1,0))
carlson_rc: carlson_rc(1.0b0, 0.0b0) is undefined.
 -- an error. To debug this try: debugmode(true);
```

Internals: the `calc` function inside each of the four `def-simplifier` forms is what both `float` and `bfloat` reach. It now calls `merror` at a pole before the numerical algorithm starts.

## 3. Bug report

No existing ticket found. #5329 (with its duplicate #5088) is about `carlson_rd(1/2, 0, 1)`, which is finite but signals `elliptic_kc(1) is undefined`. That is a different bug, and this patch does not touch it.

**Title:**

```
bfloat(carlson_rc(1, 0)) never returns, float(carlson_rf(0, 0, 2)) fails with a Lisp error
```

**Body:**

````markdown
At a pole, the Carlson integrals either fail with a Lisp error or never return:

```
(%i1) display2d:false
(%i2) float(carlson_rf(0,0,2))
Maxima encountered a Lisp error:
 arithmetic error FLOATING-POINT-INVALID-OPERATION signalled
Operation was (/ 0.0 0.0).
Automatically continuing.
To enable the Lisp debugger set *debugger-hook* to nil.
(%i3) float(carlson_rc(1,0))
Maxima encountered a Lisp error:
 arithmetic error FLOATING-POINT-INVALID-OPERATION signalled
Operation was (/ -0.0 0.0).
Automatically continuing.
To enable the Lisp debugger set *debugger-hook* to nil.
(%i4) bfloat(carlson_rc(1,0))
<no answer, killed after 60 seconds>
```

`bfloat` also hangs for `carlson_rd(0, 0, 2)`, `carlson_rf(0, 0, 2)`, `carlson_rj(1, 2, 3, 0)` and `carlson_rj(0, 0, 2, 1)`, and so does `csign(carlson_rf(0, 0, 2))`, which evaluates the constant numerically. `bfloat(carlson_rd(1, 2, 0))` fails with `pquotient: attempted quotient by zero.` At each of these points the integral diverges, so an error saying that the value is undefined would be the right answer.
````

(The transcript is the executed run above.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it. The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `src/ellipt.lisp`, in or after `(def-simplifier carlson_rc (x y)`

**Insert** the code below right after this block:

```lisp
    (flet ((calc (x y)
```

Insert:

```lisp
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (zerop1 y)
	       (merror
		(intl:gettext "carlson_rc: carlson_rc(~:M, ~:M) is undefined.")
		x y))
```

### 4.2 `src/ellipt.lisp`, in or after `(def-simplifier carlson_rd (x y z)`

**Insert** the code below right after this block:

```lisp
(def-simplifier carlson_rd (x y z)
  (let (args)
    (flet ((calc (x y z)
```

Insert:

```lisp
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (or (zerop1 z) (and (zerop1 x) (zerop1 y)))
	       (merror
		(intl:gettext "carlson_rd: carlson_rd(~:M, ~:M, ~:M) is undefined.")
		x y z))
```

### 4.3 `src/ellipt.lisp`, in or after `(def-simplifier carlson_rf (x y z)`

**Insert** the code below right after this block:

```lisp
(def-simplifier carlson_rf (x y z)
  (let (args)
    (flet ((calc (x y z)
```

Insert:

```lisp
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (<= 2 (count-if #'zerop1 (list x y z)))
	       (merror
		(intl:gettext "carlson_rf: carlson_rf(~:M, ~:M, ~:M) is undefined.")
		x y z))
```

### 4.4 `src/ellipt.lisp`, in or after `(def-simplifier carlson_rj (x y z p)`

**Insert** the code below right after this block:

```lisp
    (flet ((calc (x y z p)
```

Insert:

```lisp
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (or (zerop1 p) (<= 2 (count-if #'zerop1 (list x y z))))
	       (merror
		(intl:gettext "carlson_rj: carlson_rj(~:M, ~:M, ~:M, ~:M) is undefined.")
		x y z p))
```

## 5. Proposed test cases

**New**, appended at the end of `tests/rtest_elliptic.mac`. The known failures registered for it, under `#+allegro`, `#+clisp` and `#+gcl`, all come earlier.

```
/* At a pole the Carlson functions signal an error instead of hanging */
[errcatch(float(carlson_rc(1, 0))), errcatch(bfloat(carlson_rc(1, 0))),
 errcatch(bfloat(carlson_rd(1, 2, 0))), errcatch(bfloat(carlson_rd(0, 0, 2))),
 errcatch(bfloat(carlson_rf(0, 0, 2))), errcatch(bfloat(carlson_rj(1, 2, 3, 0))),
 errcatch(bfloat(carlson_rj(0, 0, 2, 1))), errcatch(csign(carlson_rf(0, 0, 2)))];
[[], [], [], [], [], [], [], []]$
```

Run on a build of exactly this state: `rtest_elliptic` passed 684 of 684, and the new test fails on master (it hangs). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,915 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
Carlson integrals: signal an error at a pole

bfloat() of carlson_rc, carlson_rd, carlson_rf or carlson_rj at a pole,
such as carlson_rf(0, 0, 2) or carlson_rc(1, 0), never returned, and
float() could fail with a Lisp arithmetic error. csign() hung as well,
since it evaluates a constant numerically. These now signal an error
saying that the value is undefined.

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
