# Handover 4 of 5: max() and min() are real wherever they are defined

## 1. Summary

**csign(), rectform(), imagpart() and conjugate() all take max() and min() to be real wherever they are defined.**

`max` and `min` are defined only for real arguments. csign() takes their sign from the signs of the arguments, so `csign(max(z, 1))` is `pos` even for a `z` declared complex. This is kept: csign cannot return a noun form, and `max(z, 1)` is positive wherever it is defined. But a non-real argument leaked into the answer, so `csign(min(1, z))` was `complex` and `csign(min(1, %i))` `imaginary`. rectform gave realpart and imagpart noun forms for `max(z, 1)`, conjugate gave `max(1, conjugate(z))`, which is not defined for a non-real `z`, and `imagpart(min(1, %i))` was `-%i*min(1, %i)`. Now `max` and `min` have the `REAL-VALUED` property, which rectform, conjugate and `REAL-CALL-P` read, and `SIGN-MINMAX` takes the sign of a non-real argument to be `pnz`, since it tells nothing about the sign of the call.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order, after the SIGN-ANY handover (`handover-sign-any-complex.md`, on branch `claude/sign-any-complex-1797620996`), which applies to master as of `ec96b05`. Handover 1 applies on top of it, and each later one on top of the one before. Apply this one on top of handover 3.

## 2. Reproducer/Demo

**Old** (with handovers 1 to 3 applied, executed on a build of that state, the same as on the SIGN-ANY base):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(max(z,1))
(%o3) pos
(%i4) rectform(max(z,1))
(%o4) 'realpart(max(1,z))+%i*'imagpart(max(1,z))
(%i5) imagpart(min(z,-1))
(%o5) 'imagpart(min(-1,z))
(%i6) conjugate(max(z,1))
(%o6) max(1,conjugate(z))
(%i7) csign(min(1,z))
(%o7) complex
(%i8) csign(min(1,%i))
(%o8) imaginary
(%i9) imagpart(min(1,%i))
(%o9) -%i*min(1,%i)
(%i10) csign(max(x,%i))
(%o10) pnz
```

**New** (with this patch, executed on a build of exactly this state):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(max(z,1))
(%o3) pos
(%i4) rectform(max(z,1))
(%o4) max(1,z)
(%i5) imagpart(min(z,-1))
(%o5) 0
(%i6) conjugate(max(z,1))
(%o6) max(1,z)
(%i7) csign(min(1,z))
(%o7) pnz
(%i8) csign(min(1,%i))
(%o8) pnz
(%i9) imagpart(min(1,%i))
(%o9) 0
(%i10) csign(max(x,%i))
(%o10) pnz
```

## 3. Bug report

No existing ticket found for rectform or conjugate. Bug #5863 lists `csign(max(x, %i))` among its cases and asks for `complex`. This handover takes the other view, and `csign(max(x, %i))` stays `pnz`, so a comment on #5863 should say that its `max` case is left as it is.

**Title:**

```
csign, rectform and conjugate disagree on whether max and min are real: imagpart(min(1, %i)) = -%i*min(1, %i)
```

**Body:**

````markdown
`max` and `min` are defined only for real arguments, and `csign` takes `max(z, 1)` to be real, but not `min(1, z)`, and `rectform`, `imagpart` and `conjugate` take neither to be real:

```
(%i1) declare(z, complex)$
(%i2) csign(max(z, 1));
(%o2) pos
(%i3) rectform(max(z, 1));
(%o3) 'realpart(max(1,z))+%i*'imagpart(max(1,z))
(%i4) imagpart(min(z, -1));
(%o4) 'imagpart(min(-1,z))
(%i5) conjugate(max(z, 1));
(%o5) max(1,conjugate(z))
(%i6) csign(min(1, z));
(%o6) complex
(%i7) csign(min(1, %i));
(%o7) imaginary
(%i8) imagpart(min(1, %i));
(%o8) -%i*min(1,%i)
```

Where `max(z, 1)` is defined it is real, so `rectform` and `conjugate` should return it unchanged and `imagpart` should return 0. `max(1, conjugate(z))` is not defined for a non-real `z` at all, and an imaginary part cannot have `%i` as a factor. csign cannot return a noun form, so for `min(1, z)` it should say what it says for `max(z, 1)`: real, with a sign as far as the real arguments tell.
````

(Outputs from the executed run above, `display2d` false, renumbered.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it. The Lisp blocks contain tabs. Keep them as they are.

### 4.1 `doc/info/MathFunctions.texi.m4`, in `@deffn {Function} rectform (@var{expr})`

**Replace** this block:

```
@code{realpart(f(%i)) + %i imagpart(f(%i))}. @mrefcomma{realpart}
@mref{imagpart} and @mref{conjugate} decide in the same way. Unlike
@mrefcomma{csign} they don't consult facts from @mref{assume} about the
call itself: after @code{assume(f(z) > 0)}, for a @var{z} declared
complex, @code{csign(f(z))} returns @code{pos}, but @code{rectform(f(z))}
returns a noun form.
```

with:

```
@code{realpart(f(%i)) + %i imagpart(f(%i))}. @code{max} and @code{min}
count as real for any arguments, since they are defined only for real
ones. @mrefcomma{realpart} @mref{imagpart} and @mref{conjugate} decide in
the same way. Unlike @mrefcomma{csign} they don't consult facts from
@mref{assume} about the call itself: after @code{assume(f(z) > 0)}, for a
@var{z} declared complex, @code{csign(f(z))} returns @code{pos}, but
@code{rectform(f(z))} returns a noun form.
```

### 4.2 `src/compar.lisp`, in or after `(defun sign-minmax (op args)`

**Replace** this block:

```lisp
	    (sminmax op sgn (sign* (car l))))
```

with:

```lisp
	    ;; max and min are defined only for real arguments, so a nonreal
	    ;; sign of an argument says nothing about the sign of the call.
	    (sminmax op sgn (let ((s (sign* (car l))))
			      (if (member s '($complex $imaginary)) '$pnz s))))
```

### 4.3 `src/conjugate.lisp`, in or after `(setf (get '$charfun 'real-valued) t)`

**Insert** the code below right after this block:

```lisp
(setf (get '$charfun 'real-valued) t)
```

Insert:

```lisp
;; max and min are defined only for real arguments.
(setf (get '$max 'real-valued) t)
(setf (get '$min 'real-valued) t)
```

## 5. Proposed test cases

**New**, in `tests/rtest_maxmin.mac`, inserted before the last test, `values;`, which checks that the file left no values behind. The known failures registered for `rtest_maxmin` (40 52 53 57 97 109) all come earlier. Fill in the bug number once filed.

```
/* max and min are real wherever they are defined, in csign, rectform and conjugate alike */
block([z],
  local(z),
  declare(z, complex),
  [csign(max(z, 1)), rectform(max(z, 1)), imagpart(min(z, -1)), conjugate(max(z, 1)),
   csign(min(1, z)), csign(min(1, %i)), csign(max(-1, %i)), imagpart(min(1, %i))]);
[pos, max(1, z), 0, max(1, z), pnz, pnz, pnz, 0]$
```

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate` and `rtest_maxmin` gave no unexpected errors (1,273 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,915 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
max(), min(): real wherever they are defined

max() and min() are defined only for real arguments, and csign() took
max(z, 1) to be real: csign(max(z, 1)) was pos even for a z declared
complex. But csign(min(1, z)) was complex and csign(min(1, %i)) was
imaginary, and rectform(), imagpart() and conjugate() took neither to
be real. rectform(max(z, 1)) was a realpart and imagpart noun form,
and conjugate(max(z, 1)) was max(1, conjugate(z)), which is not even
defined for a non-real z. Now all of them take max and min to be real
wherever they are defined. A non-real argument tells csign() nothing
about the sign, so csign(min(1, z)) is pnz, and rectform(max(z, 1))
and conjugate(max(z, 1)) are max(1, z).

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
