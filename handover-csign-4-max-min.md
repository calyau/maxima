# Handover 4 of 5: rectform() and conjugate() take max() and min() to be real

## 1. Summary

**rectform(), imagpart() and conjugate() take max() and min() to be real wherever they are defined, as csign() does.**

`max` and `min` are defined only for real arguments. csign() takes their sign from the signs of the arguments, so `csign(max(z, 1))` is `pos` even for a `z` declared complex. This is kept: csign cannot return a noun form, and `max(z, 1)` is positive wherever it is defined. But rectform gave realpart and imagpart noun forms for it, and conjugate gave `max(1, conjugate(z))`, which is not defined for a non-real `z`. Now `max` and `min` have the `REAL-VALUED` property, which rectform, conjugate and `REAL-CALL-P` read.

Landing order: handovers `handover-csign-1` to `-5` are meant to land in that order. Handover 1 applies to master as of `ec96b05`, and each later one applies on top of the one before. Apply this one on top of handover 3.

## 2. Reproducer/Demo

**Old** (with handovers 1 to 3 applied, executed on a build of that state, the same as on master):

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
```

## 3. Bug report

No existing ticket found for rectform or conjugate. Bug #5863 lists `csign(max(x, %i))` among its cases and asks for `complex`. This handover takes the other view, so a comment on #5863 should say that its `max` case is left as it is.

**Title:**

```
rectform(max(z, 1)) and conjugate(max(z, 1)) disagree with csign(max(z, 1)) = pos
```

**Body:**

````markdown
`max` and `min` are defined only for real arguments, and `csign` takes them to be real, but `rectform`, `imagpart` and `conjugate` do not:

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
```

Where `max(z, 1)` is defined it is real, so `rectform` and `conjugate` should return it unchanged and `imagpart` should return 0. `max(1, conjugate(z))` is not defined for a non-real `z` at all.
````

(Outputs from the executed run above, `display2d` false, renumbered.)

## 4. Code patching instructions

Apply the edits in order. Each anchor is unique in the file as it stands after the edits before it.

### 4.1 `doc/info/MathFunctions.texi.m4`, in `@deffn {Function} rectform (@var{expr})`

**Replace** this block:

```
@mrefcomma{realpart} @mref{imagpart} and @mref{conjugate} decide in the
same way.
```

with:

```
@code{max} and @code{min} count as real for any arguments, since they are
defined only for real ones. @mrefcomma{realpart} @mref{imagpart} and
@mref{conjugate} decide in the same way.
```

### 4.2 `src/conjugate.lisp`, in or after `(setf (get '$charfun 'real-valued) t)`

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
  [csign(max(z, 1)), rectform(max(z, 1)), imagpart(min(z, -1)), conjugate(max(z, 1))]);
[pos, max(1, z), 0, max(1, z)]$
```

Run on a build of exactly this state: `rtest_sign`, `rtestconjugate` and `rtest_maxmin` gave no unexpected errors (1,259 tests). The full suite, share tests included, on a build of the final state (all five handovers) gave 22,901 tests and failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too.

## 6. Proposed Git commit message

```
rectform(), conjugate(): max and min are real

max() and min() are defined only for real arguments, and csign() takes
them to be real: csign(max(z, 1)) is pos even for a z declared complex.
rectform(), imagpart() and conjugate() did not agree.
rectform(max(z, 1)) was 'realpart(max(1, z))+%i*'imagpart(max(1, z)),
and conjugate(max(z, 1)) was max(1, conjugate(z)), which is not even
defined for a non-real z. Now they also take max and min to be real
wherever they are defined, so rectform(max(z, 1)) and
conjugate(max(z, 1)) are max(1, z).

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
