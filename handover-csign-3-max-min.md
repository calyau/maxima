# Handover 3 of 4: csign() of max() and min() with non-real arguments

## 1. Summary

**csign() returns complex for max() and min() of a non-real argument.**

`csign(max(z, 1))` was `pos` for a `z` declared complex, because the sign of `max` came from the signs of its arguments as if they were real. `max` and `min` make sense only for real arguments, and rectform already did not take `max(z, 1)` to be real. `complex` is the one answer that claims nothing: `csign(z)` itself is `complex` for such a `z`, though `z` may be real.

Landing order: apply on top of handover 2.

## 2. Reproducer/Demo

**Old** (after handover 2, executed on a build of exactly that state, same as master):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(max(z,1))
(%o3) pos
(%i4) rectform(max(z,1))
(%o4) 'realpart(max(1,z))+%i*'imagpart(max(1,z))
(%i5) abs(max(z,1))
(%o5) max(1,z)
(%i6) csign(max(1,%i))
(%o6) pos
(%i7) is(equal(max(1,%i),0))
(%o7) false
(%i8) csign(max(1,x))
(%o8) pos
```

**New** (with this patch, executed on the build with handovers 1 to 4. Handover 4 changes only orthopoly):

```
(%i1) display2d:false
(%i2) declare(z,complex)
(%i3) csign(max(z,1))
(%o3) complex
(%i4) rectform(max(z,1))
(%o4) 'realpart(max(1,z))+%i*'imagpart(max(1,z))
(%i5) abs(max(z,1))
(%o5) abs(max(1,z))
(%i6) csign(max(1,%i))
(%o6) complex
(%i7) is(equal(max(1,%i),0))
(%o7) unknown
(%i8) csign(max(1,x))
(%o8) pos
```

Why not an error, as for `csign(und)`: `max(z, 1)` is defined whenever `z` happens to be real, so it is not undefined, and an error would spread into `is`, `compare` and `abs`. Bug #1460's `compare(max(1,%i)-%i,0)` still gives `notcomparable`.

Internals: `SIGN-MINMAX` returns `$complex` in complex mode when some argument is not real by `REAL-ARG-P`, before its usual loop, which stops early once the sign is decided (for `max(1, z)` it never looked at `z`).

## 3. Bug report

No existing ticket found (searched the tracker for csign and max/min with complex arguments).

**Title:**
```
csign(max(z, 1)) is pos for a z declared complex
```

**Body:**
````markdown
`max` and `min` are defined only for real arguments, but `csign` gives them a sign when an argument is not real:

```
(%i1) declare(z, complex)$
(%i2) csign(max(z, 1));
(%o2) pos
(%i3) csign(max(1, %i));
(%o3) pos
```

`rectform` does not take `max(z, 1)` to be real, but `abs` simplifies on the strength of the `pos`:

```
(%i4) rectform(max(z, 1));
(%o4) 'realpart(max(1,z))+%i*'imagpart(max(1,z))
(%i5) abs(max(z, 1));
(%o5) max(1,z)
```

Since `max(z, 1)` need not be real, `csign` should return `complex`, as it does for other functions of non-real arguments.
````

(Outputs from the executed master run, `display2d` false, renumbered.)

## 4. Code patching instructions

### 4.1 `src/compar.lisp`: SIGN-MINMAX: complex for a non-real argument

**Insert** this block **after** this line:

```lisp
(defun sign-minmax (op args)
```

```lisp
  (when (and *complexsign* (notevery #'real-arg-p args))
    ;; Not real, as REAL-CALL-P finds for a function of non-real arguments.
    (return-from sign-minmax
      (setq sign '$complex minus nil odds nil evens nil)))
```

## 5. Proposed test cases

**New**, in `tests/rtest_sign.mac`, appended after the blocks of handovers 1 and 2, before the closing block that starts with `/* Leave this at the end of the file! */`. Fill in the bug number once filed.

```
/* Bug #NNNN: "csign(max(z, 1)) is pos for a z declared complex" */

block([z],
  local(z),
  declare(z, complex),
  [csign(max(z, 1)), csign(min(z, -1)), csign(max(1, %i)), csign(min(%i, x)), csign(max(1, x)), csign(min(-1, x)),
   csign(max(x, y)), sign(max(1, %i)), is(abs(max(z, 1)) = max(z, 1))]);
[complex, complex, complex, complex, pos, neg, pnz, pos, false]$
```

**Modified**, `tests/rtest_maxmin.mac`: bug #1460 was a heap exhaustion, and the `false` only recorded what came out once that was fixed. `max(1, %i)` has no value, so `unknown` is the honest answer.

Old:

```
/* #1460 compare(max(1,%i)-%i,0) / FIX */
compare(max(1,%i)-%i,0);
notcomparable$

 is(equal(max(1,%i),0));
 false$
```

New:

```
/* #1460 compare(max(1,%i)-%i,0) / FIX */
compare(max(1,%i)-%i,0);
notcomparable$

 is(equal(max(1,%i),0));
 unknown$
```

Run on the build with handovers 1 to 4: the new block as a scratch file passed (with a `kill(all)` header and the facts check), and the full suite, share tests included, failed only `share/stringproc/rtestprintf.mac` problem 38, which fails on master too. `rtest_sign` and `rtest_maxmin` passed in it.

## 6. Proposed Git commit message

```
Fix csign() of max() and min() of complex values

csign(max(z, 1)) was pos for a z declared complex, and so was
csign(max(1, %i)). max() and min() make sense only for real arguments,
and rectform() already left max(z, 1) alone, but csign() took the sign
of max() from the signs of its arguments as if they were real. Now
csign() returns complex there, as it does for any other function of
non-real arguments.

As a consequence, is(equal(max(1, %i), 0)) is now unknown rather than
false. The test for bug #1460, which was about a crash, had recorded
the false.

This fixes bug #NNNN.

AI-Assisted-By: Claude Opus 5.5
```
