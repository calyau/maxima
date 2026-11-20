# Handover: limit() stuck in L'Hospital's rule on reciprocals

## 1. Summary

**Fix limit() taking minutes or running out of memory on some 0/0 forms, a regression from commit 33addba0f.**

L'Hospital's rule in `limit()` sometimes differentiates the reciprocals of numerator and denominator. For most quotients that only squares the quotient, and since 33addba0f nothing ended that recursion early any more. `LHOSPITAL` now recognizes a reciprocal that has only been squared and gives up, so that the Gruntz algorithm finds the limit as it did in 5.49.0.

## 2. Reproducer/Demo

All runs: SBCL 2.2.9, same machine. "master" is 8c68d35, unmodified, built in a separate worktree. "5.49.0" is the release tag, also built in a worktree. "patched" is master with the patch of section 4.

### Old behavior (master, executed)

```
(%i1) display2d:false$
(%i2) showtime:true$
(%i3) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 70.0324 seconds (70.5280 elapsed) using 65010.278 MB.
(%o3) 0
(%i4) limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)),x,0);
Evaluation took 39.8529 seconds (40.0960 elapsed) using 7199.398 MB.
(%o4) 24
(%i5) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0);
```

The last one was stopped after 25 minutes without a result. `limit((cosh(sinh(x))-(1+sinh(x)^2/2))/x^3+(sinh(sin(2*x))-sin(2*x))/x^3,x,0)` ends after 18 s with "Heap exhausted, game over".

### 5.49.0 for comparison (executed)

```
(%i3) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0);
Evaluation took 1.3132 seconds (1.3480 elapsed) using 583.012 MB.
(%o3) (4*%e)/(4*%e+1)
(%i4) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 0.0572 seconds (0.0560 elapsed) using 22.730 MB.
(%o4) 0
(%i5) limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)),x,0);
Evaluation took 100.2230 seconds (101.0200 elapsed) using 84079.250 MB.
(%o5) 24
```

### New behavior (patched, executed)

```
(%i1) display2d:false$
(%i2) showtime:true$
(%i3) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 0.0174 seconds (0.0160 elapsed) using 8.466 MB.
(%o3) 0
(%i4) limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)),x,0);
Evaluation took 0.0238 seconds (0.0240 elapsed) using 13.305 MB.
(%o4) 24
(%i5) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0);
Evaluation took 0.9156 seconds (0.9360 elapsed) using 337.715 MB.
(%o5) (4*%e)/(4*%e+1)
(%i6) limit((cosh(sinh(x))-(1+sinh(x)^2/2))/x^3+(sinh(sin(2*x))-sin(2*x))/x^3,x,0);
Evaluation took 0.0644 seconds (0.0640 elapsed) using 42.882 MB.
(%o6) 4/3
(%i7) exptdispflag:false$
(%i8) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 0.0133 seconds (0.0160 elapsed) using 8.498 MB.
(%o8) 0
```

### Root cause (found by tracing `LHOSPITAL`, `LHOP-NUMDEN`, `REMOVE-SINGULARITIES` and `LIMIT-NUMDEN`)

`LHOSPITAL` does not always differentiate the numerator n and the denominator d. `LHOP-NUMDEN` may turn n/d into (1/d)/(1/n), here because `%E-RIGHT-PLACEP` does not like where an exponential sits, and `TRY-LHOSPITAL-QUIT` tries the reciprocals when the first attempt has failed. The quotient of the derivatives is then

    (1/d)'/(1/n)' = (n/d)^2 * d'/n'

which is the original quotient squared, times another 0/0 form. That is progress only when n' or d' cancels a square, as for an exponential against a power, which is what the reciprocal form is meant for. Otherwise every further step squares again. `lhospitallim` allows five nested steps, and at each of them the expression is about five times larger:

- `limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0)`: `LHOP-NUMDEN` swaps at every step. Sizes (`CONSSIZE`) of the quotient of the derivatives: 387, 1,527, 7,328, 25,927, 75,782. The gcd inside `SRATSIMP`, called by `LIMIT-NUMDEN`, then takes 35 s on the last one, for each of the two sides.
- `limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0)` becomes x^4/D. The first attempt (not swapped) fails after five steps and 0.5 s, in 5.49.0 as well. The second attempt, on (1/D)/(1/x^4), is where master is stuck: the quotient contains D^2, three steps later it has 18,848 conses, and `FACTOR`, called by `NUMDEN*` in `LIMIT1`, does not come back.

Why 5.49.0 was fast: `REMOVE-SINGULARITIES` takes the limit of each numerator factor over each denominator factor to find pairs it can pull out. With the typo it did not skip pairs whose denominator factor involves `%e`. In a reciprocal step such a pair is the original problem with its numerator squared, N^2/x^4 when the limit of N/x^3 is wanted. That limit recursed into `LHOSPITAL` at once, on small expressions, until `lhospitallim` was exceeded, which aborts the whole attempt. After 0.02 s `limit()` went on to the Gruntz algorithm, which finds these limits. So the typo ended a hopeless attempt early, by accident. 33addba0f made the check do what it says, the pair is skipped, the squared quotient goes on to `LIMIT-NUMDEN`, which expands it, and the recursion runs to the end. Loading `REMOVE-SINGULARITIES` with the typo back into master confirms it: the first two limits above then take 0.06 s and 1.5 s.

Skipping pairs with `%e` in the denominator is not the problem. Such a pair limit is at best the kind of problem that is being solved (x^-(k+1) against e^(1/x) for x^-k/e^(1/x)) and at worst the same problem squared, and the only thing 5.49.0 gained from computing it was the abort. What was missing is a check that a reciprocal step got anywhere. `LIMIT1` has a progress check, but it only recognizes a quotient that comes back unchanged up to a constant, and after `LIMIT-NUMDEN` has expanded the square it does not even see the square.

The fix: after differentiating, `LHOSPITAL` tests whether a reciprocal was only squared (`LHOSPITAL-SQUARED-P`). The derivative of 1/U is -U'/U^2. When U' cancels part of U^2, as for an exponential, the step can be progress. When U^2 is still there, the numerator (or denominator) of the new quotient contains the square of the old one. The new quotient is then the old problem squared, times a factor, and no easier. In that case `LHOSPITAL` sets `LHP?` to `T`, and `LIMIT1` then gives up (throws to `'LHOSPITAL`) instead of going on to `LIMIT2` with the new quotient, the same way it already gives up when the quotient comes back unchanged. A limit that `LIMIT1` finds by substitution is still accepted. Details that matter:

- The test has no sizes or thresholds. It looks for explicit factors only: `$XTHRU` puts the quotient over a common denominator without expanding anything, and dividing by the square with the simplifier shows whether the square is there. There is no `SRATSIMP` and no gcd in it.
- `$NUM` and `$DENOM` follow the display flags `exptdispflag`, `pfeformat` and `%edispflag`. The test therefore runs inside `WITH-DEFAULT-QUOTIENT-DISPFLAGS` and splits with `NUM-DENOM-SPLIT`, as eee6ee4 (bug #5261) does elsewhere in the core. Without that, `exptdispflag:false` hides every denominator from the test and the limits hang again, where 5.49.0 answers at once. The third new test checks this.
- `$XTHRU` follows `RSN*`, which makes it call `$RATSIMP` on a numerator. Only `defint.lisp` binds it, around its own call of `$XTHRU`. In the whole test suite the new test never ran with it set (0 of 5,959 calls), so it is not bound here.
- It is a sufficient condition. A step that squares only part of a reciprocal is not caught, and neither is anything in the ordinary rule (see the nine limits below).
- It has to be made before `LIMIT-NUMDEN` expands the quotient. Afterwards the square is no longer a factor.
- The verdict is left for `LIMIT1` rather than thrown at once, because `LHOSPITAL` is also called for quotients whose quotient of derivatives is found by substitution. Throwing at once breaks `rtest_limit` 424 and 425 and `rtest_limit_extra` 281 and 387.
- `LHP?` is now bound by `LHOSPITAL` itself. It used to be set in a binding of the caller and stayed set after `LHOSPITAL` had returned or thrown. A stale `T` would make a later `LIMIT1` throw with no `LHOSPITAL-CATCH` around it.

Things that were tried and dropped:

- The same test with `SRATSIMP`, so that it also finds a square that is not an explicit factor. Its gcd can cost far more than the step it judges (one of the limits below spent over 25 s in it, where the following `SRATSIMP` in `LIMIT-NUMDEN` takes 0.24 s), and it still missed reciprocals of products.
- Letting `%E-RIGHT-PLACEP` accept a finite limit that is not a number (%e^%i here), so that `LHOP-NUMDEN` does not swap. L'Hospital's rule then succeeds on the exponential forms and returns things like `(%e^-%i*(%i*sin(1)+cos(1)))/6` for 1/6, `infinity` for `inf`, and one wrong 0 among the limits below.
- Dropping the second attempt of `TRY-LHOSPITAL-QUIT` after the first one has run into `lhospitallim`. In the limit test files the second attempt succeeds 23 times, every time in just that situation.
- Also recognizing in `LIMIT1` a quotient that is the old one times a non-constant factor. It passes the test suite but changes nothing in the limits below, so it is not in the patch.

### Limits of this kind: 321 variants

Generated limits at x = 0: differences like `(cosh(sin(2*x))-(1+sin(2*x)^2/2))/x^4` that vanish to some order (110), `1/(1+(G*d)^2)` with G one of `cos(x)^(1/x^2)`, `(1+x)^(1/x)`, `exp(x)`, `cosh(x)^(1/x^2)`, `cos(sin(x))^(1/x^2)`, `(1+sin(x))^(1/x)`, `exp(sin(x))` (70), products and quotients of two differences (50), sums (40), `(G-c)/x^k` (30) and `G*d` (40), 321 distinct ones. Each ran in its own process with a timeout of 60 s, on the three builds. Every answer was compared with the expression evaluated with 300-digit bigfloats at x = -1e-6, -1e-8, 1e-8 and 1e-6.

| | 5.49.0 | master | patched |
|---|---:|---:|---:|
| correct | 296 | 285 | 310 |
| wrong | 2 | 0 | 1 |
| no answer within 60 s | 21 | 33 | 9 |
| "Heap exhausted, game over" | 1 | 2 | 0 |
| noun form | 1 | 1 | 1 |
| time for all 321 | 1663 s | 2344 s | 801 s |

- All 285 limits that master answers get the same answer, character for character. All 296 that 5.49.0 gets right are right.
- Of the 35 limits that master does not finish, 25 are answered correctly now. The 285 that master answers take 192 s instead of 301 s.
- **One limit goes from no answer (5.49.0 and master) to a wrong answer**: `limit(((sinh(sin(2*x))-sin(2*x))/x^3)/((cosh(sinh(x))-(1+sinh(x)^2/2+sinh(x)^4/24))/x^6),x,0)` is 960 and now returns 0 after 0.1 s. L'Hospital's rule gives up, as it should, and `GRUNTZ1` returns 0. That is a separate, older bug in `taylor()`, see below.
- The 9 limits that remain unfinished are unfinished in 5.49.0 too, and they are a different problem. All have `(1+x)^(1/x)`, `(1+sin(x))^(1/x)` or `cos(sin(x))^(1/x^2)` as a factor and fail in the ordinary rule, without reciprocals. The quotient is c*x^k/D, the derivative of D has a power of x in its denominator, and so the next quotient is c'*x^(k+1)/D' with D' about five times larger (for one of them 346, 2,186, 12,446 and 51,090 conses under x^8, x^9, x^10 and x^11, and 154,823 at the fifth step). After 50 s, seven of the nine are in `LHOP-NUMDEN`, whose test for logarithms differentiates the denominator and its reciprocal and simplifies both, only to count their logarithms. They are slow rather than endless: `limit(1/(1+((1+x)^(1/x)*((cosh(sin(2*x))-1)/x^2))^2),x,0)` returns `1/(4*%e^2+1)` after 186 s (5.49.0 does not within 15 minutes). For the limit from the right L'Hospital's rule gives up after 38 s, the Gruntz code fails, and the taylor fallback has the answer 0.01 s later. Then the same happens for the limit from the left. I found no exact test for this case. Requiring that the power of x in the numerator does not grow breaks `limit(x^2/(erf(1/x)-1),x,0,plus)` and `limit(t*(erf(t)-1),t,inf)`, where the rule gets there in spite of it.
- The 2 wrong answers of 5.49.0 (`und` for limits that exist) are right in master and patched.

The generator (Python 3, the seed fixes the list). Each line it prints is the first argument of `limit(..., x, 0)`:

```python
# Generates limit expressions (x -> 0) of the kinds the bug report shows:
# series-like differences that vanish to some order, quotients and products
# of them, and 1/(1+(G*diff)^2) with G -> finite nonzero.
import random
from fractions import Fraction as F
random.seed(20261120)
SER = {
 'exp':  [1,1,F(1,2),F(1,6),F(1,24),F(1,120),F(1,720),F(1,5040)],
 'cosh': [1,0,F(1,2),0,F(1,24),0,F(1,720),0],
 'cos':  [1,0,F(-1,2),0,F(1,24),0,F(-1,720),0],
 'sinh': [0,1,0,F(1,6),0,F(1,120),0,F(1,5040)],
 'sin':  [0,1,0,F(-1,6),0,F(1,120),0,F(-1,5040)],
}
U = ['x','sin(x)','tan(x)','(2*x)','(x/3)','sinh(x)','log(1+x)','asin(x)','sin(2*x)']
def c(q): return str(q) if q.denominator==1 else '(%d/%d)'%(q.numerator,q.denominator)
def poly(f,u,k):
    t=[]
    for i,ci in enumerate(SER[f][:k+1]):
        if ci==0: continue
        ci=F(ci)
        if i==0: t.append(c(ci))
        elif i==1: t.append(u if ci==1 else '%s*%s'%(c(ci),u))
        else: t.append('%s^%d'%(u,i) if ci==1 else '%s*%s^%d'%(c(ci),u,i))
    return '+'.join(t) or '0'
def diff(finite=None):
    f=random.choice(list(SER)); u=random.choice(U)
    k=random.randint(0,5)
    j=next(i for i in range(k+1,8) if SER[f][i]!=0)
    m = j if finite else random.randint(max(0,j-2), j+2)
    return '(%s(%s)-(%s))/x^%d'%(f,u,poly(f,u,k),m)
G=['cos(x)^(1/x^2)','(1+x)^(1/x)','exp(x)','cosh(x)^(1/x^2)','cos(sin(x))^(1/x^2)','(1+sin(x))^(1/x)','exp(sin(x))']
out=[]
for _ in range(110): out.append(diff())
for _ in range(70): out.append('1/(1+(%s*(%s))^2)'%(random.choice(G),diff(True)))
for _ in range(50): out.append('(%s)%s(%s)'%(diff(True),random.choice('*/'),diff(True)))
for _ in range(40): out.append('%s+%s'%(diff(),diff(True)))
for _ in range(30): out.append('(%s-%s)/x^%d'%(random.choice(G[:5]),random.choice(['exp(-1/2)','%e','1','exp(1/2)']),random.randint(1,2)))
for _ in range(40): out.append('%s*(%s)'%(random.choice(G),diff()))
seen=set()
for e in out:
    if e not in seen: seen.add(e); print(e)
```

The other scripts and the results are in `/tmp/claude-0/-home-user-maxima/1bb996a6-795f-5796-83a2-689e03c6a302/scratchpad/fuzz` (`exprs.txt`, `num.txt`, `check.py`, `res-*.tsv`, `chk-*.tsv`) for as long as the session lasts.

### Separate bug: taylor() returns +0, and then limit() returns 0

Not fixed here, it needs its own bug report and fix. This transcript is the same in 5.49.0, master and patched:

```
(%i1) display2d:false$
(%i2) taylor(w^2/((%e^w+%e^-w)/2-1),w,0,0);
(%o2) +0
(%i3) taylor(w^2/(cosh(w)-1),w,0,0);
(%o3) +2
(%i4) taylor(w^2/(%e^w/2+%e^-w/2-1),w,0,0);
(%o4) +2
(%i5) limit(x^6/(cosh(tanh(x))-(1+tanh(x)^2/2+tanh(x)^4/24)),x,0);
(%o5) 0
(%i6) tlimit(x^6/(cosh(tanh(x))-(1+tanh(x)^2/2+tanh(x)^4/24)),x,0);
(%o6) 720
```

The first result should be 2 and the fourth 720.

`taylor()` goes wrong for a constant times a sum of exponentials e^u + e^-u in a denominator that vanishes to a higher order than the order asked for. The Gruntz code rewrites hyperbolic functions into that form, asks for order 4 (`CALCULATE-SERIES`), and `MRV-LEADTERM` takes +0 for the series. Treating a zero series as a failure there is not a fix: it breaks `gruntz(1/x^6,x,inf)`.

With the patch a few more limits reach that code quickly, as they did in 5.49.0. Besides the one in the list above, `limit(x^6/(cosh(sinh(x))-(1+sinh(x)^2/2+sinh(x)^4/24)),x,0)` is 720, does not return in 5.49.0 and master, and now returns 0. Its analogues with x^2, x^3, x^4, x^5 and x^7 are right now (2, 6, 24, 120, 5040).

### Test suite and timing

- `run_testsuite(share_tests=true)`: 22,383 tests, 1 failure, `rtestprintf` problem 38. Unmodified master has the same single failure here (22,380 tests). `tests/depcheck.sh` passes.
- The four limit test files (`rtest_limit`, `rtest_limit_extra`, `rtest_limit_gruntz`, `rtest_limit_wester`) without the new tests, master and patched alternating, first run of each discarded, 8 runs each: master 12.27 s (sd 0.50) and 6.220 GB consed, patched 11.79 s (sd 0.33) and 6.076 GB. So it is not slower, and 2.3 % less is consed.
- 16 everyday limits that use L'Hospital's rule, among them 0*inf forms, where the new test does its work, 200 times each: master conses 813.2 MB and patched 825.6 MB, which is 1.4 kB for each of the 8,729 calls of the new test, or 1.5 %. The time it costs is below the noise of this machine, which is about 5 %: with 600 times each, means of 5 alternating runs are 5.50 s for master, 5.57 s for patched and 5.24 s for patched with the new test replaced by a no-op.
- The new tests add 1.1 s to `rtest_limit`. Nearly all of it is the limit with `cos(x)^(1/x^2)`, 0.9 s here and 1.3 s in 5.49.0.
- On a second Lisp, CLISP 2.49.93, the patched `rtest_limit` passes (471/471) and takes 66 s. The three new tests take 2.9 s, 12.8 s and 0.3 s of that, which is the usual factor between CLISP and SBCL. Ubuntu's GCL 2.6.14 could not be used: it does not compile master's `src/trigi.lisp` (gcc rejects the C that GCL generates), which has nothing to do with this patch.

## 3. Bug report

**Title:**
```
limit() takes minutes or never returns for some 0/0 forms that 5.49.0 finds at once
```

**Body:**
````markdown
Some limits that Maxima 5.47.0 to 5.49.0 find in a fraction of a second take minutes, do not return or run out of memory in 5.50.0 and in the current master:

```
(%i1) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3, x, 0);
(%i2) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2), x, 0);
(%i3) limit((cosh(sinh(x))-(1+sinh(x)^2/2))/x^3+(sinh(sin(2*x))-sin(2*x))/x^3, x, 0);
```

5.49.0 returns `0`, `(4*%e)/(4*%e+1)` and `4/3`, the first within 0.06 s. With master and SBCL 2.2.9 the first one takes 70 s and conses 65 GB, the second one does not return within 25 minutes, and the third one ends with `Heap exhausted, game over`.

This started with commit 33addba0f ("Fix typo in REMOVE-SINGULARITIES (same check twice)"). The commit is right in itself. Before it, the typo happened to end an attempt with L'Hospital's rule early, which cannot succeed for these limits, and the Gruntz algorithm then found the limit. Loading `REMOVE-SINGULARITIES` with the typo into master makes the first two fast again.
````

5.47.0 and 5.50.0 are taken from the task description. What ran here is 5.49.0 and master.

## 4. Code patching instructions

All in `src/limit.lisp`, top of file downward.

### 4.1 `LIMIT1`: give up when `LHOSPITAL` says it made no progress

**Replace** this block

```lisp
               ((and lhprogress?
                   (/#alike n (car lhprogress?))
                   (/#alike dn (cdr lhprogress?)))
                (throw 'lhospital nil)))
```

with

```lisp
               ((and lhprogress?
                     (or (eq lhprogress? t)
                         (and (/#alike n (car lhprogress?))
                              (/#alike dn (cdr lhprogress?)))))
                (throw 'lhospital nil)))
```

### 4.2 `LHOSPITAL`: bind `LHP?` instead of setting the caller's

**Replace** this block

```lisp
    (let (const nconst dconst)
      (setq lhp? (and (null ind) (cons n d)))
```

with

```lisp
    ;; LHP? is for the progress check in LIMIT1: the numerator and denominator
    ;; that the rule starts from, or T when it has made no progress.
    (let ((lhp? (and (null ind) (cons n d)))
          const nconst dconst)
```

### 4.3 `LHOSPITAL`: test the quotient of the derivatives

**Insert** this block

```lisp
      ;; When differentiating a reciprocal has only squared it, the rule has
      ;; made no progress. This has to be found out here, before LIMIT-NUMDEN
      ;; expands the square. LHP? then tells LIMIT1 to give up instead of
      ;; going on to LIMIT2 with the new quotient.
      (when (and lhp? (lhospital-squared-p n d (car lhp?) (cdr lhp?)))
        (setq lhp? t))
```

**after** this line

```lisp
      (multiple-value-setq (const n d) (remove-singularities n d))
```

### 4.4 New function `LHOSPITAL-SQUARED-P`

**Insert** this block, followed by an empty line,

```lisp
;; LHOSPITAL has differentiated N0 and D0, and N/D is the quotient of the
;; derivatives. The derivative of a reciprocal 1/U is -U'/U^2, which puts U^2
;; into N/D unless U' cancels some of it, as the derivative of an exponential
;; does. Return true when D0 is such a reciprocal and the numerator of N/D
;; still has the square of the numerator of N0/D0 in it, or likewise for N0
;; and the denominators. The rule has then squared one side of the quotient
;; that it started from, and each further step would square it again. Only
;; explicit factors count: $XTHRU puts N/D over a common denominator without
;; expanding anything.
(defun lhospital-squared-p (n d n0 d0)
  (with-default-quotient-dispflags
    (multiple-value-bind (n0-num n0-den) (num-denom-split n0)
      (multiple-value-bind (d0-num d0-den) (num-denom-split d0)
        (flet ((squaredp (u v e)
                 ;; E has the factors of U^2*V^2.
                 (and (not (zerop1 u))
                      (not (zerop1 v))
                      (freeof var ($denom (m// e (m* (m^ u 2) (m^ v 2))))))))
          (or (and (among var d0-den)
                   (squaredp n0-num d0-den ($num ($xthru (m// n d)))))
              (and (among var n0-den)
                   (squaredp n0-den d0-num ($denom ($xthru (m// n d)))))))))))
```

**before** this block

```lisp
;; Try to compute the limit of a quotient NUM/DEN, trying to massage the input
;; into a convenient form for LIMIT on the way.
(defun limit-numden (n d val)
```

## 5. Proposed test cases

**New**, for `tests/rtest_limit.mac`: insert them after the last test, which is

```
limit((1 - elliptic_e(x/2,2)*sqrt(cos(x)))/cos(x), x, %pi/2, plus);
minf$
```

and before the three-line banner with `/* Leave this at the end of the file! */`. No registered problem number moves.

```
/* Bug #NNNN: "limit() takes minutes or never returns for some 0/0 forms that 5.49.0 finds at once"

   A regression from commit 33addba0f: L'Hospital's rule, applied to the
   reciprocals of numerator and denominator, squared the quotient at each
   step. The last limit in the list was slow in 5.49.0, too. */

[limit((cosh(sin(x)) - (1 + sin(x)^2/2))/x^3, x, 0),
 limit((cosh(sin(x)) - (1 + sin(x)^2/2 + sin(x)^4/24))/x^6, x, 0),
 limit((cosh(sinh(x)) - (1 + sinh(x)^2/2))/x^3 + (sinh(sin(2*x)) - sin(2*x))/x^3, x, 0),
 limit(x^4/(cosh(sinh(x)) - (1 + sinh(x)^2/2)), x, 0)];
[0, 1/720, 4/3, 24]$

limit(1/(1 + (cos(x)^(1/x^2)*((exp(x) - 1 - x)/x^2))^2), x, 0);
4*%e/(4*%e + 1)$

/* What limit() takes for a denominator must not follow the display flags. */

limit((cosh(sin(x)) - (1 + sin(x)^2/2))/x^3, x, 0), exptdispflag : false;
0$
```

- Run: they are in the working tree's `tests/rtest_limit.mac`, and `run_testsuite(tests=["rtest_limit"])` gives 471/471 passed (not counting 2 expected errors).
- The expected values do not come from the code: the series give 0, 1/720, 0 + 4/3 and 24, and e^(-1/2)/2 for the product in the second test. All five limits agree with 300-digit bigfloat values at x = -1e-10, -1e-8, 1e-8 and 1e-10 (0.9157761916 for the last one).
- On unmodified master the limits of the first test take 70 s, 81 s, end with an exhausted heap after 18 s, and 40 s. 5.49.0 finds the first three in 0.4 s and needs 100 s for the fourth. For the second test see section 2.
- With the patch the three tests take 0.16 s, 0.9 s and 0.01 s on SBCL, and 2.9 s, 12.8 s and 0.3 s on CLISP. The second test is the heavy one. It is the limit from the bug report that fails in the ordinary rule first and only then gets to the reciprocals.
- The third test is the first limit again under `exptdispflag : false`. 5.49.0 answers it at once. Master, and the patch without `WITH-DEFAULT-QUOTIENT-DISPFLAGS`, take as long as master does without the flag.
- No existing test changes.

## 6. Proposed Git commit message

```
Fix limit() hanging on some 0/0 forms

Since commit 33addba0f, limits such as
limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3, x, 0) took minutes or ran
out of memory, where 5.49.0 answered at once.

L'Hospital's rule sometimes works on the reciprocals of numerator
and denominator. For most quotients that only squares the quotient,
and every further step squares it again. Before 33addba0f, a typo in
REMOVE-SINGULARITIES happened to end this early, and the Gruntz
algorithm then found the limit. That commit was right to fix the
typo, but afterwards nothing stopped the squaring.

Now LHOSPITAL recognizes a reciprocal that has only been squared and
gives up. This also helps limits that were slow in 5.49.0, such as
limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)), x, 0), which took 100 s
there and takes 0.03 s now.

This fixes bug #NNNN.

AI-Assisted-By: Claude Fable 5.2
```
