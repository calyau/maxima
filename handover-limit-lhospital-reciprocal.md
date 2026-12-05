# Handover: limit() stuck in L'Hospital's rule on reciprocals

## 1. Summary

**Fix limit() taking minutes or running out of memory on some 0/0 forms, a regression from commit 33addba0f.**

L'Hospital's rule in `limit()` sometimes differentiates the reciprocals of numerator and denominator. For most quotients that only squares the quotient, and since 33addba0f nothing ended that recursion early any more. `LHOSPITAL` now recognizes a reciprocal that has only been squared, and `LIMIT1` then gives up, so that the Gruntz algorithm finds the limit as it did in 5.49.0.

## 2. Reproducer/Demo

All runs: SBCL 2.2.9, same machine. "master" is SourceForge master a694f493e (4 December), unmodified, built in a separate worktree. "5.49.0" is the release tag, also built in a worktree. "patched" is master with the patch of section 4.

### Old behavior (master, executed)

```
(%i1) display2d:false$
(%i2) showtime:true$
(%i3) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 59.3866 seconds (59.6560 elapsed) using 65011.317 MB.
(%o3) 0
(%i4) limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)),x,0);
Evaluation took 11.2621 seconds (11.2760 elapsed) using 7205.669 MB.
(%o4) 24
(%i5) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0);
```

The last one was stopped after 10 minutes without a result. `limit((cosh(sinh(x))-(1+sinh(x)^2/2))/x^3+(sinh(sin(2*x))-sin(2*x))/x^3,x,0)` ends after 16 s with "Heap exhausted, game over".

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
Evaluation took 0.0176 seconds (0.0160 elapsed) using 8.497 MB.
(%o3) 0
(%i4) limit(x^4/(cosh(sinh(x))-(1+sinh(x)^2/2)),x,0);
Evaluation took 0.0260 seconds (0.0280 elapsed) using 13.304 MB.
(%o4) 24
(%i5) limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0);
Evaluation took 0.7796 seconds (0.7800 elapsed) using 337.800 MB.
(%o5) (4*%e)/(4*%e+1)
(%i6) limit((cosh(sinh(x))-(1+sinh(x)^2/2))/x^3+(sinh(sin(2*x))-sin(2*x))/x^3,x,0);
Evaluation took 0.0680 seconds (0.0680 elapsed) using 42.975 MB.
(%o6) 4/3
(%i7) exptdispflag:false$
(%i8) limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0);
Evaluation took 0.0154 seconds (0.0160 elapsed) using 8.528 MB.
(%o8) 0
(%i9) exptdispflag:true$
(%i10) limit((tanh(x)^x)^2,x,minf);
Evaluation took 0.0064 seconds (0.0080 elapsed) using 2.636 MB.
(%o10) (ind*log(-1)+2*ind)/2
```

The last result is what master returns as well. It is an expression in `ind`, where `ind` or `und` would be better, but it is not a number.

### What changed since the previous version of this handover

The audit found three limits that the previous version turned into numbers although the functions oscillate: `limit((tanh(x)^x)^2,x,minf)` and two relatives returned `2/(%i*%pi+2)` and the like. There were two causes in the patch and one bug behind them in master:

1. The test accepted a numerator that is an exponential. It asked whether the new numerator can be divided by the square of the old one, and for an exponential that division always succeeds: `%e^(c*x)/%e^(2*c*x)` is `%e^(-c*x)`, which has no denominator. The test now applies only where the old numerator is the denominator V of the reciprocal, up to factors free of x. Then there is nothing but V^2 to look for.
2. The previous version let `LHOSPITAL` bind `LHP?` instead of setting it. On master `LHP?` stays set after `LHOSPITAL` has returned, and that changes later results, see "Other bugs met on the way" below. This version does not touch `LHP?`. The verdict travels in a special of its own, `*LHOSPITAL-SQUARED*`.
3. Where L'Hospital's rule gave up, the limit went on to `EXPFACTOR`, which returns numbers for oscillating exponentials. That is a bug of master and 5.49.0: `limit(2*%e^(2*%i*%pi*x),x,inf)` returns 2.

With 1 and 2 fixed, the patch changes a result only where a reciprocal step is flagged. The three limits give what master gives, and they are in the tests.

### Root cause (found by tracing `LHOSPITAL`, `LHOP-NUMDEN`, `REMOVE-SINGULARITIES` and `LIMIT-NUMDEN`)

`LHOSPITAL` does not always differentiate the numerator n and the denominator d. `LHOP-NUMDEN` may turn n/d into (1/d)/(1/n), here because `%E-RIGHT-PLACEP` does not like where an exponential sits, and `TRY-LHOSPITAL-QUIT` tries the reciprocals when the first attempt has failed. The quotient of the derivatives is then

    (1/d)'/(1/n)' = (n/d)^2 * d'/n'

which is the original quotient squared, times another 0/0 form. That is progress only when n' or d' cancels a square, as for an exponential against a power, which is what the reciprocal form is meant for. Otherwise every further step squares again. `lhospitallim` allows five nested steps, and at each of them the expression is about five times larger:

- `limit((cosh(sin(x))-(1+sin(x)^2/2))/x^3,x,0)`: `LHOP-NUMDEN` swaps at every step. Sizes (`CONSSIZE`) of the quotient of the derivatives: 387, 1,527, 7,328, 25,927, 75,782. The gcd inside `SRATSIMP`, called by `LIMIT-NUMDEN`, then takes half a minute on the last one, for each of the two sides.
- `limit(1/(1+(cos(x)^(1/x^2)*((exp(x)-1-x)/x^2))^2),x,0)` becomes x^4/D. The first attempt (not swapped) fails after five steps and 0.5 s, in 5.49.0 as well. The second attempt, on (1/D)/(1/x^4), is where master is stuck: the quotient contains D^2, three steps later it has 18,848 conses, and `FACTOR`, called by `NUMDEN*` in `LIMIT1`, does not come back.

Why 5.49.0 was fast: `REMOVE-SINGULARITIES` takes the limit of each numerator factor over each denominator factor to find pairs it can pull out. With the typo it did not skip pairs whose denominator factor involves `%e`. In a reciprocal step such a pair is the original problem with its numerator squared, N^2/x^4 when the limit of N/x^3 is wanted. That limit recursed into `LHOSPITAL` at once, on small expressions, until `lhospitallim` was exceeded, which aborts the whole attempt. After 0.02 s `limit()` went on to the Gruntz algorithm, which finds these limits. So the typo ended a hopeless attempt early, by accident. 33addba0f made the check do what it says, the pair is skipped, the squared quotient goes on to `LIMIT-NUMDEN`, which expands it, and the recursion runs to the end. Loading `REMOVE-SINGULARITIES` with the typo back into master confirms it: the first two limits above are fast again.

Skipping pairs with `%e` in the denominator is not the problem. Such a pair limit is at best the kind of problem that is being solved (x^-(k+1) against e^(1/x) for x^-k/e^(1/x)) and at worst the same problem squared, and the only thing 5.49.0 gained from computing it was the abort. What was missing is a check that a reciprocal step got anywhere. `LIMIT1` has a progress check, but it only recognizes a quotient that comes back unchanged up to a constant, and after `LIMIT-NUMDEN` has expanded the square it does not even see the square.

The fix: after differentiating, `LHOSPITAL` tests whether a reciprocal was only squared (`LHOSPITAL-SQUARED-P`). The derivative of 1/V is -V'/V^2. When V' cancels part of V^2, as for an exponential, the step can be progress. When V^2 is still there and V was the numerator of the old quotient, the new numerator contains the square of the old one. The new quotient is then the old problem squared, times a factor, and no easier. The same holds for denominators. In that case `LHOSPITAL` binds `*LHOSPITAL-SQUARED*` to true around `LIMIT-NUMDEN`, and `LIMIT1` then gives up (throws to `'LHOSPITAL`, which ends the whole attempt) instead of going on to `LIMIT2` with the new quotient. A limit that `LIMIT1` finds by substitution is still accepted. Details that matter:

- The test has no sizes or thresholds. It looks for explicit factors only: `$XTHRU` puts the quotient over a common denominator without expanding anything, and dividing by V^2 with the simplifier shows whether the square is there. There is no `SRATSIMP` and no gcd in it.
- `$NUM` and `$DENOM` follow the display flags `exptdispflag`, `pfeformat` and `%edispflag`. The test therefore runs inside `WITH-DEFAULT-QUOTIENT-DISPFLAGS` and splits with `NUM-DENOM-SPLIT`, as eee6ee4 (bug #5261) does elsewhere in the core. Without that, `exptdispflag:false` hides every denominator from the test and the limits hang again, where 5.49.0 answers at once. The third new test checks this.
- `$XTHRU` follows `RSN*`, which makes it call `$RATSIMP` on a numerator. Only `defint.lisp` binds it, around its own call of `$XTHRU`. In the whole test suite the new test never ran with it set, so it is not bound here.
- It is a sufficient condition. A step that squares only part of a reciprocal is not caught, and neither is anything in the ordinary rule (see the nine limits below).
- It has to be made before `LIMIT-NUMDEN` expands the quotient. Afterwards the square is no longer a factor.
- The verdict is left for `LIMIT1` rather than thrown at once, because `LHOSPITAL` is also called for quotients whose quotient of derivatives is found by substitution. Throwing at once breaks `rtest_limit` and `rtest_limit_extra`.
- `LHOSPITAL-CATCH` makes one catch for all nested steps. So a flagged step ends the whole attempt, as the existing progress check and the count of `lhospitallim` do.

Things that were tried and dropped:

- The same test with `SRATSIMP`, so that it also finds a square that is not an explicit factor. Its gcd can cost far more than the step it judges, and it still missed reciprocals of products.
- Letting `%E-RIGHT-PLACEP` accept a finite limit that is not a number (%e^%i here), so that `LHOP-NUMDEN` does not swap. L'Hospital's rule then succeeds on the exponential forms and returns things like `(%e^-%i*(%i*sin(1)+cos(1)))/6` for 1/6 and `infinity` for `inf`.
- Dropping the second attempt of `TRY-LHOSPITAL-QUIT` after the first one has run into `lhospitallim`. In the limit test files the second attempt succeeds 23 times, every time in just that situation.
- Carrying the verdict in `LHP?` (as `T`) and binding `LHP?` in `LHOSPITAL`. See above: it changes results that have nothing to do with this bug.

### Validation: what changes against master

Every limit ran in its own process under a time limit, on master and on patched, and every result that differs was read. Questions end as errors, the same on both builds.

| set | limits | answers of master that change | no result on master, result now | of those wrong |
|---|---:|---:|---:|---:|
| H8 shapes, at 0 (60 s) | 321 | 0 | 22 | 0 |
| general mix A, `limit` (20 s) | 2,853 | 0 | 16 | 0 |
| general mix B, `limit` (20 s) | 2,850 | 0 | 18 | 0 |
| general mix A, `tlimit` (20 s) | 2,853 | 0 | 9 | 0 |
| quotients with known value, at 0 (20 s) | 348 | 0 | 26 | 2 |

**H8 shapes** are the 321 limits of the previous handover: differences like `(cosh(sin(2*x))-(1+sin(2*x)^2/2))/x^4`, `1/(1+(G*d)^2)` with G such as `cos(x)^(1/x^2)` or `(1+x)^(1/x)`, products, quotients and sums of them. Every answer was compared with the expression evaluated with 300-digit bigfloats at x = -1e-6, -1e-8, 1e-8 and 1e-6.

| | 5.49.0 | master | patched |
|---|---:|---:|---:|
| correct | 296 | 288 | 310 |
| wrong | 2 | 1 | 1 |
| no answer within 60 s | 21 | 29 | 9 |
| "Heap exhausted, game over" | 1 | 2 | 0 |
| noun form | 1 | 1 | 1 |
| time for all 321 | 1663 s | 2274 s | 772 s |

- All 288 right answers of master are the same, character for character. All 296 that 5.49.0 gets right are right. The 288 take 194 s instead of 418 s.
- The wrong one is wrong on master too: `limit(((sinh(sin(2*x))-sin(2*x))/x^3)/((cosh(sinh(x))-(1+sinh(x)^2/2+sinh(x)^4/24))/x^6),x,0)` is 960. Master returns 0 after 47 s, patched after 0.1 s.
- The 9 limits that remain unfinished are unfinished in 5.49.0 too, and they are a different problem. All have `(1+x)^(1/x)`, `(1+sin(x))^(1/x)` or `cos(sin(x))^(1/x^2)` as a factor and fail in the ordinary rule, without reciprocals: the quotient is c*x^k/D, the derivative of D has a power of x in its denominator, and so the next quotient is c'*x^(k+1)/D' with D' about five times larger. I found no exact test for this case. Requiring that the power of x in the numerator does not grow breaks `limit(x^2/(erf(1/x)-1),x,0,plus)`.

**General mix** A and B come from one generator with two seeds: powers such as `tanh(x)^x`, `coth(x)^(x+1)` or `(-x/(x+1))^(2*x)` at `inf` and `minf` inside `log(1+u^2)`, `exp(-u^2)`, `1/(1+u^2)`, `sin(u)` and others (800), 0/0 and inf/inf forms at 0 from both sides (500), growth comparisons at `inf` and `minf` (600), oscillating and complex pieces such as `sin(1/x)`, `exp(%i*x)`, `(-1)^x` alone and combined (470), and series differences with nested functions (500).

- No answer of master changes: 2,824 of 2,853 and 2,811 of 2,850 for `limit`, 2,825 of 2,853 for `tlimit`.
- 43 limits that get no result from master within 20 s get one now. The 24 with a finite or infinite value agree with bigfloat values near the limit point, 17 are `ind` or `und` for functions that oscillate, and 2 are noun forms.
- `limit(1/(1+((-tanh(x))^(x/2))^2),x,inf)` is one of the 17. It returns `ind` although the function is unbounded, so `und` would be right. Master returns `ind` for `limit(atan(exp(%i*%pi*x)),x,inf)` in the same way.
- One limit is slower: `limit(exp((%i-1)*x)*x^2/atan(x),x,minf)` takes 2.4 s instead of 1.0 s and returns `und` as before. A flagged step at the fifth level ends the first attempt, and the second attempt repeats part of the work.

**Quotients with known value** are 348 limits at 0 such as `x^7/(sinh(asin(x))-(asin(x)+asin(x)^3/6+asin(x)^5/120))`, squares of them and quotients of two differences. The exact value follows from the leading terms, so no numerics are needed.

| | master | patched |
|---|---:|---:|
| right | 294 | 318 |
| wrong | 27 | 29 |
| no answer within 20 s | 27 | 1 |

- Master's 294 right answers stay, and so do its 27 wrong ones: 19 times 0 and 8 times `ind` for limits such as 720 or -6. These are old bugs, see below.
- Of the 27 limits without an answer, 24 are right now and **2 are wrong**, both 0 from the Gruntz code: `limit(x^6/(exp(sinh(x))-(1+sinh(x)+sinh(x)^2/2+sinh(x)^3/6+sinh(x)^4/24+sinh(x)^5/120)),x,0)` is 720 and `limit(x^6/(sinh(sinh(x))-sinh(x))^2,x,0)` is 36. The one left returns 0 as well when given 60 s.

So the patch changes no answer that master gives, but where master gives none, the limit now reaches the code behind it, and that code has bugs of its own. In these sets that makes 2 new wrong answers against 87 new right ones.

### Other bugs met on the way

None is fixed here. All transcripts are from unmodified master.

```
(%i1) display2d:false$
(%i2) taylor(w^2/((%e^w+%e^-w)/2-1),w,0,0);
(%o2) +0
(%i3) taylor(w^2/(cosh(w)-1),w,0,0);
(%o3) +2
(%i4) limit(x^6/(cosh(tanh(x))-(1+tanh(x)^2/2+tanh(x)^4/24)),x,0);
(%o4) 0
(%i5) limit(x^3/(sin(exp(x)-1)-(exp(x)-1)),x,0);
(%o5) ind
(%i6) limit(2*%e^(2*%i*%pi*x),x,inf);
(%o6) 2
(%i7) limit(%e^(2*%i*%pi*x),x,inf);
(%o7) ind
(%i8) limit((coth(x)^(x+1))^2,x,minf);
(%o8) 'limit(coth(x)^(2*(x+1)),x,minf)
```

- **`taylor()` returns +0** (%o2 should be 2) for a constant times a sum of exponentials e^u + e^-u in a denominator that vanishes to a higher order than the order asked for. The Gruntz code rewrites hyperbolic functions into that form, asks for order 4 (`CALCULATE-SERIES`), and `MRV-LEADTERM` takes +0 for the series. That gives %o4, which should be 720, and the 19 zeros above. 5.49.0 has it too.
- **`ind` for a plain 0/0 form** (%o5 should be -6). The 8 `ind` above are of this kind, all with `sin` or `cos` of `exp(x)-1`. 5.49.0 has it too.
- **`EXPFACTOR` regroups b^(c*x) as (b^c)^x**, also for a complex c, where that is no identity. `%e^(2*%i*%pi)` simplifies to 1, 1^x has the limit 1, and so %o6 is 2 where %o7 is right. `limit(2*(-1)^(2*x),x,inf)` returns 2 for the same reason. 5.49.0 has it too. This is where the numbers for `tanh(x)^x` came from.
- **`LHP?` stays set after `LHOSPITAL` has returned.** `LHOSPITAL` sets it in the binding of whichever `LIMIT1` called it and never resets it. For %o8, `SIMPLIMEXPT` calls L'Hospital's rule on 0/(1/x), `LHP?` is left as (0 . 1/x), and the next `LIMIT1` calls `/#ALIKE` with 0 as divisor. The error ends the whole attempt and the result is a noun form. Without that accident the limit would go on to `EXPFACTOR` and return `2/(%i*%pi+2)`. So this bug hides the previous one here, and fixing it alone would turn noun forms into wrong numbers.
- `limit(exp(-(exp(2*%i*%pi*x)*x/(x+1))^2)/(sin(x)^x),x,minf)` enters the Lisp debugger on master (`PS-LIM-INFP` in `src/hayat.lisp`).

### Test suite and timing

- `run_testsuite(share_tests=true)`: master 22,826 tests, patched 22,830, and both have the one failure `rtestprintf` problem 38. `tests/depcheck.sh` passes.
- The four limit test files (`rtest_limit`, `rtest_limit_extra`, `rtest_limit_gruntz`, `rtest_limit_wester`) without the new tests, master and patched alternating, first run of each discarded, 8 runs each: master 16.99 s (sd 0.72) and 10.556 GB consed, patched 17.08 s (sd 0.44) and 10.560 GB.
- 16 everyday limits that use L'Hospital's rule, among them 0*inf forms, where the new test does its work, 600 times each: master conses 2463.1 MB and patched 2467.7 MB, which is 0.2 % more. The time it costs is below the noise of this machine (5.05 s and 4.68 s as means of 5 alternating runs).
- The new tests add 0.9 s to `rtest_limit`. Nearly all of it is the limit with `cos(x)^(1/x^2)`, 0.7 s here and 1.3 s in 5.49.0.
- On a second Lisp, CLISP 2.49.93, the patched `rtest_limit` passes (516/516) and takes 103 s. The four new tests take 2.6 s, 12.2 s, 0.3 s and 0.4 s of that, which is the usual factor between CLISP and SBCL. Ubuntu's GCL 2.6.14 did not compile `src/trigi.lisp` of the earlier base (gcc rejects the C that GCL generates), so it was not tried again.

### The generators

Python 3. The seeds fix the lists. The first prints the first argument of `limit(..., x, 0)`, the second an expression and a limit point, the third an expression and its limit at 0.

H8 shapes (321):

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

General mix. Seed 20261205 gives A, seed 77001 gives B:

```python
# General mix of limits for comparing two builds. Prints "expr<TAB>point" lines,
# where point is e.g. "0", "0,plus", "inf", "minf".
import random
random.seed(20261205)
out=[]
def add(e,p): out.append((e,p))
PTS0=['0','0,plus','0,minus']
PTSI=['inf','minf']
# A: powers f^g, with wrappers (the family tanh(x)^x and friends)
BASES=['tanh(x)','x/(x+1)','(x-1)/(x+1)','1+1/x','1-1/x','1+2/x','cos(1/x)','1+sin(1/x)','(2*x+1)/(2*x-1)',
       'coth(x)','atan(x)*2/%pi','1+1/x^2','exp(1/x)','1+exp(-x)','1-exp(-x)','(x^2+1)/(x^2-1)','erf(x)','-tanh(x)','-x/(x+1)','1+%i/x']
EXPS=['x','2*x','-x','x^2','x/2','sqrt(x^2+1)','x+1','3*x','log(x^2+1)','x*log(x^2)']
WRAP=['%s','(%s)^2','log(1+(%s)^2)','exp(-((%s)*(%s))^2)','1/(1+(%s)^2)','(%s)-1','x*((%s)-1)','(%s)/x','sin(%s)','atan(%s)','(%s)*(%s)','sqrt(1+(%s)^2)']
for b in BASES:
    for e in EXPS:
        f='(%s)^(%s)'%(b,e)
        for w in random.sample(WRAP,4):
            add(w.replace('%s',f), random.choice(PTSI))
# B: 0/0 and inf/inf quotients from pieces with known leading behavior at 0
Z=['sin(x)','tan(x)','x','asin(x)','atan(x)','sinh(x)','tanh(x)','log(1+x)','exp(x)-1','1-cos(x)','x^2','x-sin(x)','tan(x)-x',
   'cosh(x)-1','sqrt(1+x)-1','x*exp(x)','sin(x)^2','1-cos(x)^2','log(cos(x))','exp(x)-1-x','sin(2*x)','x^3','erf(x)','x*log(1+x)','sinh(x)-x','atan(x)-x']
for _ in range(500):
    a,b=random.choice(Z),random.choice(Z)
    k=random.choice(['','^2','^3'])
    form=random.choice(['(%s)/(%s)','(%s)%s/(%s)','((%s)-(%s))/x^%d','(%s)*log(%s)','(%s)^(%s)','(1+(%s))^(1/(%s))','(%s)/(%s)-1/x','1/(%s)-1/(%s)'])
    if form=='(%s)%s/(%s)': e=form%(a,k,b)
    elif form=='((%s)-(%s))/x^%d': e=form%(a,b,random.randint(1,5))
    else: e=form%(a,b)
    add(e, random.choice(PTS0))
# C: growth comparisons at infinity
G=['x','x^2','sqrt(x)','log(x)','exp(x)','exp(-x)','x*log(x)','exp(sqrt(x))','log(x)^2','x^x','exp(x^2)','log(log(x))','sinh(x)','cosh(x)','x+sin(x)','x+1/x',
   'sqrt(x^2+x)','atan(x)','exp(1/x)','gamma(x)','x!','erf(x)','tanh(x)','x^(1/x)','(1+1/x)^x','log(1+exp(x))','exp(x)+x','x^3+x','exp(2*x)','2^x','3^x','x^(1/2)*log(x)']
for _ in range(600):
    a,b=random.choice(G),random.choice(G)
    form=random.choice(['(%s)/(%s)','(%s)-(%s)','(%s)*(%s)','log(%s)/log(%s)','((%s)+(%s))/((%s)-(%s))','(%s)^(1/(%s))','exp(-(%s))*(%s)','((%s)+1)/((%s)+1)','(%s)/(1+(%s))'])
    if form.count('%s')==4: e=form%(a,b,a,b)
    else: e=form%(a,b)
    add(e, random.choice(['inf','inf','inf','minf']))
# D: reciprocal substitutions and oscillation
O=['sin(1/x)','cos(1/x)','x*sin(1/x)','x^2*sin(1/x)','sin(x)/x','exp(-1/x)','exp(1/x)','exp(-1/x^2)','x*log(x)','x^x','log(x)/x','atan(1/x)','tanh(1/x)',
   'x*exp(1/x)','exp(-1/x)/x^3','abs(x)/x','sqrt(x^2)/x','x^x-1','(1+x)^(1/x)','cos(x)^(1/x^2)','(sin(x)/x)^(1/x^2)','x^sin(x)','sin(x)^x','sin(x)^tan(x)',
   'exp(%i*x)','exp(%i/x)','x*exp(%i/x)','(-1)^x','exp(%i*x)/x','exp(2*%i*%pi*x)*x/(x+1)','cos(x)+%i*sin(x)','exp(%i*x)*exp(-x)','exp((%i-1)*x)*x^2','2*exp(2*%i*%pi*x)']
for o in O:
    for p in PTS0+PTSI:
        add(o,p)
for _ in range(300):
    a,b=random.choice(O),random.choice(O+Z)
    form=random.choice(['(%s)*(%s)','(%s)/(%s)','(%s)+(%s)','(%s)-(%s)','(%s)^(%s)','log(1+(%s)^2)*(%s)','exp(-(%s)^2)/(%s)'])
    add(form%(a,b), random.choice(PTS0+PTSI))
# E: the shapes of the bug report, wider (series differences with nested functions)
SER={'exp':['1','x','x^2/2','x^3/6','x^4/24','x^5/120'],'cosh':['1','0','x^2/2','0','x^4/24','0'],'cos':['1','0','-x^2/2','0','x^4/24','0'],
     'sinh':['0','x','0','x^3/6','0','x^5/120'],'sin':['0','x','0','-x^3/6','0','x^5/120'],'log1p':['0','x','-x^2/2','x^3/3','-x^4/4','x^5/5'],
     'atan':['0','x','0','-x^3/3','0','x^5/5'],'tan':['0','x','0','x^3/3','0','2*x^5/15']}
FN={'exp':'exp(%s)','cosh':'cosh(%s)','cos':'cos(%s)','sinh':'sinh(%s)','sin':'sin(%s)','log1p':'log(1+%s)','atan':'atan(%s)','tan':'tan(%s)'}
U=['x','sin(x)','tan(x)','2*x','sinh(x)','log(1+x)','asin(x)','x/(1+x)','atan(x)','tanh(x)','x*exp(x)','exp(x)-1']
def diff():
    f=random.choice(list(SER)); u=random.choice(U); k=random.randint(0,4)
    terms=[t.replace('x','(%s)'%u) for t in SER[f][:k+1] if t!='0']
    return '(%s-(%s))'%(FN[f]%u,'+'.join(terms) or '0')
for _ in range(500):
    form=random.choice(['%s/x^%d','x^%d/%s','%s/%s','%s*%s/x^%d','1/(1+(%s/x^%d)^2)','%s/x^%d+%s/x^%d','(%s/x^%d)^(1/x)','exp(%s/x^%d)'])
    n=form.count('%s'); m=form.count('%d')
    args=[]
    for tok in __import__('re').findall(r'%[sd]',form):
        args.append(diff() if tok=='%s' else random.randint(1,6))
    add(form%tuple(args), random.choice(PTS0))
seen=set()
for e,p in out:
    if (e,p) not in seen:
        seen.add((e,p)); print('%s\t%s'%(e,p))
```

Quotients with known value (348):

```python
# Targeted set: quotients whose limit at 0 is known from the leading terms.
# N(f,u,k) = f(u) - (series of f up to order k in u) ~ c*x^m.  Prints "expr<TAB>exact value".
import random
from fractions import Fraction as F
random.seed(31337)
SER = {
 'exp':  [1,1,F(1,2),F(1,6),F(1,24),F(1,120),F(1,720),F(1,5040),F(1,40320)],
 'cosh': [1,0,F(1,2),0,F(1,24),0,F(1,720),0,F(1,40320)],
 'cos':  [1,0,F(-1,2),0,F(1,24),0,F(-1,720),0,F(1,40320)],
 'sinh': [0,1,0,F(1,6),0,F(1,120),0,F(1,5040),0],
 'sin':  [0,1,0,F(-1,6),0,F(1,120),0,F(-1,5040),0],
}
# inner functions u ~ a*x (leading coefficient a)
U = [('x',1),('sin(x)',1),('tan(x)',1),('sinh(x)',1),('tanh(x)',1),('asin(x)',1),('atan(x)',1),('log(1+x)',1),('sin(2*x)',2),('(x/3)',F(1,3)),('(exp(x)-1)',1)]
def c(q):
    q=F(q); return str(q) if q.denominator==1 else '(%d/%d)'%(q.numerator,q.denominator)
def N():
    f=random.choice(list(SER)); u,a=random.choice(U); k=random.randint(0,6)
    terms=[]
    for i,ci in enumerate(SER[f][:k+1]):
        if ci==0: continue
        terms.append(c(ci) if i==0 else ('%s*%s^%d'%(c(ci),u,i) if i>1 else '%s*%s'%(c(ci),u)))
    j=next(i for i in range(k+1,9) if SER[f][i]!=0)
    return '(%s(%s)-(%s))'%(f,u,'+'.join(terms) or '0'), F(SER[f][j])*F(a)**j, j
out=[]
for _ in range(120):
    n,cf,m=N(); out.append(('x^%d/%s'%(m,n), 1/cf))
for _ in range(60):
    n,cf,m=N(); out.append(('%s/x^%d'%(n,m), cf))
for _ in range(60):
    n,cf,m=N(); out.append(('x^%d/%s^2'%(2*m,n), 1/cf**2))
for _ in range(40):
    n,cf,m=N(); out.append(('%s^2/x^%d'%(n,2*m), cf**2))
for _ in range(120):
    n1,c1,m1=N(); n2,c2,m2=N()
    if m1==m2: out.append(('%s/%s'%(n1,n2), c1/c2))
    elif m1>m2: out.append(('%s/(x^%d*%s)'%(n1,m1-m2,n2), c1/c2))
    else: out.append(('x^%d*%s/%s'%(m2-m1,n1,n2), c1/c2))
seen=set()
for e,v in out:
    if e not in seen:
        seen.add(e); print('%s\t%s'%(e,c(v).strip('()')))
```

The runners and the results are in `/tmp/claude-0/-home-user-maxima/1bb996a6-795f-5796-83a2-689e03c6a302/scratchpad` (`fuzz`, `fuzz2`, `fuzz3`) for as long as the session lasts.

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

5.49.0 returns `0`, `(4*%e)/(4*%e+1)` and `4/3`, the first within 0.06 s. With master and SBCL 2.2.9 the first one takes 59 s and conses 65 GB, the second one does not return within 10 minutes, and the third one ends with `Heap exhausted, game over`.

This started with commit 33addba0f ("Fix typo in REMOVE-SINGULARITIES (same check twice)"). The commit is right in itself. Before it, the typo happened to end an attempt with L'Hospital's rule early, which cannot succeed for these limits, and the Gruntz algorithm then found the limit. Loading `REMOVE-SINGULARITIES` with the typo into master makes the first two fast again.
````

5.47.0 and 5.50.0 are taken from the task description. What ran here is 5.49.0 and master.

## 4. Code patching instructions

All in `src/limit.lisp`, top of file downward. The anchors are from a694f493e.

### 4.1 The special that carries the verdict

**Insert** this block, with an empty line before it,

```lisp
;; True while LHOSPITAL takes the limit of a quotient of derivatives in which
;; it has only squared a reciprocal, see LHOSPITAL-SQUARED-P. LIMIT1 then gives
;; up instead of going on to LIMIT2 with that quotient.
(defvar *lhospital-squared* nil)
```

**after** this line

```lisp
(defvar *limit-assumptions* nil)
```

### 4.2 `LIMIT1`: read the verdict and clear it for nested calls

**Replace** this block

```lisp
     (let ((lhprogress? lhp?)
           (lhp? ())
           (ans ()))
```

with

```lisp
     (let ((lhprogress? lhp?)
           (lhp? ())
           (squared? *lhospital-squared*)
           (*lhospital-squared* ())
           (ans ()))
```

### 4.3 `LIMIT1`: give up on a squared quotient

**Insert** this line

```lisp
               (squared? (throw 'lhospital nil))
```

**before** this block

```lisp
               ((and lhprogress?
                   (/#alike n (car lhprogress?))
                   (/#alike dn (cdr lhprogress?)))
```

### 4.4 `LHOSPITAL`: keep what the rule starts from

**Replace** this line

```lisp
    (let (const nconst dconst)
```

with

```lisp
    (let ((n0 n) (d0 d) const nconst dconst)
```

### 4.5 `LHOSPITAL`: test the quotient of the derivatives

**Replace** this block

```lisp
      (simpinf (let ((ans (if ind
                              (limit2 n d var val)
                              (limit-numden n d val))))
```

with

```lisp
      (simpinf (let ((ans (if ind
                              (limit2 n d var val)
                              ;; When differentiating a reciprocal has only
                              ;; squared it, the rule has made no progress.
                              ;; This has to be found out here, before
                              ;; LIMIT-NUMDEN expands the square.
                              (let ((*lhospital-squared*
                                      (lhospital-squared-p n d n0 d0)))
                                (limit-numden n d val)))))
```

### 4.6 New function `LHOSPITAL-SQUARED-P`

**Insert** this block, followed by an empty line,

```lisp
;; LHOSPITAL has differentiated N0 and D0, and N/D is the quotient of the
;; derivatives. The derivative of a reciprocal 1/V is -V'/V^2, which puts V^2
;; into N/D unless V' cancels some of it, as the derivative of an exponential
;; does. Return true when D0 is a reciprocal P/V, V is the numerator of N0/D0
;; but for factors free of VAR, and the numerator of N/D still has V^2 in it,
;; or likewise for N0 and the denominators. The rule has then squared one
;; side of the quotient that it started from, and each further step would
;; square it again. Only explicit factors count: $XTHRU puts N/D over a
;; common denominator without expanding anything.
(defun lhospital-squared-p (n d n0 d0)
  (with-default-quotient-dispflags
    (multiple-value-bind (n0-num n0-den) (num-denom-split n0)
      (multiple-value-bind (d0-num d0-den) (num-denom-split d0)
        (flet ((squaredp (v e)
                 ;; E is not zero and has the factors of V^2.
                 (and (not (zerop1 e))
                      (freeof var ($denom (m// e (m^ v 2)))))))
          (or (and (among var d0-den)
                   (freeof var n0-num)
                   (squaredp d0-den ($num ($xthru (m// n d)))))
              (and (among var n0-den)
                   (freeof var d0-num)
                   (squaredp n0-den ($denom ($xthru (m// n d)))))))))))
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
limit((abs(1/x - 10^-9) - 10^-9)*x, x, inf);
-1$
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

/* tanh(x)^(2*x) has modulus 1 and phase 2*%pi*x at minf, so these have no limit. */

map(lambda([l], not freeof(ind, und, l)),
    [limit((tanh(x)^x)^2, x, minf),
     limit(log(1 + (tanh(x)^x)^2), x, minf),
     limit(exp(-((tanh(x)^x)*(tanh(x)^x))^2), x, minf)]);
[true, true, true]$
```

- Run: they are in the working tree's `tests/rtest_limit.mac`, and `run_testsuite(tests=["rtest_limit"])` gives 516/516 passed (not counting 2 expected errors).
- The expected values of the first two tests do not come from the code: the series give 0, 1/720, 0 + 4/3 and 24, and e^(-1/2)/2 for the product in the second test. All five limits agree with 300-digit bigfloat values at x = -1e-10, -1e-8, 1e-8 and 1e-10 (0.9157761916 for the last one).
- On unmodified master the limits of the first test take 59 s, 75 s, end with an exhausted heap after 16 s, and 11 s. 5.49.0 finds the first three in 0.4 s and needs 100 s for the fourth. For the second test see section 2.
- The third test is the first limit again under `exptdispflag : false`. 5.49.0 answers it at once. Master, and the patch without `WITH-DEFAULT-QUOTIENT-DISPFLAGS`, take as long as master does without the flag.
- The fourth test passes on master already. It is there because the previous version of this patch returned numbers for these three limits. It asks only that the answer contains `ind` or `und`, because what master returns, `(ind*log(-1)+2*ind)/2` for the first one, is not worth fixing in a test.
- With the patch the four tests take 0.14 s, 0.7 s, 0.01 s and 0.02 s on SBCL. The second test is the heavy one. It is the limit from the bug report that fails in the ordinary rule first and only then gets to the reciprocals.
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

AI-Assisted-By: Claude Opus 5.5
AI-Assisted-By: Claude Fable 5.2
```
