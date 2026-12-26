# Stage 2 independent disproof

Pinned commit `2ea3d09df17a4ef20bde32b76a37ae8bd414be30`

Static review via GitHub after Cloud provisioning failed. No fresh Emacs runs. Counts cover the eleven numbered findings.

4 survived / 7 disproved / 0 vetoed

## 1. Taking zero masks negative drop

**survived** | `test/lazy-test.el:91`

At lazy.el:246-252 zero short-circuits before lazy-null. Substituting an empty sequence for the result of negative drop still passes line 91. Keep zero-take coverage and check the first two elements after dropping -1 from the default range are (0 1). This exposes loss of the clamp at line 256.

## 2. Sorting hides the group order

**disproved** | `test/lazy-test.el:459-463`

Sorting does mask order, but the test still checks all buckets and member order. Lines 525-530 already require first-seen keys (2 0 1) and nil keys, catching sorted output that a direct (0 1 2) comparison would miss. No material gap or measured speedup.

## 3. Two commented reentrancy examples overlap executable coverage

**disproved** | `lazy.el:97-138`

The examples document Shutt's original and its translation beside the re-read at lines 84-85. ERT lines 36-48 check the cached zero and final count 10. The comments explain the mechanism without executing any duplicate work.

## 4. Repeat generators delay twice

**disproved** | `lazy.el:469-476`

Expanding lazy-cons through lazy-delay shows an extra promise transition, but no extra callback. Construction runs none, first force calls once, failure leaves a retryable thunk and success caches the pair. Lines 72-78 and 160-166 exercise demand, and lazy-random depends on it. No measured benefit justifies changing the forcing path.

## 5. Length walkers duplicate empty checks

**disproved** | `lazy.el:197-215`

Both loops return zero for nil with numeric bounds. The existing nil fast path also skips comparing the bound, whereas deleting it makes (lazy-bounded-length nil nil) signal. Lines 112-117 cover numeric limits. Preserve the short circuit before forcing at zero. No demonstrated bug or timing win.

## 6. Two reduction loops perform the same update

**disproved** | `lazy.el:364-392`

The update matches, but unseeded empty input calls the reducer with zero arguments, a singleton bypasses it and an explicit nil seed still participates. Lines 235-240 exercise both forms. Sharing a small loop adds initialization and demand-order risks without correcting the arity bug.

## 7. Partition size checks are identical

**disproved** | `lazy.el:575-588`

Each guard validates once at construction, even on empty input (tests 320-329). Moving it inside the lazy body defers errors. Placing it at entry to the recursive helper repeats validation per chunk at line 572. A separate validator adds indirection for two short checks.

## 8. The vector and string helper captures a constant index

**disproved** | `lazy.el:737-745`

idx is read at line 745 as the starting index. Subsequent positions use i. Inlining zero changes neither indexing nor predicate behavior (tests 465-477). No dead binding or demonstrated performance benefit.

## 9. Ordinary list mistaken for a promise

**survived** | `lazy.el:217-222, 629-650`

lazy-box constructs a singleton list. The tag-only predicate also accepts ((lazy . 3) x). As an element of lazy-from-seq this enters the inner loop at line 637, then lazy-force tries (funcall 3) at line 83, violating the ordinary-list guarantee at lines 650-651 and in README.md. Test preservation through lazy-flatten and lazy-mapcat. Preserve genuine eager and forwarding boxes, especially tests 9-23. A shape check alone cannot distinguish every singleton lookalike.

## 10. Fractional counts can prevent termination

**survived** | `lazy.el:244-266, 529-536`

At 1.5 the drop counter goes 1.5, 0.5, -0.5 and keeps decreasing past zero. For lazy-take-nth on range 0..4 only (0) survives. On an infinite range requesting element two stalls. In contrast, recursive lazy-take clamps the negative remainder on reentry and emits two values. Reject fractional steps before traversal. Preserve negative integer clamping, review integral floats and check split-at, subseq and drop-last callers. Use a bounded read counter for regression tests.

## 11. Unsupported reduction arity discards arguments

**survived** | `lazy.el:364-376`

README.md and the docstring specify one or two rest arguments. With none, coll is nil and the reducer is called with no arguments. With seed 100, range 1..4 and an extra argument, cadr selects the range but has-initial is false, yielding 10 and silently losing 100. Check arity before forcing, retain &rest args and both documented forms. Test a failing input thunk, empty and singleton sequences and explicit nil seeds.

## API, victim sleeps and supplemental leads

All 72 named API entries match lazy.el. The 73rd entry is the lazy-by handler registered at line 680. Keep all signatures, aliases, shared promise behavior and the cl-gensym fallback. External consumers were not enumerated.

No sleep or timeout victim in the reviewed tests. Preserve repeated forces and both Makefile passes. Stage 1 recorded 60 tests per pass and ten successful runs with a 10.278 s median.

ci-wins.md proposes conditional cancellation. An isolated run saves nothing. The workflow and flake select six distinct Emacs builds. No deterministic saving or actions lock change.

From the ten pairs per arm in 10wh.md, recomputed geometric means and one-sided lower bounds are 4.5552x and 4.2074x for unfold, 1.5905x and 1.3717x for filter. Reject filter below threshold. Hold unfold pending independent execution and retry checks. Its mutable tail advances before lazy-unfold returns a memoized node, so interruption can append the same divisor again on retry. The sieve test at lines 479-491 checks 10000 values but does not cover interrupted forcing. Fixed AB order and memory retention remain untested.
