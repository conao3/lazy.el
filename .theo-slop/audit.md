# Stage 1 audit

Full review of lazy.el (794 lines) and test/lazy-test.el (535 lines), plus Makefile, flake.nix and the test workflow. Stage 1 findings require independent verification. No removal is authorized by this report.

No wholly vacuous ERT test, fixed sleep, victim-process delay, or confirmed dead compatibility path. Repeated forces test memoization. The public aliases and cl-gensym fallback have compatibility roles.

## 1. Taking zero masks negative drop

Weak assertion | `test/lazy-test.el:91`

The assertion can detect a construction error or a broken zero take. It cannot detect a wrong returned sequence because lazy-take short-circuits before forcing it. Taking two should yield (0 1).

## 2. Sorting hides the group order

Redundant operation | `test/lazy-test.el:459-463`

The keys already appear in order 0, 1, 2. Comparing directly checks the same groups and their order. Keep the nonnumeric-order coverage at lines 525-530.

## 3. Two commented reentrancy examples overlap executable coverage

Repeated example | `lazy.el:97-138`

The Scheme and Lisp examples mirror lazy-test-force-reentrant at test/lazy-test.el:36-48. Preserve the rationale for re-reading after thunk evaluation and the John Shutt attribution.

## 4. Repeat generators delay twice

Redundant wrapper | `lazy.el:469-476`

Both outer lazy forms return lazy-cons, which already delays evaluation of the element and tail. Verify first-force timing, retries and memoization for a stateful callback before simplifying.

## 5. Length walkers duplicate empty checks

Duplicated logic | `lazy.el:197-215`

Both functions special-case nil even though lazy-null accepts nil and the loops start at zero. Preserve the bound check before any read for zero-length requests.

## 6. Two reduction loops perform the same update

Duplicated logic | `lazy.el:364-392`

The initial accumulator and starting tail differ. Both branches then apply the same lazy-doseq update. Verify empty, singleton and explicit nil seeds separately.

## 7. Partition size checks are identical

Duplicated logic | `lazy.el:575-588`

Both public entry points validate n before calling lazy--partition. A shared check must still signal at construction, including for empty input.

## 8. The vector and string helper captures a constant index

Redundant binding | `lazy.el:737-745`

idx is bound to zero and used only to start helper. The recursive index i carries all subsequent state.

## 9. Ordinary list mistaken for a promise

Bug | `lazy.el:217-222, 629-650`

Evaluate (lazy-into-list (lazy-flatten (lazy-from-seq (list (quote ((lazy . 3) x)))))). Emacs 30.1 signals (invalid-function 3) instead of preserving the list. The tag check accepts a multi-element box with a non-callable thunk. Check valid shared forwarding boxes too.

## 10. Fractional counts can prevent termination

Bug | `lazy.el:244-266, 529-536`

(lazy-into-list (lazy-take-nth 1.5 (lazy-range 0 5))) yields (0). Subtracting one from 1.5 never reaches zero, so drop exhausts finite input and cannot produce a result for unbounded input. The same counter affects take. Reject fractional counts before traversal.

## 11. Unsupported reduction arity discards arguments

Bug | `lazy.el:364-376`

(lazy-reduce #'+ 0 (lazy-range 1 5) (quote extra)) returns 10. More than two rest arguments select the second as input and ignore both the seed and surplus arguments. Check arity before forcing any input.
