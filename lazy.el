;;; lazy.el --- Lazy evaluation library              -*- lexical-binding: t; -*-

;; Copyright (C) 2018  chuntaro
;; Copyright (C) 2026  conao3

;; Author: chuntaro <chuntaro@sakura-games.jp>
;; Maintainer: conao3 <conao3@gmail.com>
;; URL: https://github.com/conao3/lazy.el
;; Package-Requires: ((emacs "25"))
;; Keywords: lisp, lazy
;; Version: 0.1.0

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Implementation of `SRFI 45' in Emacs Lisp and Sequence functions.
;;
;; SRFI 45
;; https://srfi.schemers.org/srfi-45/srfi-45.html
;; http://www.katch.ne.jp/~leque/translations/srfi-45/srfi-45j.html (Japanese)

;;; Code:

(require 'cl-lib)


;;; Primitives

(defun lazy-box (x)
  "Box X into a mutable container."
  (list x))

(defalias 'lazy-unbox #'car
  "Unbox a value from its container.")

(defalias 'lazy-setbox #'setcar
  "Set the value in a boxed container.")

(defmacro lazy (&rest body)
  "Create a lazy promise that will evaluate BODY when forced."
  `(lazy-box (cons 'lazy (lambda () ,@body))))

(defsubst lazy-eager (x)
  "Create an eager promise wrapping value X."
  (lazy-box (cons 'lazy-eager x)))

(defmacro lazy-delay (&rest body)
  "Delay evaluation of BODY until forced."
  `(lazy (lazy-eager (progn ,@body))))

(defun lazy--promise-content (promise)
  "Return the shared content of PROMISE."
  (unless (lazy-seq-p promise)
    (signal 'wrong-type-argument (list 'lazy-seq-p promise)))
  (let ((content (lazy-unbox promise)))
    (while (eq (car content) 'lazy--forward)
      (let ((next (cdr content)))
        (when (eq (car next) 'lazy--forward)
          (setcdr content (cdr next)))
        (setq content (cdr content))))
    (lazy-setbox promise content)
    content))

(defun lazy-force (promise)
  "Force evaluation of PROMISE and return its cached value.
An error during evaluation propagates to the caller.  A subsequent
force can retry the failed computation."
  (when promise
    (let ((content (lazy--promise-content promise)))
      (while (eq (car content) 'lazy)
        (let ((result (funcall (cdr content))))
          (setq content (lazy--promise-content promise)) ; *
          (unless (eq (car content) 'lazy-eager)         ; *
            (let ((next (lazy--promise-content result)))
              (when (eq next content)
                (error "Lazy promise returned itself"))
              (let ((inhibit-quit t))
                (setcar content (car next))
                (setcdr content (cdr next))
                (when (eq (car next) 'lazy)
                  (setcar next 'lazy--forward)
                  (setcdr next content)))))))
      (cdr content))))

;; (*) These two lines re-fetch and check the original promise in case
;;     evaluating the thunk caused it to be forced.  For an example
;;     where this happens, see reentrancy test 3 below.
;;
;;=========================================================================
;; Reentrancy test 3: due to John Shutt
;;
;; (define q
;;   (let ((count 5))
;;     (define (get-count) count)
;;     (define p (delay (if (<= count 0)
;;                          count
;;                          (begin (set! count (- count 1))
;;                                 (force p)
;;                                 (set! count (+ count 2))
;;                                 count))))
;;     (list get-count p)))
;; (define get-count (car q))
;; (define p (cadr q))
;;
;; (get-count)  ; =>   5
;; (force p)    ; =>   0
;; (get-count)  ; =>   10
;;
;; Emacs Lisp version:
;; (defvar q
;;   (let ((count 5))
;;     (cl-labels ((get-count () count))
;;       (let (p)
;;         (setq p (lazy-delay (if (<= count 0)
;;                                 count
;;                               (progn (setq count (- count 1))
;;                                      (lazy-force p)
;;                                      (setq count (+ count 2))
;;                                      count))))
;;         (list #'get-count p)))))
;; (defvar get-count (car q))
;; (defvar p (cadr q))
;;
;; (funcall get-count)                     ; =>   5
;; (lazy-force p)                            ; =>   0
;; (funcall get-count)                     ; =>   10


;;; Sequence functions

(defmacro lazy-cons (first rest)
  "Construct a lazy coll with FIRST element and REST sequence."
  `(lazy-delay (cons ,first ,rest)))

(defsubst lazy-nil ()
  "Return an empty sequence."
  (lazy-delay nil))

(defsubst lazy-null (coll)
  "Return t if COLL is empty."
  (null (lazy-force coll)))

(defsubst lazy-car (coll)
  "Return the first element of COLL."
  (car (lazy-force coll)))

(defsubst lazy-cdr (coll)
  "Return the rest of COLL after the first element."
  (cdr (lazy-force coll)))

(defalias 'lazy-empty #'lazy-nil
  "Alias for `lazy-nil'.")

(defalias 'lazy-empty-p #'lazy-null
  "Alias for `lazy-null'.")

(defalias 'lazy-first #'lazy-car
  "Alias for `lazy-car'.")

(defalias 'lazy-rest #'lazy-cdr
  "Alias for `lazy-cdr'.")

(defun lazy-append (&rest colls)
  "Append COLLS into a single lazy sequence."
  (lazy-concat (lazy-from-seq colls)))

(defmacro lazy-pop (coll)
  "Pop and return the first element of COLL, modifying COLL."
  (unless (symbolp coll)
    (error "COLL must be a symbol"))
  `(prog1 (lazy-car ,coll)
     (setq ,coll (lazy-cdr ,coll))))

(defun lazy-elt (n coll)
  "Return the Nth element of COLL (0-indexed)."
  (while (> n 0)
    (setq coll (lazy-cdr coll))
    (setq n (1- n)))
  (lazy-car coll))

(defun lazy-second (coll)
  "Return the second element of COLL."
  (lazy-car (lazy-cdr coll)))

(defun lazy-length (coll)
  "Return the length of COLL."
  (if (null coll)
      0
    (let ((len 0))
      (while (not (lazy-null coll))
        (setq len (1+ len)
              coll (lazy-cdr coll)))
      len)))

(defun lazy-bounded-length (n coll)
  "Return N if COLL has at least N items, else the count of COLL."
  (if (null coll)
      0
    (let ((len 0))
      (while (and (< len n) (not (lazy-null coll)))
        (setq len (1+ len)
              coll (lazy-cdr coll)))
      len)))

(defun lazy-seq-p (coll)
  "Return t if COLL is a lazy sequence."
  (and (consp coll)
       (consp (car coll))
       (memq (caar coll) '(lazy lazy-eager lazy--forward))
       t))

(defun lazy-do (function coll)
  "Apply FUNCTION to each element of COLL for side effects."
  (while (not (lazy-null coll))
    (funcall function (lazy-car coll))
    (setq coll (lazy-cdr coll))))

(defmacro lazy-doseq (spec &rest body)
  "Iterate over COLL in SPEC, executing BODY for each element."
  (declare (indent 1))
  `(lazy-do (lambda (,(car spec))
              ,@body)
            ,(cadr spec)))

(defun lazy-into-list (coll)
  "Convert COLL into a list."
  (let (list)
    (lazy-doseq (elt coll)
      (push elt list))
    (nreverse list)))

(defun lazy-take (n coll)
  "Take the first N elements from COLL."
  (when (< n 0) (setq n 0))
  (lazy
   (if (or (zerop n)
           (lazy-null coll))
       (lazy-nil)
     (lazy-cons (lazy-car coll)
                (lazy-take (1- n) (lazy-cdr coll))))))

(defun lazy-drop (n coll)
  "Drop the first N elements from COLL and return the rest."
  (when (< n 0) (setq n 0))
  (if (null coll)
      (lazy-nil)
    (lazy
     (while (not (or (lazy-null coll)
                     (zerop n)))
       (setq n (1- n))
       (setq coll (lazy-cdr coll)))
     (if (lazy-null coll)
         (lazy-nil)
       (lazy-cons (lazy-car coll) (lazy-cdr coll))))))

(defun lazy-take-while (pred coll)
  "Take the prefix of COLL accepted by PRED."
  (lazy
   (let ((node (lazy-force coll)))
     (if (and node (funcall pred (car node)))
         (lazy-cons (car node) (lazy-take-while pred (cdr node)))
       (lazy-nil)))))

(defun lazy-drop-while (pred coll)
  "Drop elements from COLL while PRED hold."
  (if (null coll)
      (lazy-nil)
    (lazy
     (while (and (not (lazy-null coll))
                 (funcall pred (lazy-car coll)))
       (setq coll (lazy-cdr coll)))
     (if (lazy-null coll)
         (lazy-nil)
       (lazy-cons (lazy-car coll)
                  (lazy-cdr coll))))))

(defun lazy-butlast (coll)
  "Return COLL without the last element."
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (let ((rest (lazy-cdr coll)))
       (if (lazy-null rest)
           (lazy-nil)
         (lazy-cons (lazy-car coll)
                    (lazy-butlast rest)))))))

(defun lazy-drop-last (n coll)
  "Drop the last N elements from COLL."
  (lazy
   (let ((ahead (lazy-drop n coll)))
     (cl-labels ((drop-helper (s a)
                   (lazy
                    (if (lazy-null a)
                        (lazy-nil)
                      (lazy-cons (lazy-car s)
                                 (drop-helper (lazy-cdr s)
                                              (lazy-cdr a)))))))
       (drop-helper coll ahead)))))

(defun lazy-take-last (n coll)
  "Take the last N elements from COLL.
Forcing the result reads all of COLL, which must be finite."
  (lazy (lazy-from-seq (last (lazy-into-list coll) n))))

(defun lazy-subseq (start end coll)
  "Return a subsequence of COLL from START to END."
  (when (or (< start 0) (and end (< end 0)))
    (error "Lazy-subseq: only non-negative indexes allowed for sequences"))
  (let ((coll-from-start (lazy-drop start coll)))
    (if end
        (lazy-take (- end start) coll-from-start)
      coll-from-start)))

(defun lazy-map (function coll)
  "Apply FUNCTION to each element of COLL, returning a new sequence."
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (lazy-cons (funcall function (lazy-car coll))
                (lazy-map function (lazy-cdr coll))))))

(defun lazy-mapcat (function coll)
  "Apply FUNCTION to each element of COLL and concatenate results."
  (lazy-flatten (lazy-map function coll)))

(defun lazy-mapn (function &rest colls)
  "Apply FUNCTION to elements from COLLS in parallel."
  (lazy
   (if (not (cl-every (lambda (x) (not (lazy-null x)))
                      colls))
       (lazy-nil)
     (lazy-cons (apply function (mapcar #'lazy-car colls))
                (apply #'lazy-mapn function (mapcar #'lazy-cdr colls))))))

(defun lazy-filter (pred coll)
  "Filter COLL to elements where PRED hold."
  (lazy
   (while (not (or (lazy-null coll)
                   (funcall pred (lazy-car coll))))
     (setq coll (lazy-cdr coll)))
   (if (lazy-null coll)
       (lazy-nil)
     (lazy-cons (lazy-car coll)
                (lazy-filter pred (lazy-cdr coll))))))

(defun lazy-remove (pred coll)
  "Remove elements from COLL where PRED hold."
  (lazy-filter (lambda (elt) (not (funcall pred elt)))
               coll))

(defun lazy-reduce (function &rest args)
  "Reduce COLL using FUNCTION with ARGS.
With 2 args: (lazy-reduce function coll)
With 3 args: (lazy-reduce function initial-value coll)"
  (let ((coll (if (= (length args) 1)
                  (car args)
                (cadr args)))
        (initial-value (if (= (length args) 1)
                           nil
                         (car args)))
        (has-initial (= (length args) 2)))
    (cond
     ((and (not has-initial) (lazy-null coll))
      (funcall function))
     ((and (not has-initial) (lazy-null (lazy-cdr coll)))
      (lazy-car coll))
     (has-initial
      (if (lazy-null coll)
          initial-value
        (let ((acc initial-value))
          (lazy-doseq (elt coll)
            (setq acc (funcall function acc elt)))
          acc)))
     (t
      (let ((acc (lazy-car coll)))
        (setq coll (lazy-cdr coll))
        (lazy-doseq (elt coll)
          (setq acc (funcall function acc elt)))
        acc)))))

(defun lazy-reduce-while (pred function initial-value coll)
  "Reduce COLL with FUNCTION from INITIAL-VALUE while PRED hold.
PRED receives each new accumulated value.  The first value it rejects
is returned."
  (if (lazy-null coll)
      initial-value
    (let ((acc initial-value))
      (catch 'lazy--break
        (lazy-doseq (elt coll)
          (setq acc (funcall function acc elt))
          (unless (funcall pred acc)
            (throw 'lazy--break nil))))
      acc)))

(defun lazy-find (pred coll &optional default)
  "Find the first element in COLL where PRED hold.
Return DEFAULT if not found."
  (catch 'lazy--break
    (lazy-doseq (elt coll)
      (when (funcall pred elt)
        (throw 'lazy--break elt)))
    default))

(defun lazy-concat (colls)
  "Concatenate a coll of COLLS into a single sequence."
  (lazy
   (if (lazy-null colls)
       (lazy-nil)
     (let ((first (lazy-car colls)))
       (if (lazy-null first)
           (lazy-concat (lazy-cdr colls))
         (lazy-cons (lazy-car first)
                    (lazy-concat (lazy-cons (lazy-cdr first)
                                            (lazy-cdr colls)))))))))

(defun lazy-interleave (&rest colls)
  "Interleave elements from COLLS."
  (lazy
   (while (and colls (lazy-null (car colls)))
     (pop colls))
   (if (null colls)
       (lazy-nil)
     (lazy-cons (lazy-car (car colls))
                (apply #'lazy-interleave
                       (append (cdr colls)
                               (list (lazy-cdr (car colls)))))))))

(defun lazy-interpose (separator coll)
  "Insert SEPARATOR between elements of COLL.
Reading the first result does not look ahead to the second input."
  (lazy
   (let ((node (lazy-force coll)))
     (if node
         (lazy-cons
          (car node)
          (lazy
           (if (lazy-null (cdr node))
               (lazy-nil)
             (lazy-cons separator
                        (lazy-interpose separator (cdr node))))))
       (lazy-nil)))))

(defun lazy-cycle (coll)
  "Repeat COLL infinitely or return an empty sequence if COLL is empty."
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (cl-labels ((cycle-helper (s)
                   (lazy
                    (if (lazy-null s)
                        (cycle-helper coll)
                      (lazy-cons (lazy-car s)
                                 (cycle-helper (lazy-cdr s)))))))
       (cycle-helper coll)))))

(defun lazy-repeat (x)
  "Create an infinite coll of X."
  (lazy (lazy-cons x (lazy-repeat x))))

(defun lazy-repeatedly (function)
  "Create an infinite coll by calling FUNCTION repeatedly."
  (lazy (lazy-cons (funcall function)
                   (lazy-repeatedly function))))

(defun lazy-iterate (function x)
  "Create an infinite sequence starting with X, then apply FUNCTION on demand."
  (lazy-cons x (lazy (lazy-iterate function (funcall function x)))))

(defun lazy-distinct (coll)
  "Remove duplicate elements from COLL."
  (let ((seen (make-hash-table :test 'equal)))
    (lazy-filter (lambda (elt)
                   (unless (gethash elt seen)
                     (puthash elt t seen)
                     t))
                 coll)))

(defun lazy-dedupe (coll)
  "Remove consecutive duplicate elements from COLL."
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (let ((first (lazy-car coll)))
       (lazy-cons first
                  (lazy-dedupe (lazy-drop-while
                                (lambda (x) (equal x first))
                                (lazy-cdr coll))))))))

(defun lazy-reductions (function initial-value coll)
  "Return successive reductions of COLL using FUNCTION.
The first element is INITIAL-VALUE, without forcing COLL."
  (lazy-cons
   initial-value
   (lazy
    (let ((node (lazy-force coll)))
      (if node
          (lazy-reductions function
                           (funcall function initial-value (car node))
                           (cdr node))
        (lazy-nil))))))

(defun lazy-split-at (n coll)
  "Split COLL at position N, returning (BEFORE . AFTER)."
  (cons (lazy-take n coll)
        (lazy-drop n coll)))

(defun lazy-split-with (pred coll)
  "Split COLL where PRED change from true to false."
  (cons (lazy-take-while pred coll)
        (lazy-drop-while pred coll)))

(defun lazy-map-indexed (function coll)
  "Apply FUNCTION to index and each element of COLL."
  (lazy-mapn function (lazy-range) coll))

(defun lazy-take-nth (n coll)
  "Take every Nth element from COLL."
  (when (< n 1) (error "N must be positive"))
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (lazy-cons (lazy-car coll)
                (lazy-take-nth n (lazy-drop n coll))))))

(defun lazy-some (pred coll)
  "Return the first truthy result of PRED applied to COLL elements."
  (catch 'lazy--break
    (lazy-doseq (elt coll)
      (let ((result (funcall pred elt)))
        (when result
          (throw 'lazy--break result))))
    nil))

(defun lazy-every (pred coll)
  "Return t if PRED hold for all elements of COLL."
  (not (lazy-some (lambda (x) (not (funcall pred x))) coll)))

(defun lazy-keep (function coll)
  "Apply FUNCTION to elements of COLL and keep non-nil results."
  (lazy
   (if (lazy-null coll)
       (lazy-nil)
     (let ((result (funcall function (lazy-car coll))))
       (if result
           (lazy-cons result (lazy-keep function (lazy-cdr coll)))
         (lazy-keep function (lazy-cdr coll)))))))

(defun lazy--partition (n coll keep-partial)
  "Partition COLL into lists of size N, keeping the rest if KEEP-PARTIAL."
  (lazy
   (let ((tail coll)
         (remaining n)
         node chunk)
     (while (and (> remaining 0) (setq node (lazy-force tail)))
       (push (car node) chunk)
       (setq tail (cdr node)
             remaining (1- remaining)))
     (if (and chunk (or keep-partial (zerop remaining)))
         (lazy-cons (nreverse chunk) (lazy--partition n tail keep-partial))
       (lazy-nil)))))

(defun lazy-partition (n coll)
  "Partition COLL into lists of size N, discarding any short final chunk.
N must be a positive integer."
  (unless (and (integerp n) (> n 0))
    (error "N must be a positive integer"))
  (lazy--partition n coll nil))

(defun lazy-partition-all (n coll)
  "Partition COLL into lists of size N, keeping any short final chunk.
N must be a positive integer."
  (unless (and (integerp n) (> n 0))
    (error "N must be a positive integer"))
  (lazy--partition n coll t))

(defun lazy--partition-keyed (coll)
  "Group consecutive key-value pairs in COLL by equal keys."
  (lazy
   (let ((node (lazy-force coll)))
     (if (not node)
         (lazy-nil)
       (let ((key (caar node))
             (tail (cdr node))
             (run (list (cdar node))))
         (while (and (setq node (lazy-force tail))
                     (equal key (caar node)))
           (push (cdar node) run)
           (setq tail (cdr node)))
         (lazy-cons (nreverse run) (lazy--partition-keyed tail)))))))

(defun lazy-partition-by (function coll)
  "Group consecutive elements of COLL whose FUNCTION results are equal.
Return each run as a list.  Finding its end can force one element
of the next run, whose key is reused."
  (lazy--partition-keyed
   (lazy-map (lambda (elt) (cons (funcall function elt) elt)) coll)))

(defun lazy-group-by (function coll)
  "Group elements of COLL by the result of FUNCTION.
Return an alist of (key . list-of-elements) in order of first key
appearance."
  (let ((groups (make-hash-table :test 'equal))
        result)
    (lazy-doseq (elt coll)
      (let* ((key (funcall function elt))
             (group (gethash key groups)))
        (if group
            (push elt (cdr group))
          (setq group (list key elt))
          (puthash key group groups)
          (push group result))))
    (dolist (group result)
      (setcdr group (nreverse (cdr group))))
    (nreverse result)))

(defun lazy--flatten (coll nested)
  "Flatten COLL one level, starting with the elements of NESTED."
  (lazy
   (let ((outer coll)
         (inner nested)
         outer-node inner-node)
     (while (and (not (setq inner-node (lazy-force inner)))
                 (setq outer-node (lazy-force outer))
                 (lazy-seq-p (car outer-node)))
       (setq inner (car outer-node)
             outer (cdr outer-node)))
     (cond
      (inner-node
       (lazy-cons (car inner-node)
                  (lazy--flatten outer (cdr inner-node))))
      (outer-node
       (lazy-cons (car outer-node)
                  (lazy--flatten (cdr outer-node) nil)))
      (t (lazy-nil))))))

(defun lazy-flatten (coll)
  "Flatten one level of nested lazy sequences in COLL.
Other elements, including ordinary lists, are returned unchanged."
  (lazy--flatten coll nil))

;; `cl-loop' support
;;
;; (cl-loop repeat 10 for i lazy-by (lazy-primes) collect i)
;; => (2 3 5 7 11 13 17 19 23 29)

(defvar cl--loop-args)

(defun lazy--advance-for (state)
  "Advance STATE to the next element and return non-nil on success."
  (let ((node (lazy-force (cdr state))))
    (when node
      (setcar state (car node))
      (setcdr state (cdr node))
      t)))

(defun lazy--handle-loop-for (var)
  "Support `lazy-by' in `cl-loop' for VAR."
  (let ((coll (pop cl--loop-args))
        (state (funcall (if (fboundp 'gensym) 'gensym 'cl-gensym)
                        "lazy--loop-state")))
    (setf cl--loop-args
          (append `(with ,state = (cons nil ,coll)
                    while (lazy--advance-for ,state)
                    for ,var in ,state by #'identity)
                  cl--loop-args))))

(put 'lazy-by 'cl-loop-for-handler 'lazy--handle-loop-for)


;;;
;;; Sequence generators

(defun lazy-range (&optional start end step)
  "Create a lazy sequence from START toward the exclusive END by STEP.
START and STEP default to 0 and 1.  A nil END makes the sequence
unbounded.  A bounded range requires a nonzero STEP."
  (setq start (or start 0)
        step (or step 1))
  (when (and end (zerop step))
    (error "Step must be nonzero for a bounded range"))
  (lazy
   (if (and end (if (< step 0) (<= start end) (>= start end)))
       (lazy-nil)
     (lazy-cons start (lazy-range (+ start step) end step)))))

(defun lazy--prime-p (n primes)
  "Return t if no element of PRIMES up to the square root of N divides N.
PRIMES is an ascending lazy sequence of the primes below N."
  (let ((prime t)
        divisor)
    (while (and prime
                (setq divisor (lazy-car primes))
                (<= (* divisor divisor) n))
      (setq prime (/= 0 (% n divisor))
            primes (lazy-cdr primes)))
    prime))

(defun lazy-primes ()
  "Return an infinite lazy coll of prime numbers."
  (let (primes)
    (setq primes
          (lazy-cons 2 (lazy-filter (lambda (n) (lazy--prime-p n primes))
                                    (lazy-range 3 nil 2))))))

(defun lazy-fibonacci ()
  "Return an infinite lazy coll of Fibonacci numbers."
  (lazy
   (cl-labels ((rec (a b)
                 (lazy-cons (+ a b)
                            (rec b (+ a b)))))
     (lazy-cons 0 (lazy-cons 1 (rec 0 1))))))

(defun lazy-from-seq (seq &optional pred)
  "Convert SEQ to a lazy sequence.
SEQ can be any sequence type (list, vector, string, etc.).
If PRED is provided, take elements while PRED holds."
  (let ((coll (cl-typecase seq
                (list
                 (if (null seq)
                     (lazy-nil)
                   (lazy-cons (car seq)
                              (lazy-from-seq (cdr seq)))))
                (t
                 (let ((len (length seq))
                       (idx 0))
                   (lazy
                    (cl-labels ((helper (i)
                                  (if (>= i len)
                                      (lazy-nil)
                                    (lazy-cons (elt seq i)
                                               (helper (1+ i))))))
                      (helper idx))))))))
    (if pred
        (lazy-take-while pred coll)
      coll)))

(defun lazy-unfold (function seed)
  "Return an infinite lazy coll using FUNCTION and SEED.
FUNCTION takes a seed and returns (value . next-seed) or nil to stop."
  (lazy
   (let ((result (funcall function seed)))
     (if (null result)
         (lazy-nil)
       (lazy-cons (car result)
                  (lazy-unfold function (cdr result)))))))

(defun lazy-random (&optional limit)
  "Return an infinite lazy coll of random numbers.
If LIMIT is provided, returns random integers in [0, LIMIT).
Otherwise returns random floats in [0.0, 1.0)."
  (if limit
      (lazy-repeatedly (lambda () (random limit)))
    (lazy-repeatedly (lambda () (/ (float (random 1000000)) 1000000.0)))))

(defun lazy-powers (base &optional start)
  "Return an infinite lazy coll of powers of BASE.
START defaults to 0, so the coll is: BASE^0, BASE^1, BASE^2, ..."
  (lazy-iterate (lambda (x) (* x base))
                (expt base (or start 0))))

(defun lazy-lines (file)
  "Return a lazy sequence of lines from the beginning of FILE.
Use the visiting buffer and preserve its point and narrowing."
  (let ((buffer (find-file-noselect file)))
    (lazy-unfold
     (lambda (position)
       (with-current-buffer buffer
         (save-excursion
           (save-restriction
             (widen)
             (goto-char position)
             (unless (eobp)
               (let ((line (buffer-substring-no-properties
                            (point) (line-end-position))))
                 (forward-line 1)
                 (cons line (point))))))))
     1)))


(provide 'lazy)
;;; lazy.el ends here
