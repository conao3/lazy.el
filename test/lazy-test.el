;;; -*- lexical-binding: t; -*-

;; $ cd /path/to/lazy.el
;; $ emacs -L . --batch -l ert -l test/lazy-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'lazy)

(ert-deftest lazy-test-force-shared-retry ()
  (let* ((runs 0)
         (inner (lazy-delay
                  (if (= (cl-incf runs) 1)
                      (error "Retry")
                    runs)))
         (first (lazy inner))
         (second (lazy inner)))
    (should (= runs 0))
    (should-error (lazy-force first))
    (should (lazy-seq-p inner))
    (should (= (lazy-force second) 2))
    (should (= (lazy-force first) 2))
    (should (= (lazy-force inner) 2))
    (should (= runs 2))))

(ert-deftest lazy-test-force-nil-and-invalid-return ()
  (let* ((runs 0)
         (promise (lazy-delay (cl-incf runs) nil))
         (invalid (lazy (when (> runs 1) (lazy-eager 'recovered)))))
    (should-not (lazy-force promise))
    (should-not (lazy-force promise))
    (should (= runs 1))
    (should-error (lazy-force invalid) :type 'wrong-type-argument)
    (cl-incf runs)
    (should (eq (lazy-force invalid) 'recovered))))

(ert-deftest lazy-test-force-reentrant ()
  (let ((count 5)
        promise)
    (setq promise
          (lazy-delay
            (if (<= count 0)
                count
              (cl-decf count)
              (lazy-force promise)
              (cl-incf count 2))))
    (should (= (lazy-force promise) 0))
    (should (= (lazy-force promise) 0))
    (should (= count 10))))

(ert-deftest lazy-test-force-circular-return ()
  (let (first second)
    (setq first (lazy second)
          second (lazy first))
    (should-error (lazy-force first))
    (should-error (lazy-force second))))

(ert-deftest lazy-test-force-long-chain ()
  (let ((max-lisp-eval-depth 800)
        (promise (lazy-eager 'done)))
    (dotimes (_ 10000)
      (let ((next promise))
        (setq promise (lazy next))))
    (should (eq (lazy-force promise) 'done))))

(ert-deftest lazy-test-loop-finite-and-lazy ()
  (should-not (cl-loop for x lazy-by (lazy-nil) collect x))
  (should (equal (cl-loop repeat 4
                          for x lazy-by (lazy-from-seq '(nil 1))
                          and y from 3
                          collect (list x y))
                 '((nil 3) (1 4))))
  (let* ((runs 0)
         (coll (lazy-repeatedly (lambda () (cl-incf runs)))))
    (should-not (cl-loop repeat 0 for x lazy-by coll collect x))
    (should (= runs 0))
    (should (equal (cl-loop repeat 2 for x lazy-by coll collect x)
                   '(1 2)))
    (should (= runs 2))))

(ert-deftest lazy-test-range-bounds ()
  (should (equal (lazy-into-list (lazy-range 0 5 2)) '(0 2 4)))
  (should (equal (lazy-into-list (lazy-range 5 0 -2)) '(5 3 1)))
  (should (lazy-null (lazy-range 0 5 -2)))
  (should-error (lazy-range 0 5 0)))

(ert-deftest lazy-test-error-check ()
  (should (null (lazy-into-list (lazy-range 10 5))))

  (should (null (lazy-into-list (lazy-take -1 (lazy-range)))))

  (should (null (lazy-into-list (lazy-take 0 (lazy-drop -1 (lazy-range))))))

  (should (lazy-seq-p (lazy-range)))

  (should (null (lazy-seq-p [1]))))

(ert-deftest lazy-test-append ()
  (should (equal (lazy-into-list (lazy-append (lazy-take 3 (lazy-range)) (lazy-take 3 (lazy-range))))
                 '(0 1 2 0 1 2)))

  (should (equal (lazy-into-list (lazy-take 6 (lazy-append (lazy-range 0 3) (lazy-range))))
                 '(0 1 2 0 1 2)))

  (should (equal (lazy-into-list (lazy-append))
                 nil)))

(ert-deftest lazy-test-pop ()
  (should (equal (let ((r (lazy-range))) (list (lazy-pop r) (lazy-pop r) (lazy-pop r)))
                 '(0 1 2))))

(ert-deftest lazy-test-bounded-length ()
  (should (= (lazy-bounded-length 10 (lazy-range 0 5))
             5))
  (should (= (lazy-bounded-length 10 (lazy-range 0 15))
             10))
  (should (= (lazy-bounded-length 5 (lazy-range))
             5)))

(ert-deftest lazy-test-subseq ()
  (should (equal (lazy-into-list (lazy-subseq 5 10 (lazy-range)))
                 '(5 6 7 8 9))))

(ert-deftest lazy-test-mapn ()
  (should (equal (lazy-into-list (lazy-take 10 (lazy-mapn #'string
                                                     (lazy-range ?A)
                                                     (lazy-range ?a)
                                                     (lazy-range ?0))))
                 '("Aa0" "Bb1" "Cc2" "Dd3" "Ee4" "Ff5" "Gg6" "Hh7" "Ii8" "Jj9"))))

(ert-deftest lazy-test-concat ()
  (should (equal (lazy-into-list (lazy-take 6 (lazy-concat (lazy-cons (lazy-range 0 3)
                                                                  (lazy-cons (lazy-range 10 13)
                                                                            (lazy-nil))))))
                 '(0 1 2 10 11 12))))

(ert-deftest lazy-test-interleave ()
  (should (equal (lazy-into-list (lazy-take 6 (lazy-interleave (lazy-range 0 3)
                                                          (lazy-range 10 13))))
                 '(0 10 1 11 2 12))))

(ert-deftest lazy-test-cycle ()
  (should (lazy-null (lazy-cycle (lazy-nil))))
  (should (equal (lazy-into-list (lazy-take 10 (lazy-cycle (lazy-range 0 3))))
                 '(0 1 2 0 1 2 0 1 2 0))))

(ert-deftest lazy-test-repeat ()
  (should (equal (lazy-into-list (lazy-take 5 (lazy-repeat 42)))
                 '(42 42 42 42 42))))

(ert-deftest lazy-test-repeatedly ()
  (let ((counter 0))
    (should (equal (lazy-into-list (lazy-take 5 (lazy-repeatedly (lambda () (setq counter (1+ counter))))))
                   '(1 2 3 4 5)))))

(ert-deftest lazy-test-iterate ()
  (should (equal (lazy-into-list (lazy-take 5 (lazy-iterate (lambda (x) (* x 2)) 1)))
                 '(1 2 4 8 16))))

(ert-deftest lazy-test-distinct ()
  (should (equal (lazy-into-list (lazy-distinct (lazy-cons 1 (lazy-cons 2 (lazy-cons 1 (lazy-cons 3 (lazy-cons 2 (lazy-nil))))))))
                 '(1 2 3))))

(ert-deftest lazy-test-dedupe ()
  (should (equal (lazy-into-list (lazy-dedupe (lazy-cons 1 (lazy-cons 1 (lazy-cons 2 (lazy-cons 2 (lazy-cons 3 (lazy-nil))))))))
                 '(1 2 3))))

(ert-deftest lazy-test-reduce ()
  (should (= (lazy-reduce #'+ 0 (lazy-range 1 5))
             10))
  (should (= (lazy-reduce #'+ (lazy-range 1 5))
             10))
  (should (= (lazy-reduce #'+ (lazy-cons 42 (lazy-nil)))
             42)))

(ert-deftest lazy-test-reductions ()
  (should (equal (lazy-into-list (lazy-reductions #'+ 0 (lazy-range 1 5)))
                 '(0 1 3 6 10))))

(ert-deftest lazy-test-split-at ()
  (let ((result (lazy-split-at 5 (lazy-range 0 10))))
    (should (equal (lazy-into-list (car result))
                   '(0 1 2 3 4)))
    (should (equal (lazy-into-list (cdr result))
                   '(5 6 7 8 9)))))

(ert-deftest lazy-test-split-with ()
  (let ((result (lazy-split-with (lambda (x) (< x 5)) (lazy-range 0 10))))
    (should (equal (lazy-into-list (car result))
                   '(0 1 2 3 4)))
    (should (equal (lazy-into-list (cdr result))
                   '(5 6 7 8 9)))))

(ert-deftest lazy-test-map-indexed ()
  (should (equal (lazy-into-list (lazy-take 3 (lazy-map-indexed (lambda (i x) (list i x))
                                                           (lazy-range 10 15))))
                 '((0 10) (1 11) (2 12)))))

(ert-deftest lazy-test-take-nth ()
  (should (equal (lazy-into-list (lazy-take-nth 2 (lazy-range 0 10)))
                 '(0 2 4 6 8))))

(ert-deftest lazy-test-some ()
  (should (equal (lazy-some (lambda (x) (and (> x 5) x)) (lazy-range 0 10))
                 6))
  (should (null (lazy-some (lambda (x) (> x 100)) (lazy-range 0 10)))))

(ert-deftest lazy-test-every ()
  (should (lazy-every (lambda (x) (>= x 0)) (lazy-range 0 10)))
  (should (null (lazy-every (lambda (x) (< x 5)) (lazy-range 0 10)))))

(ert-deftest lazy-test-keep ()
  (should (equal (lazy-into-list (lazy-keep (lambda (x) (and (cl-evenp x) x))
                                      (lazy-range 0 10)))
                 '(0 2 4 6 8))))

(ert-deftest lazy-test-partition ()
  (should (equal (lazy-into-list (lazy-partition 3 (lazy-range 0 10)))
                 '((0 1 2) (3 4 5) (6 7 8))))
  (should (equal (lazy-into-list (lazy-partition 2 (lazy-range 0 5)))
                 '((0 1) (2 3)))))

(ert-deftest lazy-test-partition-by ()
  (should (equal (lazy-into-list (lazy-partition-by (lambda (x) (< x 5))
                                              (lazy-range 0 10)))
                 '((0 1 2 3 4) (5 6 7 8 9))))
  (should (equal (lazy-into-list (lazy-partition-by (lambda (x) (cl-evenp x))
                                              (lazy-cons 0 (lazy-cons 2 (lazy-cons 1 (lazy-cons 3 (lazy-cons 4 (lazy-nil))))))))
                 '((0 2) (1 3) (4)))))

(ert-deftest lazy-test-flatten ()
  (should (equal (lazy-into-list (lazy-flatten (lazy-cons (lazy-range 0 3)
                                                     (lazy-cons (lazy-range 3 6)
                                                               (lazy-nil)))))
                 '(0 1 2 3 4 5)))
  (should (equal (lazy-into-list (lazy-flatten (lazy-cons 1
                                                     (lazy-cons (lazy-cons 2 (lazy-cons 3 (lazy-nil)))
                                                               (lazy-cons 4 (lazy-nil))))))
                 '(1 2 3 4))))

(ert-deftest lazy-test-second ()
  (should (= (lazy-second (lazy-range 10 20))
             11)))

(ert-deftest lazy-test-mapcat ()
  (should (equal (lazy-into-list (lazy-take 6 (lazy-mapcat (lambda (x) (lazy-range x (+ x 2)))
                                                       (lazy-range 0 3))))
                 '(0 1 1 2 2 3))))

(ert-deftest lazy-test-interpose ()
  (should (equal (lazy-into-list (lazy-interpose :sep (lazy-range 0 3)))
                 '(0 :sep 1 :sep 2))))

(ert-deftest lazy-test-butlast ()
  (should (equal (lazy-into-list (lazy-butlast (lazy-range 0 5)))
                 '(0 1 2 3))))

(ert-deftest lazy-test-drop-last ()
  (should (equal (lazy-into-list (lazy-drop-last 2 (lazy-range 0 5)))
                 '(0 1 2))))

(ert-deftest lazy-test-take-last ()
  (should (equal (lazy-into-list (lazy-take-last 2 (lazy-range 0 5)))
                 '(3 4))))

(ert-deftest lazy-test-group-by ()
  (should (equal (sort (lazy-group-by (lambda (x) (mod x 3))
                                      (lazy-range 0 10))
                       (lambda (a b) (< (car a) (car b))))
                 '((0 . (0 3 6 9)) (1 . (1 4 7)) (2 . (2 5 8))))))

(ert-deftest lazy-test-from-seq ()
  (should (equal (lazy-into-list (lazy-from-seq '(1 2 3)))
                 '(1 2 3)))
  (should (equal (lazy-into-list (lazy-from-seq [1 2 3]))
                 '(1 2 3)))
  (should (equal (lazy-into-list (lazy-from-seq "abc"))
                 '(?a ?b ?c)))
  (should (equal (lazy-into-list (lazy-from-seq '(1 2 3 4 5) (lambda (x) (< x 4))))
                 '(1 2 3)))
  (should (equal (lazy-into-list (lazy-from-seq [10 20 30 40] (lambda (x) (< x 35))))
                 '(10 20 30)))
  (should (equal (lazy-into-list (lazy-from-seq "hello" (lambda (c) (not (eq c ?l)))))
                 '(?h ?e))))
