<p align="center"><img src="docs/assets/banner.png" alt="lazy.el: Lazy sequences and lazy evaluation for Emacs Lisp, originally by chuntaro" width="880"></p>
<p align="center"><strong>Lazy sequences and lazy evaluation for Emacs Lisp, originally by chuntaro</strong></p>
<p align="center"><a href="https://github.com/conao3/lazy.el/actions/workflows/test.yml"><img src="https://github.com/conao3/lazy.el/actions/workflows/test.yml/badge.svg?branch=master" alt="CI"></a> <a href="https://elispore.conao3.com/?q=repo:conao3/lazy.el"><img src="https://img.shields.io/static/v1?label=elispore&amp;message=lazy.el&amp;color=c96442" alt="Elispore"></a> <a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/lazy.el" alt="License"></a> <a href="lazy.el"><img src="https://img.shields.io/badge/Emacs-25%2B-7F5AB6" alt="Emacs 25+"></a> <a href="https://github.com/conao3/lazy.el/stargazers"><img src="https://img.shields.io/github/stars/conao3/lazy.el?style=flat" alt="GitHub stars"></a></p>
<p align="center"><a href="#quick-start">Quick start</a> | <a href="#examples">Examples</a> | <a href="#api-overview">API overview</a> | <a href="#license">License</a></p>
<h1>lazy.el</h1>

Standard Emacs Lisp list pipelines allocate full intermediate lists at every `mapcar` and `seq-filter` step, and cannot represent unbounded streams cleanly. `lazy.el` implements [SRFI 45](https://srfi.schemers.org/srfi-45/srfi-45.html) memoized promises alongside Clojure-style data-last lazy sequences for Emacs 25+. Elements are computed on demand and cached on first force, so you can compose infinite streams and stop as soon as enough results are realized.

Originally written by chuntaro.

## Quick start

`lazy.el` is available on MELPA (requires Emacs 25+).

```elisp
;; with use-package
(use-package lazy
  :ensure t)

;; or with leaf
(leaf lazy :ensure t)

;; or interactively: M-x package-install RET lazy RET
```

Evaluate a lazy pipeline over an infinite sequence of primes:

```elisp
(require 'lazy)

;; First 10 primes greater than 100
(lazy-into-list
 (lazy-take 10
            (lazy-filter (lambda (n) (> n 100))
                         (lazy-primes))))
;; => (101 103 107 109 113 127 131 137 139 149)
```

## Examples

### Before: eager lists with a fixed upper bound

```elisp
;; Allocates intermediate lists for range, filter, and mapcar up front
(seq-take
 (mapcar (lambda (n) (* n n))
         (seq-filter #'cl-oddp (number-sequence 1 10000)))
 5)
;; => (1 9 25 49 81)
```

### After: lazy data-last pipeline over an infinite stream

```elisp
(require 'subr-x) ; thread-last

;; Computes only the first 5 odd squares from an unbounded range
(thread-last (lazy-range 1)
  (lazy-filter #'cl-oddp)
  (lazy-map (lambda (n) (* n n)))
  (lazy-take 5)
  (lazy-into-list))
;; => (1 9 25 49 81)
```

### `cl-loop` integration and SRFI 45 promises

```elisp
(require 'cl-lib)

;; Traverse any lazy sequence directly in cl-loop
(cl-loop for x lazy-by (lazy-fibonacci)
         repeat 8
         collect x)
;; => (0 1 1 2 3 5 8 13)

;; Memoized promise: body runs once on first lazy-force
(let ((p (lazy-delay (+ 20 22))))
  (list (lazy-force p) (lazy-force p)))
;; => (42 42)
```

## API overview

| Category | Key functions and forms |
| --- | --- |
| Promises (SRFI 45) | `lazy`, `lazy-delay`, `lazy-force` |
| Constructors | `lazy-range`, `lazy-primes`, `lazy-fibonacci`, `lazy-iterate`, `lazy-repeat`, `lazy-cycle` |
| Transformations | `lazy-map`, `lazy-filter`, `lazy-take`, `lazy-drop`, `lazy-take-while`, `lazy-drop-while` |
| Reductions | `lazy-into-list`, `lazy-reduce`, `lazy-each`, `lazy-first`, `lazy-rest` |
| Loop integration | `cl-loop` `lazy-by` clause |

See [docs/api.md](docs/api.md) for the complete function catalog, signatures, `cl-loop` examples, and low-level primitives.

## License

Licensed under the GNU General Public License v3.0. See [LICENSE](LICENSE) for details.
