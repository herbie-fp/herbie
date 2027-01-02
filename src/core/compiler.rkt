#lang racket

(require "../syntax/syntax.rkt"
         "../syntax/types.rkt"
         "../syntax/platform.rkt"
         "../syntax/float.rkt"
         "../utils/timeline.rkt"
         "../utils/common.rkt"
         "../syntax/block.rkt")

(provide compile-progs
         compile-patches
         compile-block
         compile-prog)

(define (make-thunk op argidxs source)
  (match argidxs
    ['() op]
    [(list a)
     (define x (source a))
     (λ () (op (vector-ref x a)))]
    [(list a b)
     (define x (source a))
     (define y (source b))
     (λ () (op (vector-ref x a) (vector-ref y b)))]
    [(list a b c)
     (define x (source a))
     (define y (source b))
     (define z (source c))
     (λ () (op (vector-ref x a) (vector-ref y b) (vector-ref z c)))]
    [(list args ...)
     (define argv (list->vector args))
     (define sources (list->vector (map source args)))
     (λ ()
       (apply op
              (for/list ([arg (in-vector argv)]
                         [regs (in-vector sources)])
                (vector-ref regs arg))))]))

(define (make-array-thunk argidxs source)
  (define argv (list->vector argidxs))
  (define sources (list->vector (map source argidxs)))
  (λ ()
    (for/vector #:length (vector-length argv)
                ([arg (in-vector argv)]
                 [regs (in-vector sources)])
      (vector-ref regs arg))))

(define (array-impl? op)
  (define name (symbol->string op))
  (and (string-prefix? name "array<") (string-suffix? name ">")))

;; Block indices are registers, already in dependency order. An approx
;; needs its own register so patching it leaves its implementation intact.
(define (compile-instructions block order regs source)
  (define vars (block-vars block))
  (define ops
    (for/vector #:length (length order)
                ([i (in-list order)])
      (match (unsafe-block-ref block i)
        [(? symbol? n)
         (define idx (index-of vars n))
         (lambda (point) (vector-set! regs i (vector-ref point idx)))]
        [node
         (define op
           (match node
             [(approx _ impl)
              (define src (source impl))
              (lambda () (vector-ref src impl))]
             [(literal value (app get-representation repr)) (const (real->repr value repr))]
             [(cons (? array-impl?) children) (make-array-thunk children source)]
             [(cons name children) (make-thunk (impl-info name 'fl) children source)]))
         (lambda (_) (vector-set! regs i (op)))])))
  (lambda (point)
    (for ([op (in-vector ops)])
      (op point))
    regs))

;; Compile the originals and replacements together. Read replacements from
;; the unmodified point, even if they contain the site being replaced.
(define (compile-patches block vs)
  (define base (make-vector (block-length block)))
  (define evaluate
    (compile-instructions block (map val-idx (block-reachable block vs)) base (const base)))
  ;; Site machines run sequentially, so they can share scratch registers.
  (define scratch (make-vector (block-length block)))
  (define (compile-site refs)
    (define (source i)
      (if (hash-has-key? refs i) scratch base))
    (match-define (cons site ancestors) (sort (hash-keys refs) <))
    (define run (compile-instructions block ancestors scratch source))
    (lambda (x)
      (cond
        [(eqv? x (vector-ref base site)) base]
        [else
         (vector-set! scratch site x)
         (run #())])))
  (values evaluate compile-site))

(define (block-tree-size block vs)
  (define (tree-size v recurse)
    (define args (reap [sow] (expr-recurse (val-def v) sow)))
    (apply + 1 (map recurse args)))
  (apply + (map (block-recurse block tree-size) vs)))

;; Compiles a program of operator implementations into a procedure
;; that evaluates the program on a single input of representation values
;; returning representation values.
;; Translates a Herbie IR into a vector of thunks.
(define (compile-progs exprs ctx)
  (define-values (block vs) (progs->block exprs #:ctx ctx))
  (compile-block block vs))

(define (compile-block block vs)
  (define regs (make-vector (block-length block)))
  (define order (map val-idx (block-reachable block vs)))
  (define evaluate! (compile-instructions block order regs (const regs)))
  (define roots (list->vector (map val-idx vs)))
  (timeline-push! 'compiler (block-tree-size block vs) (length order))
  (lambda (point [outputs (make-vector (vector-length roots))])
    (evaluate! point)
    (for ([root (in-vector roots)]
          [i (in-naturals)])
      (vector-set! outputs i (vector-ref regs root)))
    outputs))

;; Like `compile-progs`, but a single prog.
(define (compile-prog expr ctx)
  (define core (compile-progs (list expr) ctx))
  (define (compiled-prog . xs)
    (vector-ref (apply core xs) 0))
  compiled-prog)
