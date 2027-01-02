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

(define (make-thunk op argidxs regs)
  (match argidxs
    ['() op]
    [(list a) (λ () (op (vector-ref regs a)))]
    [(list a b) (λ () (op (vector-ref regs a) (vector-ref regs b)))]
    [(list a b c) (λ () (op (vector-ref regs a) (vector-ref regs b) (vector-ref regs c)))]
    [(list args ...)
     (define argv (list->vector args))
     (λ ()
       (apply op
              (for/list ([arg (in-vector argv)])
                (vector-ref regs arg))))]))

(define (make-array-thunk argidxs regs)
  (define argv (list->vector argidxs))
  (λ ()
    (for/vector #:length (vector-length argv)
                ([arg (in-vector argv)])
      (vector-ref regs arg))))

(define (array-impl? op)
  (define name (symbol->string op))
  (and (string-prefix? name "array<") (string-suffix? name ">")))

;; Block indices are registers, already in dependency order. An approx
;; needs its own register so patching it leaves its implementation intact.
(define (compile-instructions block vs)
  (define vars (block-vars block))
  (define args (make-vector (length vars)))
  (define regs (make-vector (block-length block)))
  (define ops (make-vector (block-length block)))
  (define reachable (block-reachable block vs))
  (define order
    (for/vector #:length (length reachable)
                ([v (in-list reachable)])
      (define i (val-idx v))
      (define op
        (match (unsafe-block-ref block i)
          [(approx _ impl) (lambda () (vector-ref regs impl))]
          [(? symbol? n)
           (define idx (index-of vars n))
           (lambda () (vector-ref args idx))]
          [(literal value (app get-representation repr)) (const (real->repr value repr))]
          [(cons (? array-impl?) children) (make-array-thunk children regs)]
          [(cons name children) (make-thunk (impl-info name 'fl) children regs)]))
      (vector-set! ops i op)
      i))
  (define (evaluate! point)
    (vector-copy! args 0 point)
    (for ([i (in-vector order)])
      (vector-set! regs i ((vector-ref ops i)))))
  (values evaluate! ops regs (vector-length order)))

;; Compile the originals and replacements together. Read replacements from
;; the unmodified point, even if they contain the site being replaced.
(define (compile-patches block vs)
  (define-values (evaluate! ops regs _) (compile-instructions block vs))
  (define baseline (make-vector (vector-length ops)))
  (define (reset! point)
    (evaluate! point)
    (vector-copy! baseline 0 regs))
  (define (schedule refs)
    (define order (list->vector (sort (hash-keys refs) <)))
    (define site (vector-ref order 0))
    (define (run! replacement)
      (define x (vector-ref baseline replacement))
      (define changed? (not (eqv? x (vector-ref regs site))))
      (when changed?
        (vector-set! regs site x)
        (for ([i (in-vector order 1)])
          (vector-set! regs i ((vector-ref ops i)))))
      changed?)
    (define (restore!)
      (for ([i (in-vector order)])
        (vector-set! regs i (vector-ref baseline i))))
    (values run! restore!))
  (values reset! schedule regs))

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
  (define-values (evaluate! _ regs size) (compile-instructions block vs))
  (define roots (list->vector (map val-idx vs)))
  (timeline-push! 'compiler (block-tree-size block vs) size)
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
