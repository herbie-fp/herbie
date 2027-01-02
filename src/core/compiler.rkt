#lang racket

(require "../syntax/syntax.rkt"
         "../syntax/types.rkt"
         "../syntax/platform.rkt"
         "../syntax/float.rkt"
         "../utils/timeline.rkt"
         "../utils/common.rkt"
         "../utils/dvector.rkt"
         "../syntax/block.rkt")

(provide compile-progs
         compile-extensions
         compile-block
         compile-prog)

;; Interpreter taking a narrow IR
;; ```
;; <prog> ::= #(<thunk> ..+)
;; ```
;; Must also provide the input variables for the program(s)
;; as well as the indices of the roots to extract.
(define (run! tvec vregs start)
  (for ([thunk (in-vector tvec)]
        [n (in-naturals start)])
    (vector-set! vregs n (thunk))))

(define (make-progs-interpreter tvec rootvec args vregs)
  (define rootlen (vector-length rootvec))
  (define (compiled-prog args* [outputs (make-vector rootlen)])
    (vector-copy! args 0 args*)
    (run! tvec vregs 0)
    (for ([root (in-vector rootvec)]
          [i (in-naturals)])
      (vector-set! outputs i (vector-ref vregs root)))
    outputs)
  compiled-prog)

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

(define ((compile-node vars args vregs emit) v recurse)
  (match (val-def v)
    [(approx _ impl) (recurse impl)] ;; do not push, it is already compiled
    [(? symbol? n)
     (define idx (index-of vars n))
     (emit (λ () (vector-ref args idx)))]
    [(literal value (app get-representation repr)) (emit (const (real->repr value repr)))]
    [(list (? array-impl?) args ...) (emit (make-array-thunk (map recurse args) vregs))]
    [(list op args ...) (emit (make-thunk (impl-info op 'fl) (map recurse args) vregs))]))

(define (block-for-compiler block vs vars args vregs)
  (define out (make-dvector (block-length block)))
  (define (emit op)
    (dvector-add! out op))
  (define register (block-recurse block (compile-node vars args vregs emit)))
  (define roots (map register vs))
  (values (dvector->vector out) roots register))

;; Compile extensions before evaluating. After each call to evaluate, readers
;; return base values and extensions evaluate roots with one value replaced.
;; Extensions share scratch registers but never overwrite the base results.
(define (compile-extensions block vs)
  (define vars (block-vars block))
  (define args (make-vector (length vars)))
  (define regs (make-vector (* 2 (block-length block))))
  (define-values (ops _ register) (block-for-compiler block vs vars args regs))
  (define (evaluate point)
    (vector-copy! args 0 point)
    (run! ops regs 0))
  (define (compile-ref v)
    (define idx (register v))
    (lambda () (vector-ref regs idx)))
  (define input (vector-length ops))
  (define (compile-extension site refs roots)
    (define out (make-dvector (hash-count refs)))
    (define (emit op)
      (+ input 1 (dvector-add! out op)))
    (define compile (compile-node vars args regs emit))
    (define results (map (block-recurse-path site refs input register compile) roots))
    (define original (map register roots))
    (define before (register site))
    (define thunks (dvector->vector out))
    (lambda (x outputs)
      (define indices
        (cond
          [(eqv? x (vector-ref regs before)) original]
          [else
           (vector-set! regs input x)
           (run! thunks regs (add1 input))
           results]))
      (for ([idx (in-list indices)]
            [i (in-naturals)])
        (vector-set! outputs i (vector-ref regs idx)))))
  (values evaluate compile-extension compile-ref))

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
  (define vars (block-vars block))
  (define args (make-vector (length vars)))
  (define vregs (make-vector (block-length block)))
  (define-values (thunks roots _) (block-for-compiler block vs vars args vregs))
  (define rootvec (list->vector roots))
  (timeline-push! 'compiler (block-tree-size block vs) (vector-length thunks))
  (make-progs-interpreter thunks rootvec args vregs))

;; Like `compile-progs`, but a single prog.
(define (compile-prog expr ctx)
  (define core (compile-progs (list expr) ctx))
  (define (compiled-prog . xs)
    (vector-ref (apply core xs) 0))
  compiled-prog)
