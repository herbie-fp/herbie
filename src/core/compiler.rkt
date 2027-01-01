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
         compile-patches
         compile-block
         compile-prog)

;; Interpreter taking a narrow IR
;; ```
;; <prog> ::= #(<thunk> ..+)
;; ```
;; Must also provide the input variables for the program(s)
;; as well as the indices of the roots to extract.
(define (make-progs-interpreter tvec rootvec args vregs)
  (define rootlen (vector-length rootvec))
  (define vregs-len (vector-length tvec))
  (define (compiled-prog args* [outputs (make-vector rootlen)])
    (vector-copy! args 0 args*)
    (for ([thunk (in-vector tvec)]
          [n (in-range vregs-len)])
      (vector-set! vregs n (thunk)))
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

;; This function:
;;   1) copies only nodes associated with provided vs - so, gets rid of useless nodes
;;   2) rewrites these nodes as fl-instructions
(define (block-for-compiler block vs vars args vregs [indices #f])
  (define out (make-dvector (block-length block)))
  (define (compile-node v recurse)
    (define idx (emit v recurse))
    (when indices
      (vector-set! indices (val-idx v) idx))
    idx)
  (define (emit v recurse)
    (match (val-def v)
      [(approx _ impl)
       (define reg (recurse impl))
       (if indices
           (dvector-add! out (lambda () (vector-ref vregs reg)))
           reg)]
      [(? symbol? n)
       (define idx (index-of vars n))
       (dvector-add! out (make-thunk (λ () (vector-ref args idx)) '() vregs))]
      [(literal value (app get-representation repr))
       (dvector-add! out (make-thunk (const (real->repr value repr)) '() vregs))]
      [(list (? array-impl?) args ...) (dvector-add! out (make-array-thunk (map recurse args) vregs))]
      [(list op args ...)
       (dvector-add! out (make-thunk (impl-info op 'fl) (map recurse args) vregs))]))
  (define roots (map (block-recurse block compile-node) vs))
  (values (dvector->vector out) roots))

;; Compile the originals and replacements together. Read replacements from
;; the unmodified point, even if they contain the site being replaced.
(define (compile-patches block vs)
  (define vars (block-vars block))
  (define args (make-vector (length vars)))
  (define regs (make-vector (block-length block)))
  (define indices (make-vector (block-length block)))
  (define-values (ops _) (block-for-compiler block vs vars args regs indices))
  (define baseline (make-vector (vector-length ops)))
  (define (reset! point)
    (vector-copy! args 0 point)
    (for ([op (in-vector ops)]
          [i (in-naturals)])
      (vector-set! regs i (op)))
    (vector-copy! baseline 0 regs 0 (vector-length ops)))
  (define (register v)
    (vector-ref indices (val-idx v)))
  (define (schedule refs)
    (define order
      (list->vector (sort (for/list ([i (in-hash-keys refs)])
                            (vector-ref indices i))
                          <)))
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
  (values reset! schedule register regs))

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
  (define-values (thunks roots) (block-for-compiler block vs vars args vregs))
  (define rootvec (list->vector roots))
  (timeline-push! 'compiler (block-tree-size block vs) (vector-length thunks))
  (make-progs-interpreter thunks rootvec args vregs))

;; Like `compile-progs`, but a single prog.
(define (compile-prog expr ctx)
  (define core (compile-progs (list expr) ctx))
  (define (compiled-prog . xs)
    (vector-ref (apply core xs) 0))
  compiled-prog)
