#lang racket

(require math/flonum
         "../syntax/float.rkt"
         "../syntax/types.rkt"
         "programs.rkt"
         "compiler.rkt")

(provide in-pcontext
         mk-pcontext
         for/pcontext
         pcontext?
         pcontext-points
         split-pcontext
         pcontext-append
         pcontext-length
         errors
         block-errors
         block-eval
         exprs-errors
         errors-score)

;; pcontexts are Herbie's standard data structure for storing
;; ground-truth information. They contain 1) a set of sampled input
;; points; and 2) a ground-truth output for each input.

(struct pcontext (points exacts) #:prefab)

(define (in-pcontext pcontext)
  (in-parallel (in-vector (pcontext-points pcontext)) (in-vector (pcontext-exacts pcontext))))

(define (pcontext-length pcontext)
  (vector-length (pcontext-points pcontext)))

(define/contract (mk-pcontext points exacts)
  (-> (non-empty-listof vector?) (non-empty-listof any/c) pcontext?)
  (pcontext (list->vector points) (list->vector exacts)))

(define-syntax-rule (for/pcontext ([(pt ex) pcontext] other ...) body ...)
  (let-values ([(pts* exs*)
                (for/lists (pts* exs*) ([(pt ex) (in-pcontext pcontext)] other ...) body ...)])
    (mk-pcontext pts* exs*)))

(define (split-pcontext pctx num-a num-b)
  (match-define (pcontext pts exs) pctx)
  (unless (= (+ num-a num-b) (vector-length pts))
    (error 'split-pcontext
           "Cannot split pcontext of size ~a into ~a and ~a"
           (vector-length pts)
           num-a
           num-b))
  (define-values (pts-a pts-b) (vector-split-at pts num-a))
  (define-values (exs-a exs-b) (vector-split-at exs num-a))
  (values (pcontext pts-a exs-a) (pcontext pts-b exs-b)))

(define (pcontext-append pctx1 pctx2)
  (pcontext (vector-append (pcontext-points pctx1) (pcontext-points pctx2))
            (vector-append (pcontext-exacts pctx1) (pcontext-exacts pctx2))))

;; Herbie's standard error measure is the average bits of error across
;; all points in a pcontext.

(define (errors-score e)
  (/ (flvector-sum e) (flvector-length e)))

(define (errors expr pcontext ctx)
  (first (exprs-errors (list expr) pcontext ctx)))

(define (exprs-errors exprs pcontext ctx)
  (define fn (compile-progs exprs ctx))
  (define num-exprs (length exprs))
  (generate-errors fn pcontext (context-repr ctx) num-exprs))

(define (block-errors block vs pcontext)
  (match vs
    ['() '()]
    [(cons v _) (generate-errors (compile-block block vs) pcontext (block-repr-of v) (length vs))]))

(module+ test
  (require rackunit
           "../syntax/block.rkt")
  (define empty-block (block-empty (context '() #f '())))
  (check-equal? (block-errors empty-block '() (mk-pcontext '(#()) '(1.0))) '()))

(define (block-eval block vs pcontext)
  (define fn (compile-block block vs))
  (define num-exprs (length vs))
  (define num-points (pcontext-length pcontext))
  (define results (build-vector num-exprs (lambda (_) (make-vector num-points))))
  (for ([point (in-vector (pcontext-points pcontext))]
        [pidx (in-naturals)])
    (for ([out (in-vector (fn point))]
          [result (in-vector results)])
      (vector-set! result pidx out)))
  results)

(define (generate-errors fn pcontext repr num-exprs)
  (define error-bits (repr-error repr))
  (define invalid-bits (real->double-flonum (representation-total-bits repr)))
  (define num-points (pcontext-length pcontext))
  (define results (build-vector num-exprs (lambda (_) (make-flvector num-points invalid-bits))))
  (for ([point (in-vector (pcontext-points pcontext))]
        [exact (in-vector (pcontext-exacts pcontext))]
        [pidx (in-naturals)])
    (define outs (fn point))
    ;; Adjacent rewrites often round to the same value. Start empty since
    ;; even matching the exact value can have nonzero error (arrays, NaNs).
    (for/fold ([prev #f]
               [bits #f])
              ([out (in-vector outs)]
               [result (in-vector results)])
      (define err-bits
        (if (and bits (eqv? out prev))
            bits
            (error-bits out exact)))
      (flvector-set! result pidx err-bits)
      (values out err-bits)))
  (vector->list results))
