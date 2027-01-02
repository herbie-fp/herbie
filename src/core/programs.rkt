#lang racket

(require "../utils/common.rkt"
         "../syntax/syntax.rkt"
         "../syntax/platform.rkt"
         "../syntax/types.rkt"
         "../syntax/block.rkt")

(provide expr?
         spec-prog?
         impl-prog?
         block-repr-of
         replace-expression
         block-replace-expression!
         block-replace-subexpr
         block-substitution
         replace-vars)

;; Programs are just lisp lists plus atoms

(define expr? (or/c list? symbol? boolean? real? literal? approx?))

(define (block-repr-of v)
  (define block (val-block v))
  (define var-reprs (map cons (block-vars block) (block-var-reprs block)))
  (let loop ([v v])
    (match (val-def v)
      [(literal val precision) (get-representation precision)]
      [(? symbol? node) (dict-ref var-reprs node)]
      [(approx _ impl) (loop impl)]
      [(list op args ...) (impl-info op 'otype)])))

;; Is the expression in LSpec (real expressions)?
(define (spec-prog? expr)
  (match expr
    [(? symbol?) #t]
    [(? number?) #t]
    [(list 'if cond ift iff) (and (spec-prog? cond) (spec-prog? ift) (spec-prog? iff))]
    [(list (? operator-exists?) args ...) (andmap spec-prog? args)]
    [_ #f]))

;; Is the expression in LImpl (floating-point implementations)?
(define (impl-prog? expr)
  (match expr
    [(? symbol?) #t]
    [(? literal?) #t]
    [(approx spec impl) (and (spec-prog? spec) (impl-prog? impl))]
    [(list (? impl-exists?) args ...) (andmap impl-prog? args)]
    [_ #f]))

(define (replace-vars dict expr)
  (let loop ([expr expr])
    (match expr
      [(? literal?) expr]
      [(? number?) expr]
      [(? symbol?) (dict-ref dict expr expr)]
      [(approx impl spec) (approx (loop impl) (loop spec))]
      [(list op args ...) (cons op (map loop args))])))

(define/contract (replace-expression expr from to)
  (-> expr? expr? expr? expr?)
  (let loop ([expr expr])
    (match expr
      [(== from) to]
      [(? number?) expr]
      [(? literal?) expr]
      [(? symbol?) expr]
      [(approx spec impl) (approx (loop spec) (loop impl))]
      [(list op args ...) (cons op (map loop args))])))

(define (block-replace-expression! block from to)
  (define from* (val-def (block-add! block from))) ;; a hack on how not to use val-def for "from"
  (define (f node)
    (match node
      [(== from*) to]
      [(? number?) node]
      [(? literal?) node]
      [(? symbol?) node]
      [(approx spec impl) (approx spec impl)]
      [(list op args ...) (cons op args)]))
  (block-recurse block
                 (λ (v recurse)
                   (define node (val-def v))
                   (define node* (f node))
                   (let loop ([node* node*])
                     (match node*
                       [(? val? v) (recurse v)]
                       [_ (block-push! block (expr-recurse node* (compose val-idx loop)))])))))

;; Replace all occurrences of `from` with `to` in expression `expr`, returning a new val
;; Only recurses into impl parts, not specs
(define (block-replace-subexpr block expr from to [can-refer #f])
  ((block-substitution block from to can-refer block values) expr))

;; Share a substitution across roots. `copy` maps unchanged subtrees and
;; the replacement from source indices to destination indices.
(define (block-substitution block from to can-refer dest copy)
  (define cache (make-hasheq))
  (define from-idx (val-idx from))
  (define (loop idx)
    (cond
      [(< idx from-idx) (copy idx)]
      [(= idx from-idx) (copy (val-idx to))]
      [(and can-refer (not (hash-has-key? can-refer idx))) (copy idx)]
      [else
       (hash-ref! cache
                  idx
                  (lambda ()
                    (define node (unsafe-block-ref block idx))
                    (unsafe-block-push! dest (expr-recurse node loop))))]))
  (lambda (expr) (val dest (loop (val-idx expr)))))

(module+ test
  (require rackunit)
  (check-equal? (replace-expression '(- x (sin x)) 'x 1) '(- 1 (sin 1)))

  (check-equal? (replace-expression '(/ (cos (* 2 x))
                                        (* (pow cos 2) (* (fabs (* sin x)) (fabs (* sin x)))))
                                    'cos
                                    '(/ 1 cos))
                '(/ (cos (* 2 x)) (* (pow (/ 1 cos) 2) (* (fabs (* sin x)) (fabs (* sin x)))))))
