#lang racket

(require "../syntax/platform.rkt"
         "../syntax/block.rkt")
(provide (struct-out alt)
         (struct-out patch-group)
         (struct-out sp)
         make-alt
         alt-cost
         alt-map
         unblockify-alts)

;; A splitpoint (sp a b pt repr-name) means we should use alt a if b < pt
;; The last splitpoint uses +nan.0 for pt and represents the "else"
(struct sp (cidx bexpr point repr-name) #:prefab)

;; Alts are an expression plus a derivation for it.

(struct alt (expr event prevs) #:prefab)

;; Each patch is an alt whose history starts at site. Keep the product of
;; patches and affected original alts implicit until reconstruction. Compute
;; paths on demand so we don't retain every site's ancestor set at once.
(struct patch-group (site patches originals paths) #:transparent)

(define (make-alt expr)
  (alt expr 'start '()))

(define (alt-cost altn)
  (define expr-cost (platform-cost-proc (*active-platform*)))
  (expr-cost (alt-expr altn)))

(define (alt-map f altn)
  (f (struct-copy alt altn [prevs (map (curry alt-map f) (alt-prevs altn))])))

;; Converts vals of altns into expressions, assuming that vals refer to block
(define (unblockify-alts block altns spec-block)
  (define spec-f (block-exprs spec-block))
  (define exprs (block-exprs block #:spec-f spec-f))
  (define (unmunge-event event)
    (match event
      [(list 'evaluate (? val? start-expr)) (list 'evaluate (exprs start-expr))]
      [(list 'taylor (? val? start-expr) name var order)
       (list 'taylor (exprs start-expr) name var order)]
      [(list 'rr (? val? start-expr) (? val? end-expr) input proof)
       (define proof* (and proof (map exprs proof)))
       (list 'rr (exprs start-expr) (exprs end-expr) input proof*)]
      [(list 'regimes splitpoints)
       (list 'regimes
             (for/list ([spt (in-list splitpoints)])
               (struct-copy sp spt [bexpr (exprs (sp-bexpr spt))])))]
      [_ event]))
  (define (unmunge altn)
    (define expr (alt-expr altn))
    (define expr*
      (if (val? expr)
          (exprs expr)
          expr))
    (define event* (unmunge-event (alt-event altn)))
    (struct-copy alt altn [expr expr*] [event event*]))
  (map (curry alt-map unmunge) altns))
