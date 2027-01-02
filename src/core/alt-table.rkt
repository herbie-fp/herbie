#lang racket

(require math/flonum
         "../core/alternative.rkt"
         "../utils/common.rkt"
         "../utils/pareto.rkt"
         "../syntax/types.rkt"
         "../syntax/syntax.rkt"
         "../syntax/platform.rkt"
         "../syntax/block.rkt"
         "points.rkt"
         "programs.rkt")

(provide (contract-out
          (make-alt-table (block? pcontext? alt? . -> . alt-table?))
          (atab-active-alts (alt-table? . -> . (listof alt?)))
          (atab-all-alts (alt-table? . -> . (listof alt?)))
          (atab-not-done-alts (alt-table? . -> . (listof alt?)))
          (atab-filter-patches (alt-table? block? (listof patch-group?) . -> . procedure?))
          (atab-eval-altns (alt-table? block? (listof alt?) . -> . (values any/c any/c)))
          (atab-add-altns (alt-table? (listof alt?) any/c any/c . -> . alt-table?))
          (atab-set-picked (alt-table? (listof alt?) . -> . alt-table?))
          (atab-completed? (alt-table? . -> . boolean?))
          (atab-min-errors (alt-table? . -> . flvector?))
          (alt-block-costs (block? . -> . (val? . -> . real?)))))

;; Public API

(struct alt-table (point-idx->alts alt->point-idxs alt->done? alt->cost pcontext all) #:prefab)

(define (alt-block-costs block)
  (define active-platform (*active-platform*))
  (define (literal-cost v)
    (platform-repr-cost active-platform (block-repr-of v)))
  ;; block-recurse caches one visitor per node. Stamp it with the root index
  ;; so shared nodes contribute only once, without clearing marks between roots.
  (define (make-visitor cost children)
    (define seen #f)
    (lambda (root total)
      (cond
        [(eqv? seen root) total]
        [else
         (set! seen root)
         (for/fold ([sum (+ total cost)]) ([visit (in-list children)])
           (visit root sum))])))
  (define (dag-visitor v recurse)
    (match (val-def v)
      [(approx _ impl) (recurse impl)]
      [(? literal?) (make-visitor (literal-cost v) '())]
      [(list (? impl-exists? impl) args ...) (make-visitor (impl-info impl 'cost) (map recurse args))]
      [_ (lambda (root total) total)])) ; variables and specs
  (define (tree-cost v recurse)
    (match (val-def v)
      [(approx _ impl) (recurse impl)]
      [(? literal?) (literal-cost v)]
      [(list (? impl-exists? impl) args ...)
       (+ (impl-info impl 'cost) (for/sum ([arg (in-list args)]) (recurse arg)))]
      [_ 0])) ; variables and specs
  (cond
    [(flag-set? 'reduce 'dag-cost)
     (define visitor (block-recurse block dag-visitor))
     (block-recurse block (lambda (v _) ((visitor v) (val-idx v) 0)))]
    [else (block-recurse block tree-cost)]))

(define (make-alt-table block pcontext initial-alt)
  (define cost ((alt-block-costs block) (alt-expr initial-alt)))
  (define errs (first (block-errors block (list (alt-expr initial-alt)) pcontext)))
  (alt-table (for/vector #:length (pcontext-length pcontext)
                         ([err (in-flvector errs)])
               (list (pareto-point cost err (list initial-alt))))
             (hasheq initial-alt
                     (for/list ([idx (in-range (pcontext-length pcontext))])
                       idx))
             (hasheq initial-alt #f)
             (hasheq initial-alt cost)
             pcontext
             (list initial-alt)))

(define (atab-set-picked atab alts)
  (struct-copy alt-table
               atab
               [point-idx->alts (vector-copy (alt-table-point-idx->alts atab))]
               [alt->done?
                (for/fold ([alt->done? (alt-table-alt->done? atab)]) ([alt (in-list alts)])
                  (hash-set alt->done? alt #t))]))

(define (atab-completed? atab)
  (andmap (curry hash-ref (alt-table-alt->done? atab)) (hash-keys (alt-table-alt->point-idxs atab))))

;;
;; Hash/set iteration order is unspecified. Always sort extracted alternatives
;; before iterating so search decisions do not depend on table iteration order.
;;
(define (order-altns altns)
  (sort altns val-id<? #:key alt-expr))

(define (atab-active-alts atab)
  (order-altns (hash-keys (alt-table-alt->point-idxs atab))))

(define (atab-all-alts atab)
  (order-altns (alt-table-all atab)))

(define (atab-not-done-alts atab)
  (define altns (hash-keys (alt-table-alt->point-idxs atab)))
  (define not-done? (negate (curry hash-ref (alt-table-alt->done? atab))))
  (order-altns (filter not-done? altns)))

;; Implementation

(struct set-cover (removable coverage))

(define (atab->set-cover atab)
  (match-define (alt-table pnts->alts alts->pnts alt->done? alt->cost _ _) atab)
  (define tied (list->mutable-seteq (hash-keys alts->pnts)))
  (define coverage '())
  (for* ([pcurve (in-vector pnts->alts)]
         [ppt (in-list pcurve)])
    (match (pareto-point-data ppt)
      [(list) (error "This point has no alts which are best at it!" ppt)]
      [(list altn) (set-remove! tied altn)]
      [altns (set! coverage (cons (list->vector altns) coverage))]))
  (set-cover tied (list->vector coverage)))

(define (set-cover-remove! sc altn)
  (match-define (set-cover removable coverage) sc)
  (set-remove! removable altn)
  (for ([j (in-naturals)]
        [s (in-vector coverage)]
        #:when s)
    (define count 0)
    (define last #f)
    (for ([i (in-naturals)]
          [a (in-vector s)]
          #:when a)
      (cond
        [(eq? a altn) (vector-set! s i #f)]
        [a
         (set! count (add1 count))
         (set! last a)]))
    (when (= count 1)
      (vector-set! coverage j #f)
      (set-remove! removable last))))

(define ((removability<? atab) alt1 alt2)
  (define alt1-done? (hash-ref (alt-table-alt->done? atab) alt1))
  (define alt2-done? (hash-ref (alt-table-alt->done? atab) alt2))
  (cond
    [(and (not alt1-done?) alt2-done?) #t]
    [(and alt1-done? (not alt2-done?)) #f]
    [else
     (define alt1-num (length (hash-ref (alt-table-alt->point-idxs atab) alt1)))
     (define alt2-num (length (hash-ref (alt-table-alt->point-idxs atab) alt2)))
     (cond
       [(< alt1-num alt2-num) #t]
       [(> alt1-num alt2-num) #f]
       [else
        (define alt1-cost (hash-ref (alt-table-alt->cost atab) alt1))
        (define alt2-cost (hash-ref (alt-table-alt->cost atab) alt2))
        (cond
          [(< alt1-cost alt2-cost) #f]
          [(< alt2-cost alt1-cost) #t]
          [else (val-id<? (alt-expr alt1) (alt-expr alt2))])])]))

(define (atab-prune atab)
  (define sc (atab->set-cover atab))
  (define removability (sort (set->list (set-cover-removable sc)) (removability<? atab)))
  (let loop ([removed '()]
             [removability removability])
    (match removability
      ['() (apply atab-remove* atab removed)]
      [(cons worst-alt other-alts)
       (cond
         [(set-member? (set-cover-removable sc) worst-alt)
          (set-cover-remove! sc worst-alt)
          (loop (cons worst-alt removed) other-alts)]
         [else (loop removed other-alts)])])))

(define (hash-remove* hash keys)
  (for/fold ([hash hash]) ([key keys])
    (hash-remove hash key)))

(define (atab-remove* atab . altns)
  (match-define (alt-table point-idx->alts alt->point-idxs alt->done? alt->cost pctx _) atab)
  (define pnt-idx->alts*
    (for/vector #:length (vector-length point-idx->alts)
                ([pcurve (in-vector point-idx->alts)])
      (pareto-map (curry remq* altns) pcurve)))
  (struct-copy alt-table
               atab
               [point-idx->alts pnt-idx->alts*]
               [alt->point-idxs (hash-remove* alt->point-idxs altns)]
               [alt->done? (hash-remove* alt->done? altns)]
               [alt->cost (hash-remove* alt->cost altns)]))

;; Stream one point at a time, retaining all frontier ties for set cover.
(define (atab-filter-patches atab block groups)
  (define cost (alt-block-costs block))
  ;; Existing alternatives constrain the frontier but aren't candidates.
  (define curves (vector-map (curry pareto-map (const '())) (alt-table-point-idx->alts atab)))
  (define (prepare site patch originals)
    ;; Ignore changes in DAG sharing here. Survivors get exact costs after reconstruction.
    (define before (cost site))
    (define after (cost (alt-expr patch)))
    (define costs
      (for/vector #:length (length originals)
                  ([orig (in-list originals)])
        (+ (- (cost (alt-expr orig)) before) after)))
    (lambda (i errors)
      (for ([orig (in-list originals)]
            [c (in-vector costs)]
            [err (in-vector errors)])
        (define curve (vector-ref curves i))
        (unless (for/or ([pt (in-list curve)])
                  (and (<= (pareto-point-error pt) err)
                       (<= (pareto-point-cost pt) c)
                       (or (< (pareto-point-error pt) err) (< (pareto-point-cost pt) c))))
          (define pt (pareto-point c err (list (cons patch orig))))
          (vector-set! curves i (pareto-union (list pt) curve))))))
  (patch-errors block groups (alt-table-pcontext atab) prepare)
  (define live (make-hasheq))
  (for* ([curve (in-vector curves)]
         [pt (in-list curve)]
         [candidate (in-list (pareto-point-data pt))])
    (match-define (cons patch orig) candidate)
    (hash-set! (hash-ref! live patch make-hasheq) orig #t))
  (lambda (patch orig) (hash-has-key? (hash-ref live patch #hasheq()) orig)))

(define (atab-eval-altns atab block altns)
  (define vs (map alt-expr altns))
  ;; The existing frontier may dominate every patch.
  (define errss
    (if (null? vs)
        '()
        (block-errors block vs (alt-table-pcontext atab))))
  (define costs (map (alt-block-costs block) vs))
  (values errss costs))

(define (atab-add-altns atab altns errss costs)
  (define atab*
    (for/fold ([atab atab])
              ([altn (in-list altns)]
               [errs (in-list errss)]
               [cost (in-list costs)])
      (atab-add-altn atab altn errs cost)))
  (define atab**
    (struct-copy alt-table atab* [alt->point-idxs (invert-index (alt-table-point-idx->alts atab*))]))
  (define atab*** (atab-prune atab**))
  (struct-copy alt-table
               atab***
               [alt->point-idxs (invert-index (alt-table-point-idx->alts atab***))]
               [all
                (set-union (alt-table-all atab) (hash-keys (alt-table-alt->point-idxs atab***)))]))

(define (invert-index point-idx->alts)
  (define alt->points* (make-hasheq))
  (for ([pcurve (in-vector point-idx->alts)]
        [idx (in-naturals)])
    (for* ([ppt (in-list pcurve)]
           [alt (in-list (pareto-point-data ppt))])
      (hash-update! alt->points* alt (λ (v) (cons idx v)) '())))
  (make-immutable-hasheq (hash->list alt->points*)))

(define (atab-add-altn atab altn errs cost)
  (match-define (alt-table point-idx->alts alt->point-idxs alt->done? alt->cost pcontext _) atab)
  ;; Check  whether altn is already inserted into atab
  (match (hash-has-key? alt->point-idxs altn)
    [#f
     (define v (alt-expr altn))
     (define max-valid-bits (representation-total-bits (block-repr-of v)))
     (define point-idx->alts*
       (for/vector #:length (vector-length point-idx->alts)
                   ([pcurve (in-vector point-idx->alts)]
                    [err (in-flvector errs)])
         (cond
           [(<= err max-valid-bits) ; Only include points if they are valid
            (define ppt (pareto-point cost err (list altn)))
            (pareto-union (list ppt) pcurve #:combine append)]
           [else pcurve])))

     (alt-table point-idx->alts*
                (hash-set alt->point-idxs altn #f)
                (hash-set alt->done? altn #f)
                (hash-set alt->cost altn cost)
                pcontext
                #f)]
    [_ atab]))

(define (atab-min-errors atab)
  (define pnt-idx->alts (alt-table-point-idx->alts atab))
  (for/flvector #:length (pcontext-length (alt-table-pcontext atab))
                ([curve (in-vector pnt-idx->alts)])
                ;; Curve is sorted so lowest error is first
                (pareto-point-error (first curve))))
