#lang racket

;;;; Module principles
;; - The core of this file is infer-option.
;;   It is extremely performance-sensitive.
;; - Therefore almost everything is vector-based with few copies.
;; - Everything else is overhead and should be minimized.

(require math/bigfloat
         math/flonum
         "../core/alternative.rkt"
         "../utils/common.rkt"
         "../utils/pretty-print.rkt"
         "../utils/pareto.rkt"
         "../syntax/float.rkt"
         "../syntax/platform.rkt"
         "../syntax/syntax.rkt"
         "../utils/timeline.rkt"
         "../syntax/types.rkt"
         "../syntax/block.rkt"
         "compiler.rkt"
         "points.rkt"
         "programs.rkt")
(provide pareto-regimes
         (struct-out option)
         (struct-out si)
         combine-alts)

(module+ test
  (require rackunit
           "../syntax/syntax.rkt"
           "../syntax/sugar.rkt"))

(struct option (split-indices alts pts expr)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc opt port mode)
     (fprintf port "#<option ~a>" (option-split-indices opt)))])

;; CONSIDER: move initial-v and the "branch-vs" computation into caller.
(define (pareto-regimes block sorted expr-cost initial-v pcontext spec-block)
  (timeline-event! 'regimes)
  (define alt-count (length sorted))
  (define costs (list->vector (map (compose expr-cost alt-expr) sorted)))
  (define err-cols (block-errors block (map alt-expr sorted) pcontext))
  (define errors (transpose-errors err-cols))
  (define (real-v? v)
    (define repr (block-repr-of v))
    (and (get-fpcore-impl 'if '() (list (get-representation 'bool) repr repr))
         (get-fpcore-impl '<= '() (list repr repr))))
  ;; Cheapest test first, so each point order keeps its cheapest expression.
  (define branch-vs
    (sort (filter real-v?
                  (if (flag-set? 'reduce 'branch-expressions)
                      (block-reachable block (cons initial-v (map alt-expr sorted)))
                      (map (curry block-add! block) (block-vars block))))
          <
          #:key (lambda (v) ((branch-cost-proc v (expr-cost v)) 0 0))
          #:cache-keys? #t))
  (define v-vals (block-eval block branch-vs pcontext))
  (define candidates (branch-candidates block branch-vs v-vals errors))
  (define curve
    (pareto-options candidates sorted costs expr-cost err-cols errors (pcontext-points pcontext)))

  ;; Timeline
  (define block-jsexpr
    (block->jsexpr block
                   spec-block
                   (append (map alt-expr sorted)
                           (map (compose option-expr pareto-point-data) curve))))
  (timeline-push!/unsafe 'block block-jsexpr)
  (for ([ppt (in-list curve)]
        [root (in-list (drop (hash-ref block-jsexpr 'roots) alt-count))])
    (define opt (pareto-point-data ppt))
    (timeline-push! 'branch
                    root
                    (option-error ppt)
                    (length (option-split-indices opt))
                    (~a (representation-name (block-repr-of (option-expr opt))))))
  (timeline-push!/unsafe 'inputs (block->jsexpr block spec-block (map alt-expr sorted)))
  (timeline-push!/unsafe
   'outputs
   (block->jsexpr block
                  spec-block
                  (remove-duplicates
                   (for*/list ([ppt (in-list curve)]
                               [sidx (in-list (option-split-indices (pareto-point-data ppt)))])
                     (alt-expr (list-ref (option-alts (pareto-point-data ppt)) (si-cidx sidx)))))))
  (timeline-push! 'accuracy
                  (errors-score (first (block-errors block (list initial-v) pcontext)))
                  (baseline-errors-score err-cols alt-count)
                  (for/fold ([best +inf.0]) ([ppt (in-list curve)])
                    (min best (option-error ppt)))
                  (oracle-errors-score err-cols alt-count))
  (for/list ([ppt (in-list curve)])
    (define opt (pareto-point-data ppt))
    (timeline-push! 'count (length (option-alts opt)) (length (option-split-indices opt)))
    opt))

(define (option-error ppt)
  (- (pareto-point-error ppt) (length (option-split-indices (pareto-point-data ppt)))))

;; A branch expression, the point order along it, and its optimal split using
;; some number of the cheapest alts.
(struct candidate (expr sorted-indices can-split splits score))

;; How many of the cheapest alts a candidate's split needs.
(define (candidate-alts c)
  (add1 (apply max (map si-cidx (candidate-splits c)))))

(define (branch-candidates block vs v-vals errors)
  ;; Expressions that sort the points identically give identical splits.
  (define orders
    (remove-duplicates (for/list ([v (in-list vs)]
                                  [v-vals-vec (in-vector v-vals)])
                         (cons v (branch-order v-vals-vec (block-repr-of v))))
                       #:key cdr))
  (for/list ([order (in-list orders)])
    (match-define (cons v (cons sorted-indices can-split)) order)
    (define-values (splits score) (infer-option errors sorted-indices can-split))
    (candidate v sorted-indices can-split splits score)))

(define (baseline-errors-score err-cols count)
  (for/fold ([best +inf.0]) ([err-col (in-list (take err-cols count))])
    (min best (errors-score err-col))))

(define (oracle-errors-score err-cols count)
  (define num-points (flvector-length (first err-cols)))
  (/ (for/sum ([point-idx (in-range num-points)])
              (for/fold ([best-err +inf.0]) ([err-col (in-list (take err-cols count))])
                (min best-err (flvector-ref err-col point-idx))))
     num-points))

;; The point order along a branch expression, and where splitting it is legal.
(define (branch-order v-vals-vec repr)
  (define order
    (vector-sort (build-vector (vector-length v-vals-vec) values)
                 (lambda (i j) (</total (vector-ref v-vals-vec i) (vector-ref v-vals-vec j) repr))))
  (define can-split
    (cons #f
          (for/list ([idx (in-vector order 1)]
                     [prev-idx (in-vector order 0)])
            (</total (vector-ref v-vals-vec prev-idx) (vector-ref v-vals-vec idx) repr))))
  (cons order can-split))

;; What a program that tests the branch expression costs.
(define (branch-cost-proc v v-cost)
  (define repr (block-repr-of v))
  (define node-cost (platform-node-cost-proc (*active-platform*)))
  (define if-impl (get-fpcore-impl 'if '() (list (get-representation 'bool) repr repr)))
  (define <=-impl (get-fpcore-impl '<= '() (list repr repr)))
  (define test-cost
    ((node-cost (list <=-impl v v)) v-cost ((node-cost (literal 0 (representation-name repr))))))
  (curry (node-cost (list if-impl v v v)) test-cost))

;; The Pareto curve of options over program cost, across every candidate and
;; every number of cheapest alts allowed, found by branch and bound. A candidate
;; scores no better with fewer alts, so once it has an option, its remaining
;; ones only matter if they cost less than every curve point at least as
;; accurate. A test of the branch expression adds to the cost of the costliest
;; alt, which rules out every alt too costly for that at once.
(define (pareto-options candidates alts costs expr-cost err-cols errors pts-vec)
  (define num-points (vector-length pts-vec))
  (define (point c cost)
    (pareto-point cost (+ (/ (candidate-score c) num-points) 1) c))
  (define (add curve ppt)
    (pareto-union curve (list ppt) #:combine (lambda (old _new) old)))
  (define singles
    (for/fold ([curve '()])
              ([err-col (in-list err-cols)]
               [cost (in-vector costs)]
               [alt-idx (in-naturals)])
      (define single
        (struct-copy candidate
                     (first candidates)
                     [splits (list (si alt-idx num-points))]
                     [score (flvector-sum err-col)]))
      (add curve (point single cost))))
  (define curve
    (for/fold ([curve singles]) ([c (in-list candidates)])
      (define v (candidate-expr c))
      (define branch-cost (branch-cost-proc v (expr-cost v)))
      (let loop ([c c]
                 [curve curve])
        (match-define (candidate _ sorted-indices can-split splits _) c)
        (define ppt
          (point c
                 (for/fold ([cost (vector-ref costs (si-cidx (last splits)))])
                           ([split (in-list (rest (reverse splits)))])
                   (branch-cost (vector-ref costs (si-cidx split)) cost))))
        (define curve* (add curve ppt))
        (define limit
          (for/fold ([limit +inf.0])
                    ([other (in-list curve*)]
                     #:when (<= (pareto-point-error other) (pareto-point-error ppt)))
            (min limit (pareto-point-cost other))))
        (define count
          (let skip ([count (sub1 (candidate-alts c))])
            (if (and (positive? count) (>= (branch-cost (vector-ref costs (sub1 count)) 0) limit))
                (skip (sub1 count))
                count)))
        (cond
          [(zero? count) curve*]
          [else
           (define-values (splits* score*) (infer-option errors sorted-indices can-split count))
           (loop (struct-copy candidate c [splits splits*] [score score*]) curve*)]))))
  (pareto-map (lambda (c)
                (match-define (candidate v sorted-indices _ splits _) c)
                (define pts
                  (for/list ([i (in-vector sorted-indices)])
                    (vector-ref pts-vec i)))
                (option splits (take alts (candidate-alts c)) pts v))
              curve))

(module+ test
  (require "../syntax/platform.rkt"
           "../syntax/load-platform.rkt")
  (activate-platform! "c")
  (define ctx (context '(x) <binary64> (list <binary64>)))
  (define pctx (mk-pcontext '(#(0.5) #(4.0)) '(1.0 1.0)))
  (define alts (map make-alt (list '(fmin.f64 x 1) '(fmax.f64 x 1))))
  (define err-cols (list (flvector 53.0 0.0) (flvector 0.0 53.0)))
  (define errors (transpose-errors err-cols))
  (define pts-vec (pcontext-points pctx))

  (for* ([repr (in-list (list <binary32> <binary64>))]
         [x (in-list (list -inf.0 -1.0 -0.0 0.0 1.0 +inf.0 +nan.0))]
         [y (in-list (list -inf.0 -1.0 -0.0 0.0 1.0 +inf.0 +nan.0))])
    (check-equal? (</total x y repr) (and (not (nan? x)) (or (nan? y) (< x y)))))

  (define-values (argmin-splits argmin-score)
    (infer-option (transpose-errors (list (flvector 0.0 10.0 0.0) (flvector 4.0 0.0 10.0)))
                  #(0 1 2)
                  '(#f #t #t)))
  (check-equal? argmin-splits (list (si 0 1) (si 1 2) (si 0 3)))
  (check-equal? argmin-score 6.0)

  (define unsorted-errors
    (transpose-errors
     (list (flvector 10.0 20.0 30.0) (flvector 1.0 100.0 2.0) (flvector 0.0 2.0 50.0))))
  (define-values (unsorted-splits unsorted-score) (infer-option unsorted-errors #(2 0 1) '(#f #t #t)))
  (check-equal? unsorted-splits (list (si 1 1) (si 2 3)))
  (check-equal? unsorted-score 7.0)

  (define (regimes-curve candidates)
    (pareto-options candidates alts #(1.0 2.0) (const 0) err-cols errors pts-vec))

  (define (test-regimes expr goal)
    (define-values (block vs) (progs->block (list expr) #:ctx ctx))
    (define v-vals (block-eval block vs pctx))
    (define candidates (branch-candidates block vs v-vals errors))
    (check (lambda (x y) (equal? (map si-cidx (option-split-indices x)) y))
           (pareto-point-data (first (regimes-curve candidates)))
           goal))

  (define (test-regimes/prefixes expr goals)
    (define-values (block vs) (progs->block (list expr) #:ctx ctx))
    (define v-vals (block-eval block vs pctx))
    (define candidates (branch-candidates block vs v-vals errors))
    (define options (map pareto-point-data (reverse (regimes-curve candidates))))
    (for ([goal (in-list goals)]
          [opt (in-list options)])
      (check (lambda (x y) (equal? (map si-cidx (option-split-indices x)) y)) opt goal)))

  ;; This is a basic sanity test
  (test-regimes 'x '(1 0))
  (test-regimes/prefixes 'x '((0) (1 0)))

  ;; This test ensures we handle equal points correctly. All points
  ;; are equal along the `1` axis, so we should only get one
  ;; splitpoint (the second, since it is better at the further point).
  (test-regimes (literal 1 'binary64) '(0))

  (test-regimes `(if.f64 (==.f64 x ,(literal 0.5 'binary64)) ,(literal 1 'binary64) (NAN.f64)) '(1 0))

  (check-equal? (baseline-errors-score err-cols 2) 26.5)
  (check-equal? (oracle-errors-score err-cols 2) 0.0))

(module core typed/racket
  (provide (struct-out si)
           transpose-errors
           infer-option)
  (require math/flonum)

  ;; Struct representing a splitindex
  ;; cidx = Candidate index: the index candidate program that should be used to the left of this splitindex
  ;; pidx = Point index: The index of the point to the left of which we should split.
  (struct si ([cidx : Integer] [pidx : Integer]) #:prefab)

  ;; argmin_a scores[a]
  (: argmin (-> FlVector Integer))
  (define (argmin scores)
    (let loop ([alt-idx 0]
               [best 0]
               [best-score +inf.0])
      (cond
        [(= alt-idx (flvector-length scores)) best]
        [(< (flvector-ref scores alt-idx) best-score)
         (loop (add1 alt-idx) alt-idx (flvector-ref scores alt-idx))]
        [else (loop (add1 alt-idx) best best-score)])))

  ;; Transposes the alt-major error columns into point-major rows.
  (: transpose-errors (-> (Listof FlVector) (Vectorof FlVector)))
  (define (transpose-errors err-cols)
    (define number-of-alts (length err-cols))
    (define number-of-points (flvector-length (first err-cols)))
    (for/vector #:length number-of-points
                ([point-idx (in-range number-of-points)])
      :
      FlVector
      (define row (make-flvector number-of-alts))
      (for ([alt-idx (in-naturals)]
            [err-col (in-list err-cols)])
        (flvector-set! row alt-idx (flvector-ref err-col point-idx)))
      row))

  ;; This is the core main loop of the regimes algorithm.
  ;; Takes in point-major error rows, point-sorting indices, and a list
  ;; of booleans to determine when it's ok to split for another alt.
  ;; Returns a list of split indices saying which alt to use for which
  ;; range of points, starting at 1 going up to num-points, and the score
  ;; of that split. Alts are indexed 0 and points are index 1. The optimal
  ;; regimes split is calculated using the following DP recurrence:
  ;; best[p][a] = error[p][a] + min(best[p-1][a], penalty + min_b best[p-1][b])
  (: infer-option
     (->* ((Vectorof FlVector) (Vectorof Integer) (Listof Boolean))
          (Integer)
          (Values (Listof si) Float)))
  (define (infer-option errors
                        sorted-indices
                        can-split
                        [number-of-alts (flvector-length (vector-ref errors 0))])
    (define number-of-points (vector-length sorted-indices))
    (define split-penalty (fl number-of-points))
    (define can-split-vec (list->vector can-split))

    ;; row = best[p-1] going in to point p, best[p] coming out; updated in place
    (: row FlVector)
    (define first-errors (vector-ref errors (vector-ref sorted-indices 0)))
    (define row (flvector-copy first-errors 0 number-of-alts)) ; best[0][a] = error[0][a]
    (: best-alt Integer)
    (define best-alt (argmin row))
    ;; A predecessor is either the same alt or the row's best alt, so store
    ;; one byte per switch decision and the best alt once per point.
    (: best-alts (Vectorof Integer))
    (define best-alts (make-vector number-of-points 0))
    (: switch-decisions (Vectorof Bytes))
    (define switch-decisions
      (build-vector number-of-points (lambda (_) (make-bytes number-of-alts 0))))

    (for ([point-idx (in-range 1 number-of-points)])
      ;; penalty + min_b best[p-1][b]
      (define switched-score (+ split-penalty (flvector-ref row best-alt)))
      (define errors-here (vector-ref errors (vector-ref sorted-indices point-idx))) ; error[p]
      (define switch-decisions-here (vector-ref switch-decisions point-idx))
      (define can-split? (vector-ref can-split-vec point-idx))
      (vector-set! best-alts point-idx best-alt)
      (define next-best-alt 0)
      (for ([alt-idx (in-range number-of-alts)])
        (define continued-score (flvector-ref row alt-idx)) ; best[p-1][a]
        (define switch? (and can-split? (< switched-score continued-score)))
        (define score-here
          (+ (flvector-ref errors-here alt-idx) (if switch? switched-score continued-score)))
        (flvector-set! row alt-idx score-here)
        (when (< score-here (flvector-ref row next-best-alt))
          (set! next-best-alt alt-idx))
        (when switch?
          (bytes-set! switch-decisions-here alt-idx 1)))
      (set! best-alt next-best-alt))

    ;; score = min_a best[P][a]
    (define last-point (sub1 number-of-points))
    (define last-alt best-alt)

    (: alts (Vectorof Integer))
    (define alts (make-vector number-of-points 0))
    (vector-set! alts last-point last-alt)
    (for ([point-idx (in-range last-point 0 -1)])
      (define alt-idx (vector-ref alts point-idx))
      (define switch-decisions-here (vector-ref switch-decisions point-idx))
      (vector-set! alts
                   (sub1 point-idx)
                   (if (positive? (bytes-ref switch-decisions-here alt-idx))
                       (vector-ref best-alts point-idx)
                       alt-idx)))

    (define splits
      (for/list :
        (Listof si)
        ([point-idx (in-range 1 (add1 number-of-points))]
         #:unless (and (< point-idx number-of-points)
                       (= (vector-ref alts point-idx) (vector-ref alts (sub1 point-idx)))))
        (si (vector-ref alts (sub1 point-idx)) point-idx)))
    (values splits (flvector-ref row last-alt)))) ; (splits, score)

(require (submod "." core))

(define (combine-alts block best-option)
  (match-define (option splitindices alts pts v) best-option)
  (define repr (block-repr-of v))
  (define eval-expr (compose (curryr vector-ref 0) (compile-block block (list v))))
  (define splitpoints
    (for/list ([si1 (in-list (drop-right splitindices 1))])
      (define p1 (eval-expr (list-ref pts (sub1 (si-pidx si1)))))
      (define p2 (eval-expr (list-ref pts (si-pidx si1))))
      (sp (si-cidx si1) v (left-point repr p1 p2) (representation-name repr))))
  (define v*
    (for/fold ([v (alt-expr (list-ref alts (si-cidx (last splitindices))))])
              ([splitpoint (in-list (reverse splitpoints))])
      (define repr (get-representation (sp-repr-name splitpoint)))
      (define if-impl (get-fpcore-impl 'if '() (list (get-representation 'bool) repr repr)))
      (define <=-impl (get-fpcore-impl '<= '() (list repr repr)))
      (define lit-v
        (block-add! block
                    (literal (repr->real (sp-point splitpoint) repr) (representation-name repr))))
      (define cmp-v (block-add! block (list <=-impl (sp-bexpr splitpoint) lit-v)))
      (block-add! block (list if-impl cmp-v (alt-expr (list-ref alts (sp-cidx splitpoint))) v))))

  ;; We don't want unused alts in our history!
  (define-values (alts* splitpoints**)
    (remove-unused-alts
     alts
     (append splitpoints
             (list (sp (si-cidx (last splitindices)) v +nan.0 (representation-name repr))))))
  (alt v* (list 'regimes splitpoints**) alts*))

(define (left-point repr p1 p2)
  (define left ((representation-repr->bf repr) p1))
  (define right ((representation-repr->bf repr) p2))
  (define out ; TODO: Try using bigfloat-pick-point here?
    (if (bfnegative? left)
        (bigfloat-interval-shortest left (bfmin (bf/ left 2.bf) right))
        (bigfloat-interval-shortest left (bfmin (bf* left 2.bf) right))))
  ;; It's important to return something strictly less than right
  (if (bf= out right)
      p1
      ((representation-bf->repr repr) out)))

(define (remove-unused-alts alts splitpoints)
  (for/fold ([alts* '()]
             [splitpoints* '()])
            ([splitpoint (in-list splitpoints)])
    (define alt (list-ref alts (sp-cidx splitpoint)))
    ;; It's important to snoc the alt in order for the indices not to change
    (define alts** (remove-duplicates (append alts* (list alt))))
    (define splitpoint* (struct-copy sp splitpoint [cidx (index-of alts** alt)]))
    (define splitpoints** (append splitpoints* (list splitpoint*)))
    (values alts** splitpoints**)))
