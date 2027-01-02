#lang racket

(require "../core/alternative.rkt"
         "../utils/common.rkt"
         "../utils/timeline.rkt"
         "../syntax/platform.rkt"
         "../syntax/float.rkt"
         "../syntax/syntax.rkt"
         "../syntax/types.rkt"
         "alt-table.rkt"
         "../syntax/block.rkt"
         "derivations.rkt"
         "patch.rkt"
         "points.rkt"
         "compiler.rkt"
         "preprocess.rkt"
         "programs.rkt"
         "regimes.rkt"
         "reduce.rkt")

(provide run-improve!)

;; The Herbie main loop goes through a simple iterative process:
;;
;; - Choose all unfinished candidates
;; - Generating new candidates based on them
;; - Evaluate all the new and old candidates and prune to the best
;;
;; State for the current run
(define *pcontext* (make-parameter #f))
(define *preprocessing* (make-parameter '()))

(define *global-block* (make-parameter #f))

;; These high-level functions give the high-level workflow of Herbie:
;; - Initial steps: explain, preprocessing, initialize the alt table
;; - the loop: choose some alts, localize, run the patch table, and finalize
;; - Final steps: regimes, derivations, and remove preprocessing

(define (run-improve! initial specification context pcontext #:sampler [sampler #f])
  (parameterize ([*global-block* (block-empty context)])
    (define global-spec-block (block-empty context))
    (define specification-v (block-add! global-spec-block specification))
    (define initial-v
      (match initial
        [(approx _ impl) (block-add! (*global-block*) (approx specification-v impl))]
        [_ (block-add! (*global-block*) initial)]))
    (timeline-event! 'preprocess)
    (define preprocessing
      (if (flag-set? 'setup 'preprocess)
          (find-preprocessing global-spec-block specification-v context)
          '()))
    (define-values (train-pcontext validation-pcontext)
      (cover-pcontexts pcontext preprocessing sampler))
    (timeline-push! 'preprocessing (map ~a preprocessing))
    (*pcontext* (preprocess-pcontext context train-pcontext preprocessing))

    (define spec-reducer (block-reduce global-spec-block))

    (*preprocessing* preprocessing)
    (define start-alt (alt initial-v 'start '()))
    (define table
      (for/fold ([table (make-alt-table (*global-block*) train-pcontext start-alt)])
                ([_ (in-range (*num-iterations*))]
                 #:break (atab-completed? table))
        (run-iteration! table global-spec-block spec-reducer)))
    (define alternatives (extract! table global-spec-block initial-v))
    (timeline-event! 'preprocess)
    (define preprocessed-alts
      (for/list ([altn (in-list alternatives)])
        (define v
          (compile-useful-preprocessing (*global-block*)
                                        (alt-expr altn)
                                        context
                                        validation-pcontext
                                        (*preprocessing*)))
        (alt v 'add-preprocessing (list altn))))
    (unblockify-alts (*global-block*) preprocessed-alts global-spec-block)))

(define (extract! table spec-block initial-v)
  (timeline-push-alts! table '() spec-block)
  (define all-alts (atab-all-alts table))
  (define joined-alts (make-regime! (*global-block*) all-alts initial-v spec-block))
  (define annotated-alts (add-derivations! joined-alts))
  (define scores (block-errors (*global-block*) (map alt-expr annotated-alts) (*pcontext*)))
  (define sorted-alts (map car (sort-alts (*global-block*) annotated-alts scores)))
  (timeline-push! 'stop (if (atab-completed? table) "done" "fuel") 1)
  sorted-alts)

;; The rest of the file is various helper / glue functions used by
;; Herbie. These often wrap other Herbie components, but add logging
;; and timeline data.

(define (dump-intermediates! block altns spec-block)
  (define dump-dir "dump-intermediates")
  (unless (directory-exists? dump-dir)
    (make-directory dump-dir))
  (define name
    (for/first ([i (in-naturals)]
                #:unless (file-exists? (build-path dump-dir (format "~a.rktd" i))))
      (build-path dump-dir (format "~a.rktd" i))))
  (define spec-f (block-exprs spec-block))
  (define exprs (block-exprs block #:spec-f spec-f))
  (call-with-output-file name
                         #:exists 'replace
                         (lambda (out)
                           (for ([altn (in-list altns)])
                             (writeln (exprs (alt-expr altn)) out)))))

(define (block-score-alts altns)
  (map errors-score (block-errors (*global-block*) (map alt-expr altns) (*pcontext*))))

(define (timeline-push-alts! table next-alts spec-block)
  (define pending-alts (atab-not-done-alts table))
  (define active-alts (atab-active-alts table))
  (define scores (block-score-alts active-alts))
  (define block-jsexpr (block->jsexpr (*global-block*) spec-block (map alt-expr active-alts)))
  (define roots (hash-ref block-jsexpr 'roots))
  (define repr (context-repr (*context*)))
  (timeline-push! 'block block-jsexpr)
  (for ([alt (in-list active-alts)]
        [score (in-list scores)]
        [root (in-list roots)])
    (timeline-push! 'alts
                    root
                    (cond
                      [(set-member? next-alts alt) "next"]
                      [(set-member? pending-alts alt) "fresh"]
                      [else "done"])
                    score
                    (~a (representation-name repr)))))

(define (set-intersect-size keys set)
  (for/sum ([key (in-list keys)] #:when (set-member? set key)) 1))

(define (taylor-record altn)
  (match altn
    [(alt _ `(taylor ,start-expr ,transform ,var ,order) prevs) altn]
    [(alt _
          `(rr ,start-expr ,end-expr ,input ,proof)
          (list (alt _ `(taylor ,prev-start-expr ,transform ,var ,order) prevs)))
     (car (alt-prevs altn))]
    [_ #f]))

;; Converts a patch to full alt with valid history
(define (reconstruct! table starting-alts new-alts)
  (timeline-event! 'reconstruct)

  (define (group-equivalent-alts alts)
    ;; Each group is represented by its first index. Split only when a
    ;; point distinguishes two patches that agreed on all earlier points.
    (define starts (make-hasheq))
    (define representatives
      (for/vector #:length (length alts)
                  ([altn (in-list alts)]
                   [i (in-naturals)])
        (hash-ref! starts (val-idx (get-starting-expr altn)) i)))
    (define evaluate (compile-block block (map alt-expr alts)))
    (define cache (make-vector (length alts)))
    (for ([point (in-vector (pcontext-points (*pcontext*)))])
      (define outputs (evaluate point cache))
      (define splits (make-hash))
      (for ([rep (in-vector representatives)]
            [out (in-vector outputs)]
            [i (in-naturals)]
            #:unless (equal? out (vector-ref outputs rep)))
        (vector-set! representatives i (hash-ref! splits (cons rep out) i))))

    (define block-cost (alt-block-costs block))

    (define (best-alt alt1 alt2)
      (define cost1 (block-cost (alt-expr alt1)))
      (define cost2 (block-cost (alt-expr alt2)))
      (if (or (< cost1 cost2) (and (= cost1 cost2) (val-id<? (alt-expr alt1) (alt-expr alt2))))
          alt1
          alt2))

    (define groups (make-hasheq))
    (for ([altn (in-list alts)]
          [rep (in-vector representatives)])
      (define prev (hash-ref groups rep #f))
      (hash-set! groups
                 rep
                 (if prev
                     (best-alt altn prev)
                     altn)))

    ;; The result and start value IDs uniquely identify each group.
    (define (group<? alt1 alt2)
      (define result1 (alt-expr alt1))
      (define result2 (alt-expr alt2))
      (or (val-id<? result1 result2)
          (and (= (val-idx result1) (val-idx result2))
               (val-id<? (get-starting-expr alt1) (get-starting-expr alt2)))))

    (sort (hash-values groups) group<?))

  (define (compute-referrers parents root)
    (define seen (make-hasheq))
    (define (recurse! cur)
      (unless (hash-has-key? seen cur)
        (hash-set! seen cur #t)
        (for-each recurse! (vector-ref parents cur))))
    (recurse! (val-idx root))
    seen)

  (define (reconstruct-alt altn orig can-refer)
    (define (loop altn)
      (match altn
        [(alt start-expr 'patch '()) (values orig start-expr)]
        [(alt cur-expr event (list prev))
         (define-values (prev-altn start-expr) (loop prev))
         (define event*
           (match event
             [(list 'evaluate) (list 'evaluate start-expr)]
             [(list 'taylor name var order) (list 'taylor start-expr name var order)]
             [(list 'rr input proof) (list 'rr (alt-expr prev) cur-expr input proof)]))
         (define expr* (block-replace-subexpr block (alt-expr orig) start-expr cur-expr can-refer))
         (values (alt expr* event* (list prev-altn)) start-expr)]))
    (define-values (result-alt _) (loop altn))
    result-alt)

  (define block (*global-block*))
  (define parents (make-vector (block-length block) '()))
  (define (walk-body v recurse)
    (define idx (val-idx v))
    (expr-recurse (val-def v)
                  (lambda (child)
                    (define child-idx (val-idx child))
                    (vector-set! parents child-idx (cons idx (vector-ref parents child-idx)))
                    (recurse child)))
    (void))
  (for-each (block-recurse block walk-body) (map alt-expr starting-alts))
  (define new-alts* (group-equivalent-alts new-alts))
  (timeline-push! 'count (length new-alts) (length new-alts*))
  (define grouped-alts (group-by get-starting-expr new-alts*))

  ;; Number the Cartesian products in reconstruction order, without
  ;; allocating pairs. Each patch at a site affects the same roots.
  (define count 0)
  (define groups
    (for/list ([patches (in-list grouped-alts)])
      (define refs (compute-referrers parents (get-starting-expr (car patches))))
      (define originals
        (for/list ([a (in-list starting-alts)]
                   #:when (hash-has-key? refs (val-idx (alt-expr a))))
          a))
      (define start count)
      (set! count (+ count (* (length patches) (length originals))))
      (list start patches originals)))

  (define (evaluate pctx score!)
    (define roots (map alt-expr starting-alts))
    (define error-bits (repr-error (block-repr-of (car roots))))
    (define-values (evaluate-roots compile-site)
      (compile-patches block (append roots (map alt-expr new-alts*))))
    (define cost (alt-block-costs block))
    (define sites
      (for/list ([group (in-list groups)]
                 #:when (pair? (third group)))
        (match-define (list start alts originals) group)
        (define site (get-starting-expr (car alts)))
        (define refs (compute-referrers parents site))
        (define run (compile-site refs))
        (define affected (map alt-expr originals))
        (define results (map val-idx affected))
        (define width (length results))
        (define patches (map alt-expr alts))
        ;; Ignore changes in DAG sharing during screening. Survivors get
        ;; exact costs after reconstruction, before entering the alt table.
        (define before (cost site))
        (define originals-costs (map cost affected))
        (define costs
          (for*/vector #:length (* width (length patches))
                       ([after (in-list (map cost patches))]
                        [original (in-list originals-costs)])
            (+ (- original before) after)))
        (define replacements (map val-idx patches))
        (define errors (make-vector width))
        (lambda (base-regs i exact)
          (for/fold ([prev #f])
                    ([replacement (in-list replacements)]
                     [base (in-range 0 (vector-length costs) width)])
            (define x (vector-ref base-regs replacement))
            (when (or (zero? base) (not (eqv? x prev)))
              (define regs (run x))
              (for ([reg (in-list results)]
                    [k (in-naturals)])
                (vector-set! errors k (error-bits (vector-ref regs reg) exact))))
            (for ([err (in-vector errors)]
                  [j (in-naturals base)])
              (score! i (+ start j) (vector-ref costs j) err))
            x))))
    (for ([(point exact) (in-pcontext pctx)]
          [i (in-naturals)])
      (define regs (evaluate-roots point))
      (for ([site (in-list sites)])
        (site regs i exact))))

  (timeline-event! 'eval)
  (define live?
    (if (or (<= count 4096) (flag-set? 'dump 'intermediates))
        (const #t)
        (atab-filter-patches table evaluate)))
  (define live
    (for*/list ([group (in-list groups)]
                #:do [(match-define (list start patches originals) group)
                      (define width (length originals))
                      (define refs
                        (delay
                          (compute-referrers parents (get-starting-expr (car patches)))))]
                [(patch i) (in-indexed (in-list patches))]
                [(orig j) (in-indexed (in-list originals))]
                #:when (live? (+ start (* i width) j)))
      (reconstruct-alt patch orig (force refs))))
  (timeline-push! 'count count (length live))
  (remove-duplicates live #:key (compose val-idx alt-expr)))

;; Finish iteration
(define (finalize-iter! table picked-alts patched spec-block)
  (when (flag-set? 'dump 'intermediates)
    (dump-intermediates! (*global-block*) patched spec-block))
  (define orig-all-alts (atab-active-alts table))
  (define orig-fresh-alts (atab-not-done-alts table))
  (define orig-done-alts (set-subtract orig-all-alts (atab-not-done-alts table)))

  (define-values (errss costs) (atab-eval-altns table (*global-block*) patched))
  (timeline-event! 'prune)
  (define table* (atab-add-altns table patched errss costs))
  (define final-fresh-set (list->seteq (atab-not-done-alts table*)))
  (define final-active-set (list->seteq (atab-active-alts table*)))
  (define final-done-set (set-subtract final-active-set final-fresh-set))
  (timeline-push! 'count
                  (+ (length patched) (length orig-fresh-alts) (length orig-done-alts))
                  (+ (set-count final-fresh-set) (set-count final-done-set)))

  (define data
    (hash 'new
          (list (length patched) (set-intersect-size patched final-fresh-set))
          'fresh
          (list (length orig-fresh-alts) (set-intersect-size orig-fresh-alts final-fresh-set))
          'done
          (list (- (length orig-done-alts) (length picked-alts))
                (- (set-intersect-size orig-done-alts final-done-set)
                   (set-intersect-size picked-alts final-done-set)))
          'picked
          (list (length picked-alts) (set-intersect-size picked-alts final-done-set))))
  (timeline-push! 'kept data)
  (define free-vars (block-free-vars (*global-block*)))
  (for ([altn (in-list patched)])
    (match (taylor-record altn)
      [(alt _ `(taylor ,start-expr ,transform ,var ,order) prevs)
       (define kept? (set-member? final-active-set altn))
       (define nvars (min (set-count (free-vars start-expr)) 2))
       (timeline-push! 'taylor-count (~a transform) order nvars 1 (if kept? 1 0))]
      [#f (void)]))

  (define repr (context-repr (*context*)))
  (timeline-push! 'min-error
                  (errors-score (atab-min-errors table*))
                  (format "~a" (representation-name repr)))
  table*)

(define (run-iteration! table global-spec-block spec-reducer)
  (define pending-alts (atab-not-done-alts table))
  (timeline-push-alts! table pending-alts global-spec-block)
  (define table* (atab-set-picked table pending-alts))

  (define vs (map alt-expr pending-alts))
  (define vs* (block-reachable (*global-block*) vs))

  (define results (generate-candidates (*global-block*) vs* global-spec-block spec-reducer))
  (define patched (reconstruct! table* pending-alts results))
  (finalize-iter! table* pending-alts patched global-spec-block))

(define (make-regime! block alts initial-v spec-block)
  (define repr (context-repr (*context*)))
  (define alt-costs (alt-block-costs block))

  (cond
    [(and (flag-set? 'reduce 'regimes)
          (> (length alts) 1)
          (equal? (representation-type repr) 'real)
          (not (null? (block-vars block)))
          (get-fpcore-impl 'if '() (list <bool> repr repr))
          (get-fpcore-impl '<= '() (list repr repr)))
     (define opts
       (pareto-regimes block
                       (sort alts < #:key (compose alt-costs alt-expr))
                       initial-v
                       (*pcontext*)
                       spec-block))
     (map (curry combine-alts block) opts)]
    [else
     (define scores (block-score-alts alts))
     (list (cdr (argmin car (map (λ (a s) (cons s a)) alts scores))))]))

(define (add-derivations! alts)
  (cond
    [(flag-set? 'generate 'proofs)
     (timeline-event! 'derivations)
     (add-derivations alts)]
    [else alts]))

(define (sort-alts block alts errss)
  ;; sort everything by error + cost
  (define alt-costs (alt-block-costs block))
  (define alts-to-be-sorted (map cons alts errss))
  (sort alts-to-be-sorted
        (lambda (x y)
          (or (< (errors-score (cdr x)) (errors-score (cdr y))) ; sort by error
              (and (equal? (errors-score (cdr x))
                           (errors-score (cdr y))) ; if error is equal sort by cost
                   (< (alt-costs (alt-expr (car x))) (alt-costs (alt-expr (car y)))))))))
