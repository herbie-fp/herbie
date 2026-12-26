#lang racket

(require "../syntax/float.rkt"
         "../core/programs.rkt"
         "../syntax/types.rkt"
         "../syntax/platform.rkt"
         "../core/alternative.rkt")

(provide make-points-json
         regime-var
         regime-splitpoints
         real->ordinal
         splitpoints->json)

(define (bits->tenths x)
  (define rounded (round (* (inexact->exact x) 10)))
  (exact->inexact (/ rounded 10)))

(define (splitpoints->json vars alt repr)
  (for/list ([var (in-list vars)])
    (define split-var? (equal? var (regime-var alt)))
    (if split-var?
        (for/list ([val (regime-splitpoints alt)])
          (real->ordinal (repr->real val repr) repr))
        '())))

(define (make-points-json result-hash)
  (define backend (hash-ref result-hash 'backend))
  (define vars (hash-ref backend 'vars))
  (define var-reprs
    (for/list ([name (in-list (hash-ref backend 'var-reprs))])
      (get-representation (read (open-input-string name)))))
  (define test-points (map first (hash-ref backend 'pcontext)))

  (define start-errors (hash-ref (hash-ref backend 'start) 'errors))
  (define target-errors (map (curryr hash-ref 'errors) (hash-ref backend 'target)))
  (define end-errors (map (curryr hash-ref 'errors) (hash-ref backend 'end)))

  ; Immediately convert points to reals to handle posits
  (define ordinal-points
    (for/list ([point (in-list test-points)])
      (for/list ([x (in-list point)]
                 [repr (in-list var-reprs)])
        ((representation-repr->ordinal repr) (json->value x repr)))))

  (define-values (mins maxs)
    (for/fold ([mins #f]
               [maxs #f])
              ([point (in-list ordinal-points)])
      (values (if mins
                  (map min point mins)
                  point)
              (if maxs
                  (map max point maxs)
                  point))))

  (define bits (hash-ref backend 'bits))
  (define start-error
    (for/list ([err (in-list start-errors)])
      (bits->tenths err)))
  (define target-error
    (for/list ([alt-error (in-list target-errors)])
      (for/list ([err (in-list alt-error)])
        (bits->tenths err))))
  (define end-error
    (for/list ([err (in-list (car end-errors))])
      (bits->tenths err)))

  (define target-error-entries
    (for/list ([i (in-naturals)]
               [error-value (in-list target-error)])
      (cons (format "target~a" (+ i 1)) error-value)))

  (define error-entries
    (list* (cons "start" start-error) (cons "end" end-error) target-error-entries))

  (define ticks
    (for/list ([var (in-list vars)]
               [idx (in-naturals)]
               [min-ordinal (in-list mins)]
               [max-ordinal (in-list maxs)]
               [repr (in-list var-reprs)]
               ; We want to bail out since choose-ticks will crash otherwise
               #:unless (equal? min-ordinal max-ordinal))
      (define min-val (repr->real ((representation-ordinal->repr repr) min-ordinal) repr))
      (define max-val (repr->real ((representation-ordinal->repr repr) max-ordinal) repr))
      (define real-ticks (choose-ticks min-val max-val repr))
      (for/list ([val (in-list real-ticks)])
        (define tick-str
          (if (or (= val 0) (< 0.01 (abs val) 100))
              (~r (exact->inexact val) #:precision 4)
              (string-replace (~r val #:notation 'exponential #:precision 0) "1e" "e")))
        (list tick-str (real->ordinal val repr)))))

  (define splitpoints (hash-ref (car (hash-ref backend 'end)) 'splitpoints))

  ; NOTE ordinals currently remain numeric; if we need to detect truncation
  ; in JSON, we can switch to string encoding.
  ; Fields:
  ;   bits: int representing the maximum possible bits of error
  ;   vars: array of n string variable names
  ;   points: array of size m like [[x0, x1, ..., xn], ...] where x0 etc.
  ;     are ordinals representing the real input values
  ;   error: JSON dictionary where keys are {start, end, target1, ..., targetn}.
  ;          Each key's value holds an array like [y0, ..., ym] where y0 etc are
  ;          bits of error for the output on each point
  ;   ticks_by_varidx: array of size n where each entry is [label, ordinal] pairs
  ;   splitpoints_by_varidx: array of size n where each entry has ordinal splitpoints
  `#hasheq((bits . ,bits)
           (vars . ,vars)
           (points . ,ordinal-points)
           (error . ,error-entries)
           (ticks_by_varidx . ,ticks)
           (splitpoints_by_varidx . ,splitpoints)))
;;  Repr conversions

(define (ordinal->real x repr)
  (repr->real ((representation-ordinal->repr repr) x) repr))

(define (real->ordinal x repr)
  ((representation-repr->ordinal repr) (real->repr x repr)))

(define (first-power10 min max repr)
  (define value
    (cond
      [(negative? max) (- (expt 10 (ceiling (/ (log (- max)) (log 10)))))]
      [else (expt 10 (floor (/ (log max) (log 10))))]))
  (if (<= value min) #f value))

(define (clamp x lo hi)
  (min hi (max x lo)))

(define (choose-between min max number repr)
  ; Returns a given number of ticks, roughly evenly spaced, between min and max
  ; For any tick, n divisions below max, the tick is an ordinal corresponding to:
  ;  (a) a power of 10 between n and (n + ε) divisions below max where ε is some tolerance, or
  ;  (b) a value, n divisions below max
  (define sub-range (round (/ (- max min) (add1 number))))
  (define (near x n)
    (and (<= x n) (<= (abs (/ (- x n) sub-range)) 0.2))) ; <- tolerance
  (for/list ([itr (in-range 1 (add1 number))])
    (define power10
      (first-power10 (ordinal->real (clamp (- max (* (add1 itr) sub-range)) min max) repr)
                     (ordinal->real (clamp (- max (* itr sub-range)) min max) repr)
                     repr))
    (if (and power10 (near (real->ordinal power10 repr) (- max (* itr sub-range))))
        (real->ordinal power10 repr)
        (- max (* itr sub-range)))))

(define (pick-spaced-ordinals necessary min max number repr)
  (define sub-range (/ (- max min) number)) ; size of a division on the ordinal range
  (define necessary* ; filter out necessary points that are too close
    (let loop ([necessary necessary])
      (cond
        [(< (length necessary) 2) necessary]
        [(< (- (cadr necessary) (car necessary)) sub-range) (loop (cdr necessary))]
        [else (cons (car necessary) (loop (cdr necessary)))])))
  (define all
    (let loop ([necessary necessary*]
               [min* min]
               [start 0])
      (cond
        [(>= start number) '()]
        [(empty? necessary) (choose-between min* max (- number start) repr)]
        [else
         (define idx
           (for/first ([i (in-range number)]
                       #:when (<= (- (first necessary) (+ min (* i sub-range))) sub-range))
             i))
         (append (choose-between min* (first necessary) (- idx start) repr)
                 (loop (cdr necessary) (first necessary) (add1 idx)))])))
  (sort (append all necessary*) <))

(define (choose-ticks min max repr)
  (define tick-count 13)
  (define necessary
    (map (curryr real->ordinal repr) (filter (λ (x) (<= min x max)) (list min -1.0 0.0 1.0 max))))
  (map (curryr ordinal->real repr)
       (pick-spaced-ordinals necessary
                             (real->ordinal min repr)
                             (real->ordinal max repr)
                             tick-count
                             repr)))

(define/contract (regime-info altn)
  (-> alt? (or/c (listof sp?) #f))
  (let loop ([altn altn])
    (match altn
      [(alt _ `(regimes ,splitpoints) prevs) splitpoints]
      [(alt _ _ (list)) #f]
      [(alt _ _ (list prev _ ...)) (loop prev)])))

(define (regime-splitpoints altn)
  (map sp-point (drop-right (regime-info altn) 1)))

(define/contract (regime-var altn)
  (-> alt? (or/c expr? #f))
  (define info (regime-info altn))
  (and info (sp-bexpr (car info))))

(module+ test
  (require rackunit
           "../syntax/load-platform.rkt")
  (activate-platform! "herbie20")
  (define result
    (hasheq 'backend
            (hasheq 'vars
                    '("x" "y")
                    'var-reprs
                    '("binary32" "binary64")
                    'bits
                    96
                    'pcontext
                    '(((1.0 2.0) 0) ((2.0 3.0) 0))
                    'start
                    (hasheq 'errors '(0.0 1.0))
                    'target
                    '()
                    'end
                    (list (hasheq 'errors '(0.0 1.0) 'splitpoints '(() ()))))))
  (define points (make-points-json result))
  (check-equal? (hash-ref points 'vars) '("x" "y"))
  (check-equal? (hash-ref points 'bits) 96)
  (check-equal? (hash-ref points 'points)
                (list (list ((representation-repr->ordinal <binary32>) 1.0)
                            ((representation-repr->ordinal <binary64>) 2.0))
                      (list ((representation-repr->ordinal <binary32>) 2.0)
                            ((representation-repr->ordinal <binary64>) 3.0)))))
