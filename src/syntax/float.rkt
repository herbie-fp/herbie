#lang racket

(require math/base
         math/bigfloat
         (except-in math/flonum flonums-between))
(require "../utils/common.rkt"
         "../syntax/types.rkt"
         "../utils/errors.rkt"
         "../utils/unsafe.rkt")

(provide repr-error
         repr-infinite?
         midpoint
         two-midpoints
         random-generate
         </total
         <=/total
         value->string
         value->json
         json->value
         real->repr
         repr->real)

(define (repr-infinite? x repr)
  (match (representation-type repr)
    ['bool #f]
    ['real
     (if (or (eq? repr <binary32>) (eq? repr <binary64>))
         (infinite? x)
         (bfinfinite? ((representation-repr->bf repr) x)))]))

(define (repr-ulps repr)
  (match (representation-type repr)
    [`(array ,_ ...)
     (define slot-ulps (map repr-ulps (array-representation-slots repr)))
     (lambda (x y)
       (for/sum ([ulps (in-list slot-ulps)] [x1 (in-vector x)] [y1 (in-vector y)]) (ulps x1 y1)))]
    ['bool (lambda (x y) (if (equal? x y) 1 2))]
    ['real
     (define ->ordinal (representation-repr->ordinal repr))
     (define special? (representation-special-value? repr))
     (define max-error (expt 2 (representation-total-bits repr)))
     (define finite-ulps
       (if (eq? repr <binary64>)
           (lambda (x y)
             (if (fl= x y)
                 1
                 (+ 1 (abs (flonums-between x y)))))
           (lambda (x y) (+ 1 (abs (- (->ordinal y) (->ordinal x)))))))
     (lambda (x y)
       (if (or (special? x) (special? y))
           max-error
           (finite-ulps x y)))]))

(define (repr-error repr)
  (define ulps (repr-ulps repr))
  (lambda (x y) (ulps->bits (ulps x y))))

;; Returns the midpoint of the representation's ordinal values,
;; not the real-valued midpoint
(define (midpoint p1 p2 repr)
  (match (representation-type repr)
    ['bool (and p1 p2)]
    ['real
     ((representation-ordinal->repr repr) (floor (/ (+ ((representation-repr->ordinal repr) p1)
                                                       ((representation-repr->ordinal repr) p2))
                                                    2)))]))

(define (repr-round repr dir point)
  ((representation-repr->bf repr) (parameterize ([bf-rounding-mode dir])
                                    ((representation-bf->repr repr) point))))

(define (two-midpoints repr lo hi)
  ; Midpoint is taken in repr-space, but values are stored in bf
  (define <-ordinal (compose (representation-repr->bf repr) (representation-ordinal->repr repr)))
  (define ->ordinal (compose (representation-repr->ordinal repr) (representation-bf->repr repr)))

  (define lower (<-ordinal (floor (/ (+ (->ordinal hi) (->ordinal lo)) 2))))
  (define higher (repr-round repr 'up (bfnext lower))) ; repr-next

  (and (bf>= lower lo)
       (bf<= higher hi) ; False if lo and hi were already close together
       (cons lower higher)))

(define (ulps->bits x)
  ;; Keep the fixnum check so Racket can specialize real->double-flonum.
  (if (fixnum? x)
      (case x
        [(1) 0.0]
        [(2) 1.0]
        [else (fl/ (fllog (real->double-flonum x)) (fllog 2.0))])
      (fl/ (fllog (real->double-flonum x)) (fllog 2.0))))

(define (random-generate repr)
  (match (representation-type repr)
    ['bool (zero? (random-integer 0 2))]
    ['real
     (define bits (sub1 (representation-total-bits repr)))
     ((representation-ordinal->repr repr) (random-integer (- (expt 2 bits)) (expt 2 bits)))]))

(define (=/total x1 x2 repr)
  (define ->ordinal (representation-repr->ordinal repr))
  (define special? (representation-special-value? repr))
  (or (= (->ordinal x1) (->ordinal x2)) (and (special? x1) (special? x2))))

(define (</total x1 x2 repr)
  (define special? (representation-special-value? repr))
  (cond
    [(special? x1) #f]
    [(special? x2) #t]
    [(or (eq? repr <binary32>) (eq? repr <binary64>)) (< x1 x2)]
    [else
     (define ->ordinal (representation-repr->ordinal repr))
     (< (->ordinal x1) (->ordinal x2))]))

(define (<=/total x1 x2 repr)
  (or (</total x1 x2 repr) (=/total x1 x2 repr)))

(define (value->json x repr)
  (match x
    [(? vector?)
     (for/list ([v (in-vector x)]
                [slot (in-list (array-representation-slots repr))])
       (value->json v slot))]
    [(? real?)
     (match x
       [(? rational?) x]
       [(or -inf.0 -inf.f) (hash 'type "real" 'value "-inf")]
       [(or +inf.0 +inf.f) (hash 'type "real" 'value "+inf")]
       [(or +nan.0 +nan.f) (hash 'type "real" 'value "NaN")])]
    [_
     (hash 'type
           (~a (representation-name repr))
           'ordinal
           (~a ((representation-repr->ordinal repr) x)))]))

(define (json->value x repr)
  (match x
    [(? list?)
     (for/vector ([v (in-list x)]
                  [slot (in-list (array-representation-slots repr))])
       (json->value v slot))]
    [(? real?) (exact->inexact x)]
    [(? hash?)
     (match (hash-ref x 'type)
       ["real"
        (match (hash-ref x 'value)
          ["-inf" -inf.0]
          ["+inf" +inf.0]
          ["NaN" +nan.0]
          [_ +nan.0])]
       [_ ((representation-ordinal->repr repr) (string->number (hash-ref x 'ordinal)))])]))

(define (value->string n repr)
  ;; Prints a number with relatively few digits
  (define ->bf (representation-repr->bf repr))
  (define <-bf (representation-bf->repr repr))
  ;; Linear search because speed not an issue
  (let loop ([precision 16])
    (cond
      [(> precision (*max-mpfr-prec*))
       (warn 'value-to-string #:url "faq.html#value-to-string" "Could not uniquely print ~a" n)
       n]
      [else
       (parameterize ([bf-precision precision])
         (define bf (->bf n))
         (if (=/total n (<-bf bf) repr)
             (match (bigfloat->string bf)
               ["-inf.bf" "-inf.0"]
               ["+inf.bf" "+inf.0"]
               ["+nan.bf" "+nan.0"]
               [x x])
             (loop (+ precision 4))))]))) ; 2^4 > 10

(define (real->repr x repr)
  (match (representation-type repr)
    [`(array ,_ ...)
     (for/vector ([v (in-vector x)]
                  [slot (in-list (array-representation-slots repr))])
       (real->repr v slot))]
    ['real
     (parameterize ([bf-precision (representation-total-bits repr)])
       ((representation-bf->repr repr) (bf x)))]
    ['bool x]))

(define (repr->real x repr)
  (match (representation-type repr)
    [`(array ,_ ...)
     (for/vector ([v (in-vector x)]
                  [slot (in-list (array-representation-slots repr))])
       (repr->real v slot))]
    ['real (bigfloat->real ((representation-repr->bf repr) x))]
    ['bool x]))

(module+ test
  (require rackunit)

  (define bigfloat-repr
    (make-representation #:name 'test
                         #:bf->repr identity
                         #:repr->bf bf
                         #:ordinal->repr identity
                         #:repr->ordinal identity
                         #:total-bits 1
                         #:special-value? (const #f)))

  (check-true (repr-infinite? +inf.0 <binary32>))
  (check-true (repr-infinite? -inf.0 <binary64>))
  (check-false (repr-infinite? 1.0 <binary32>))
  (check-false (repr-infinite? +nan.0 <binary64>))
  (check-false (repr-infinite? #t <bool>))
  (check-true (repr-infinite? +inf.0 bigfloat-repr)))
