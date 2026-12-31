#lang racket

(require rackunit)
(require "../utils/common.rkt"
         "../syntax/matcher.rkt"
         "rules.rkt")

(provide rewrite-unsound?)

(define (undefined-conditions x)
  (reap [sow]
        (let loop ([expr x])
          (match expr
            [`(acos ,x) (sow `(< 1 (fabs ,x)))]
            [`(acosh ,x) (sow `(< ,x 1))]
            [`(asin ,x) (sow `(< 1 (fabs ,x)))]
            [`(atan2 ,y ,x) (sow `(and (== ,y 0) (== ,x 0)))]
            [`(atanh ,x) (sow `(<= 1 (fabs ,x)))]
            [`(fmod ,x ,y) (sow `(== ,y 0))]
            [`(lgamma ,x) (sow `(and (<= ,x 0) (integer? ,x)))]
            [`(log ,x) (sow `(<= ,x 0))]
            [`(log10 ,x) (sow `(<= ,x 0))]
            [`(log2 ,x) (sow `(<= ,x 0))]
            [`(logb ,x) (sow `(== ,x 0))]
            [`(remainder ,x ,y) (sow `(== ,y 0))]
            [`(sqrt ,x) (sow `(< ,x 0))]
            [`(tan ,x) (sow `(== (cos ,x) 0))]
            [`(tgamma ,x) (sow `(and (<= ,x 0) (integer? ,x)))]
            [`(pow ,a ,b)
             (sow `(and (< ,a 0) (even-denominator? ,b)))
             (sow `(and (== ,a 0) (< ,b 0)))]
            [`(/ ,a ,b) (sow `(== ,b 0))]
            [_ (void)])
          (when (list? expr)
            (for-each loop (cdr expr))))))

(define (reify c)
  (if c
      '(TRUE)
      '(FALSE)))

;; In general, the normal forms are:
;; - Only use ==, < conditions
;; - One side of a comparison is always a constant
;; - For ==, the constant is on the right

(define (rewrite-all expr a b)
  (let loop ([expr expr])
    (define expr*
      (match expr
        [(list op args ...) (cons op (map loop args))]
        [_ expr]))
    (define bindings (pattern-match a expr*))
    (if bindings
        (pattern-substitute b bindings)
        expr*)))

(define simplify-patterns
  (list '[(cos (neg a)) . (cos a)]
        '[(sin (neg a)) . (neg (sin a))]
        '[(cos (+ a (PI))) . (neg (cos a))]
        '[(cos (+ a (/ (PI) 2))) . (neg (sin a))]
        '[(cos (acos a)) . a]
        '[(cos (asin a)) . (sqrt (- 1 (* a a)))]
        '[(fabs (neg a)) . (fabs a)]
        '[(fabs (fabs a)) . (fabs a)]
        '[(pow x 2) . (* x x)]))

(define (simplify-expression expr)
  (for/fold ([expr expr]) ([(a b) (in-dict simplify-patterns)])
    (rewrite-all expr a b)))

(define (simplify-condition term)
  (match term
    [`(== ,(? number? a) ,(? number? b)) (reify (= a b))]
    [`(< ,(? number? a) ,(? number? b)) (reify (< a b))]
    [`(> ,(? number? a) ,(? number? b)) (reify (> a b))]
    [`(== (PI) ,(? number?)) '(FALSE)]
    [`(== ,(? number? a) ,b) `(== ,b ,a)] ; canonicalize
    [`(== (+ ,(? number? a) ,b) ,c) `(== (+ ,b ,a) ,c)] ; canonicalize
    [`(== (- ,(? number? a) ,b) ,c) `(== (neg (- ,b ,a)) ,c)] ; canonicalize
    [`(<= ,a ,b) `(or (< ,a ,b) (== ,a ,b))] ; canonicalize

    [`(== (cbrt ,a) 0) `(== ,a 0)]
    [`(== (sqrt ,a) 0) `(== ,a 0)]
    [`(== (neg ,a) 0) `(== ,a 0)]
    [`(== (fabs ,a) 0) `(== ,a 0)]
    [`(== (* ,a ,b) 0) `(or (== ,a 0) (== ,b 0))]
    [`(== (/ ,a ,b) 0) `(== ,a 0)]
    [`(== (pow ,a ,b) 0) `(and (== ,a 0) (> ,b 0))]

    [`(== (fabs ,a) 1) `(or (== ,a 1) (== ,a -1))]
    [`(== (+ ,x 1) 0) `(== ,x -1)]
    [`(== (- ,a 1) 0) `(== ,a 1)]
    [`(== (* ,a ,a) 1) `(== (fabs ,a) 1)]

    [`(< (* ,a ,a) 0) '(FALSE)]
    [`(< (sqrt ,a) 0) '(FALSE)]
    [`(< (fabs ,a) 0) '(FALSE)]
    [`(,(or '< '==) (cosh ,a) ,(? (conjoin number? (curryr < 1)))) '(FALSE)]
    [`(,(or '< '==) (exp ,a) ,(? (conjoin number? (curryr <= 0)))) '(FALSE)]
    [`(,(or '< '==) (* ,a ,a) ,(? (conjoin number? (curryr < 0)))) '(FALSE)]
    [`(,(or '< '==) (fabs ,a) ,(? (conjoin number? (curryr < 0)))) '(FALSE)]

    [`(< (/ 1 ,a) 0) `(< ,a 0)]
    [`(> (/ 1 ,a) 0) `(> ,a 0)]
    [`(< (/ -1 ,a) 0) `(> ,a 0)]
    [`(< (neg ,a) 0) `(> ,a 0)]
    [`(> (neg ,a) 0) `(< ,a 0)]
    [`(< (* 2 ,a) ,(? number? b)) `(< ,a ,(/ b 2))]
    [`(< (+ 1 ,a) 0) `(< ,a -1)]
    [`(< (/ ,x ,(? (conjoin number? positive?))) 0) `(< ,x 0)]
    [`(< (+ ,x 1) 0) `(< ,x -1)]
    [`(< (- ,a 1) ,(? number? b)) `(< ,a ,(+ b 1))]
    [`(< (- 1 ,x) 0) `(< 1 ,x)]
    [`(< (cbrt ,a) 0) `(< ,a 0)]

    [`(< (* ,a ,a) 1) `(< (fabs ,a) 1)]
    [`(< 1 (* ,a ,a)) `(< 1 (fabs ,a))]

    [`(== (+ ,x (sqrt (+ (* ,x ,x) 1))) 0) '(FALSE)]
    [`(== (+ ,x (sqrt (- (* ,x ,x) 1))) 0) '(FALSE)]
    [`(< (+ ,x (sqrt (+ (* ,x ,x) 1))) 0) '(FALSE)]
    [`(< (+ ,x (sqrt (- (* ,x ,x) 1))) 0) `(<= x -1)]

    [`(< 1 (fabs (,(or 'cos 'sin 'tanh) ,_))) '(FALSE)]
    [`(< (+ (* ,x ,x) (* ,y ,y)) 0) '(FALSE)]
    [`(== (+ (* ,x ,x) (* ,y ,y)) 0) `(and (== ,y 0) (== ,x 0))]
    [`(== (cos (atan2 ,y ,x)) 0) `(== ,x 0)]
    [`(and (== ,x ,(? number? a)) (== ,x ,(? number? b)))
     (if (= a b)
         `(== ,x ,a)
         '(FALSE))]

    [`(== (/ (+ 1 ,x) (- 1 ,x)) 0) `(== ,x -1)]
    [`(< (/ (+ 1 ,x) (- 1 ,x)) 0) `(< 1 (fabs x))]

    [`(== (+ (cos ,a) (cos ,b)) 0) `(or (== (cos (/ (+ ,a ,b) 2)) 0) (== (cos (/ (- ,a ,b) 2)) 0))]
    [`(== (cos (* 2 ,a)) 0) `(or (== (tan ,a) 1) (== (tan ,a) -1))]
    [`(== (tan ,a) 0) `(== (sin ,a) 0)]

    [`(even-denominator? (neg ,b)) `(even-denominator? ,b)]
    [`(even-denominator? (+ ,b 1)) `(even-denominator? ,b)]
    [`(even-denominator? (/ ,b 3)) `(even-denominator? ,b)]
    [`(even-denominator? ,(? rational? a))
     (if (even? (denominator a))
         '(TRUE)
         '(FALSE))]

    [`(and ,sub ...)
     (define subs (map (compose simplify-conditions list) sub))
     (define conjunctions (apply cartesian-product subs))
     (cons 'or
           (for/list ([conj (in-list conjunctions)])
             (match (set-remove conj '(TRUE))
               ['(FALSE) '(TRUE)]
               [(list a) a]
               [(list as ...) (cons 'and as)])))]
    [_ term]))

(define (simplify-conditions xs)
  (define simple1
    (reap [sow]
          (for ([x (remove-duplicates xs)])
            (define out (simplify-condition (simplify-expression x)))
            (match out
              [`(or ,terms ...) (for-each sow terms)]
              [`(FALSE) (void)]
              [_ (sow out)]))))
  (if (equal? simple1 xs)
      xs
      (simplify-conditions simple1)))

;; The prover must prove: rhs-bad => lhs-bad
;; IOW we can weaken the RHS or strengthen the LHS

(define soundness-proofs
  '((pow-plus (implies (< b -1) (< b 0)))
    (log-tan (implies (== (cos (* 2 x)) 1) (== (sin x) 0))
             (implies (== (cos (* 2 x)) -1) (== (cos x) 0)))
    (2-atan-fabs (implies (< 1 (fabs (/ (- 1 (* x x)) (+ 1 (* x x))))) (FALSE)))
    (sum-atan (implies (and (== (+ x y) 0) (== (* x y) 1)) (FALSE)))
    (diff-atan (implies (and (== (- x y) 0) (== (* x y) -1)) (FALSE)))
    (pow-sqr (implies (even-denominator? (* 2 b)) (even-denominator? b)))
    (hang-0p-tan (implies (== (cos (/ a 2)) 0) (== (cos a) -1)))
    (hang-0p-tan-rev (implies (== (cos a) -1) (== (cos (/ a 2)) 0)))
    (hang-0m-tan (implies (== (cos (/ (neg a) 2)) 0) (== (cos a) -1)))
    (hang-0m-tan-rev (implies (== (cos a) -1) (== (cos (/ (neg a) 2)) 0)))
    (tanh-sum (implies (== (* (tanh x) (tanh y)) -1) (FALSE)))
    (tanh-def-a (implies (== (+ (exp x) (exp (neg x))) 0) (FALSE)))
    (acosh-def (implies (< x -1) (< x 1))
               (implies (== x -1) (< x 1))
               (implies (< (fabs x) 1) (< x 1)))
    (acosh-def-rev (implies (< x 1) (or (< x -1) (== x -1) (< (fabs x) 1))))
    (sqrt-undiv (implies (< (/ x y) 0) (or (< x 0) (< y 0))))
    (sqrt-unprod (implies (< (* x y) 0) (or (< x 0) (< y 0))))
    (sqrt-pow2 (implies (and (< x 0) _) (< x 0)))
    (tan-sum-rev (implies (== (cos (+ x y)) 0) (== (* (tan x) (tan y)) 1)))
    (sum-log (implies (< (* x y) 0) (or (< x 0) (< y 0))))
    (diff-log (implies (< (/ x y) 0) (or (< x 0) (< y 0))))
    (exp-to-pow (implies (and a b) a))
    (acosh-2-rev (implies (< (fabs x) 1) (< x 1)))
    (tanh-acosh (implies (< (fabs x) 1) (< x 1)) (implies (== x 0) (< x 1)))
    (sinh-acosh (implies (< (fabs x) 1) (< x 1)))
    (hang-p0-tan (implies (== (cos (/ a 2)) 0) (== (sin a) 0)))
    (hang-m0-tan (implies (== (cos (/ a 2)) 0) (== (sin a) 0)))
    (pow-div (implies (< (- b c) 0) (or (< b 0) (> c 0)))
             (implies (even-denominator? (- b c)) (or (even-denominator? b) (even-denominator? c))))
    (pow-prod-up (implies (< (+ b c) 0) (or (< b 0) (< c 0)))
                 (implies (even-denominator? (+ b c))
                          (or (even-denominator? b) (even-denominator? c))))
    (pow-prod-down (implies (< (* b c) 0) (or (< b 0) (< c 0))))
    (log-pow-rev (implies (and a b) a) (implies (< (pow a b) 0) (< a 0)))
    (acos-half-asin (implies (< 1 (fabs (sqrt (/ (- 1 x) 2)))) (< 1 (fabs x)))
                    (implies (< 1 x) (< 1 (fabs x))))
    (acos-half-asin-rev (implies (< 1 (fabs x)) (or (< 1 x) (< 1 (fabs (sqrt (/ (- 1 x) 2)))))))
    (acos-half-acos (implies (< 1 (fabs (sqrt (/ (+ 1 x) 2)))) (< 1 (fabs x)))
                    (implies (< x -1) (< 1 (fabs x))))
    (acos-half-acos-rev (implies (< 1 (fabs x)) (or (< x -1) (< 1 (fabs (sqrt (/ (+ 1 x) 2)))))))
    (div-sub-halving (implies (== (- (* 1/2 c) (* 1/2 d)) 0) (== (- c d) 0)))
    (tan-pi-reduce (implies (== (cos (* (remainder x 1) (PI))) 0) (== (cos (* x (PI))) 0)))
    (tan-deg-reduce (implies (== (cos (* (/ (remainder x 180) 180) (PI))) 0)
                             (== (cos (* (/ x 180) (PI))) 0)))))

(define (execute-proof proof terms)
  (for/fold ([terms (simplify-conditions terms)]) ([step (in-list proof)])
    (match-define `(implies ,a ,b) step)
    (simplify-conditions (map (curryr rewrite-all a b) terms))))

(define (rewrite-unsound? lhs rhs [proof '()])
  (define lhs-bad (simplify-conditions (undefined-conditions lhs)))
  (define rhs-bad (execute-proof proof (undefined-conditions rhs)))
  (define extra (set-remove (set-subtract rhs-bad lhs-bad) '(FALSE)))
  (if (empty? extra)
      (values #f #f)
      (values lhs-bad extra)))

(define (potentially-unsound)
  (for ([rule (in-list (*rules*))])
    (test-case (~a (rule-name rule))
      (define proof (dict-ref soundness-proofs (rule-name rule) '()))
      (define-values (lhs-bad rhs-bad) (rewrite-unsound? (rule-input rule) (rule-output rule) proof))
      (when rhs-bad
        (with-check-info (['lhs-bad lhs-bad]) (check-false rhs-bad))))))

(module+ test
  (potentially-unsound))
