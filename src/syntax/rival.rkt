;; A narrow shim for Rival's "machine" abstraction.
;; A Rival "machine" performs real evaluation for multiple expressions on a point.
;;
;; Ensure this file has minimal dependencies since `<herbie>/syntax/syntax.rkt`
;; requires the file to synthesize floating-point implementations!
;;

#lang racket

(require rival)

(require "../config.rkt"
         "../core/arrays.rkt"
         "../utils/errors.rkt"
         "../utils/timeline.rkt"
         "../syntax/types.rkt"
         "../syntax/block.rkt")

(define (repr->disc-type repr)
  (cond
    [(eq? repr <bool>) 'bool]
    [(eq? repr <binary32>) 'f32]
    [(eq? repr <binary64>) 'f64]
    [else (error 'repr->disc-type "unsupported repr ~a" (representation-name repr))]))

(define (repr->disc-convert repr)
  (if (eq? repr <bool>)
      (discretization-convert boolean-discretization)
      (representation-bf->repr repr)))

;; Rival requires that all discretizations share the target precision for now
(define (make-discretizations reprs)
  (define target (apply max (map representation-total-bits reprs)))
  (cons (struct-copy discretization boolean-discretization [target target])
        (for/list ([repr (in-list reprs)])
          (discretization (repr->disc-type repr) target (repr->disc-convert repr)))))

(provide (struct-out real-compiler)
         ival
         ival?
         ival-lo
         ival-hi
         (contract-out
          [make-real-compiler
           (->i ([block block?] [vs (listof val?)]
                                [reprs
                                 (vs)
                                 (and/c (listof representation?)
                                        (lambda (reprs) (= (length vs) (length reprs))))])
                (#:pre [pre any/c])
                [c real-compiler?])]
          [real-apply (->* (real-compiler? vector?) (any/c) (values symbol? any/c))]
          [real-compiler-analyze (->* (real-compiler? (vectorof ival?)) (any/c) (listof any/c))]))

(define (expr-size expr)
  (if (list? expr)
      (apply + 1 (map expr-size (cdr expr)))
      1))

;; Herbie's wrapper around the Rival machine abstraction.
(struct real-compiler
        (pre vars var-reprs exprs reprs machine dump-file assemble-point assemble-output))

;; Creates a Rival machine.
(define (make-real-compiler block vs output-reprs #:pre [pre '(TRUE)])
  (define specs (map (block-exprs block) vs))
  (define ctxs
    (for/list ([repr (in-list output-reprs)])
      (context (block-vars block) repr (block-var-reprs block))))
  (define-values (specs* ctxs* pre* assemble-point assemble-output flattened-reprs)
    (flatten-arrays-for-rival specs ctxs pre))
  (define vars (context-vars (first ctxs*)))

  ; create the machine
  (define exprs (cons `(assert ,pre*) specs*))
  (define discs (make-discretizations flattened-reprs))
  (define machine
    (parameterize ([*rival-max-precision* (*max-mpfr-prec*)])
      (rival-compile exprs vars discs)))
  (timeline-push! 'compiler
                  (apply + 1 (expr-size pre*) (map expr-size specs*))
                  (+ (length vars) (rival-profile machine 'instructions)))

  (define dump-file
    (cond
      [(flag-set? 'dump 'rival)
       (define dump-dir "dump-rival")
       (make-directory* dump-dir)
       (define dump-file
         (for/or ([i (in-naturals)])
           (with-handlers ([exn:fail:filesystem:exists? (const #f)])
             (open-output-file (build-path dump-dir (format "~a.rival" i)) #:exists 'error))))
       (pretty-print `(set-precision ,@(map representation-name flattened-reprs)) dump-file 1)
       (pretty-print `(define (f ,@vars)
                        ,@exprs)
                     dump-file
                     1)
       (flush-output dump-file)
       dump-file]
      [else #f]))

  ; wrap it with useful information for Herbie
  (real-compiler pre
                 (list->vector vars)
                 (list->vector (context-var-reprs (first ctxs*)))
                 specs*
                 (list->vector flattened-reprs)
                 machine
                 dump-file
                 assemble-point
                 assemble-output))

(define (value->readable-string x)
  (match x
    [(? flonum?) (format "#i~a" x)] ; The #i explicitly means nearest float
    [(? boolean?) (~a x)]))

;; Runs a Rival machine on an input point.
(define (real-apply compiler pt [hint #f])
  (match-define (real-compiler _ vars _ _ _ machine dump-file _ _) compiler)
  (define start (current-inexact-milliseconds))
  (when dump-file
    (define args (map value->readable-string (vector->list pt)))
    (fprintf dump-file "(eval f ~a)\n" (string-join args " "))
    (flush-output dump-file))
  (define-values (status value)
    (with-handlers ([exn:rival:invalid? (lambda (e) (values 'invalid #f))]
                    [exn:rival:unsamplable? (lambda (e) (values 'exit #f))])
      (parameterize ([*rival-max-iterations* 5])
        (define value
          (rest (vector->list (rival-apply/f64 machine pt hint)))) ; rest = drop precondition
        (values 'valid value))))
  (when dump-file
    (fprintf dump-file "(check-answer ~a)\n" (string-join (map ~a (cons status (or value '()))) " "))
    (flush-output dump-file))
  (when (> (rival-profile machine 'bumps) 0)
    (warn 'ground-truth
          "Could not converge on a ground truth"
          #:extra (for/list ([var (in-vector vars)]
                             [val (in-vector pt)])
                    (format "~a = ~a" var val))))
  (timeline-push!/unsafe 'outcomes
                         (- (current-inexact-milliseconds) start)
                         (rival-profile machine 'iterations)
                         (symbol->string status)
                         1)
  (values status value))

;; Returns whether the machine is guaranteed to raise an exception
;; for the given inputs range. The result is an interval representing
;; how certain the result is: no, maybe, yes.
(define (real-compiler-analyze compiler input-ranges [hint #f])
  (rival-analyze-with-hints (real-compiler-machine compiler) input-ranges hint))

(module+ test
  (require rackunit)
  (define <b64> <binary64>)
  (define vec-repr (make-array-representation <b64> <b64> <b64>))
  (define vec-ctx (context '(v) vec-repr (list vec-repr)))
  (define-values (specs* ctxs* pre* _assemble-pt _assemble-out reprs*)
    (flatten-arrays-for-rival (list 'v) (list vec-ctx) 'TRUE))
  (check-equal? specs* '(v_0 v_1 v_2))
  (check-equal? (map context-vars ctxs*) '((v_0 v_1 v_2)))
  (check-equal? (map context-var-reprs ctxs*) (list (list <b64> <b64> <b64>)))
  (check-equal? reprs* (list <b64> <b64> <b64>))
  (check-equal? (_assemble-out '(1 2 3)) '(#(1 2 3)))
  (check-equal? pre* 'TRUE))
