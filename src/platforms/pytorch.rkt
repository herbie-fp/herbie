#lang s-exp "../syntax/platform-language.rkt"

;; PyTorch platform

(require math/flonum
         ffi/unsafe)

(define 64bit-move-cost   2.25)
(define 32bit-move-cost   1.0)
(define boolean-move-cost 0.25)

(define c-libm (ffi-lib #f))

(define sinf-impl
  (get-ffi-obj 'sinf c-libm (_fun _float -> _float)))

(define sin-impl
  (get-ffi-obj 'sin c-libm (_fun _double -> _double)))

(define (sincf-impl x)
  (if (= x 0)
      1.0
      (let ([product (flsingle (* (flsingle pi) x))])
        (flsingle (/ (sinf-impl product) product)))))

(define (sinc-impl x)
  (if (= x 0)
      1.0
      (let ([product (* pi x)])
        (/ (sin-impl product) product))))

(define expf-impl
  (get-ffi-obj 'expf c-libm (_fun _float -> _float)))

(define exp2f-impl
  (get-ffi-obj 'exp2f c-libm (_fun _float -> _float)))

(define log1pf-impl
  (get-ffi-obj 'log1pf c-libm (_fun _float -> _float)))

(define exp-impl
  (get-ffi-obj 'exp c-libm (_fun _double -> _double)))

(define exp2-impl
  (get-ffi-obj 'exp2 c-libm (_fun _double -> _double)))

(define log1p-impl
  (get-ffi-obj 'log1p c-libm (_fun _double -> _double)))

(define truncf-impl
  (get-ffi-obj 'truncf c-libm (_fun _float -> _float)))

(define trunc-impl
  (get-ffi-obj 'trunc c-libm (_fun _double -> _double)))

(define fmaf-impl
  (get-ffi-obj 'fmaf c-libm (_fun _float _float _float -> _float)))

(define fma-impl
  (get-ffi-obj 'fma c-libm (_fun _double _double _double -> _double)))

(define copysignf-impl
  (get-ffi-obj 'copysignf c-libm (_fun _float _float -> _float)))

(define (erff-impl x)
  (let* ([t (flsingle (/ 1.0 (fmaf-impl 0.3275911 (abs x) 1.0)))]
         [r (fmaf-impl
             (fmaf-impl
              (fmaf-impl
               (fmaf-impl 1.061405429 t -1.453152027)
               t
               1.421413741)
              t
              -0.284496736)
             t
             0.254829592)]
         [square (flsingle (* x x))]
         [exponential (expf-impl (- square))]
         [result (fmaf-impl (flsingle (* (- exponential) t)) r 1.0)])
    (copysignf-impl result x)))

(define (sigmoidf-impl x)
  (flsingle (/ 1.0 (flsingle (+ 1.0 (expf-impl (- x)))))))

(define (sigmoid-impl x)
  (/ 1.0 (+ 1.0 (exp-impl (- x)))))

(define (lerpf-impl start end weight)
  (let ([difference (flsingle (- end start))])
    (if (< (abs weight) 0.5)
        (fmaf-impl weight difference start)
        (fmaf-impl (flsingle (- weight 1.0)) difference end))))

(define (lerp-impl start end weight)
  (let ([difference (- end start)])
    (if (< (abs weight) 0.5)
        (fma-impl weight difference start)
        (fma-impl (- weight 1.0) difference end))))

(define (addcmulf-impl input x y)
  (if (eq? (system-type 'os) 'windows)
      (flsingle (+ input (flsingle (* x y))))
      (fmaf-impl x y input)))

(define (addcmul-impl input x y)
  (if (eq? (system-type 'os) 'windows)
      (let ([product (* x y)])
        (+ input product))
      (fma-impl x y input)))

(define (addcdivf-impl input x y)
  (flsingle (+ input (flsingle (/ x y)))))

(define (addcdiv-impl input x y)
  (+ input (/ x y)))

(define (fracf-impl x)
  (flsingle (- x (truncf-impl x))))

(define (frac-impl x)
  (- x (trunc-impl x)))

(define (signf-impl x)
  (cond
    [(> x 0) 1.0]
    [(< x 0) -1.0]
    [else 0.0]))

(define sign-impl signf-impl)

(define ((make-logaddexp-impl round* exp* log1p*) x y)
  (if (and (= x y) (infinite? x))
      x
      (let* ([difference (round* (- x y))]
             [correction (log1p* (exp* (- (abs difference))))])
        (round* (+ (max x y) correction)))))

(define ((make-logaddexp2-impl round* exp2* log1p* inv-log-2) x y)
  (if (and (= x y) (infinite? x))
      x
      (let* ([difference (round* (- x y))]
             [log-term (log1p* (exp2* (- (abs difference))))]
             [correction (round* (* log-term inv-log-2))])
        (round* (+ (max x y) correction)))))

(define logaddexpf-impl
  (make-logaddexp-impl flsingle expf-impl log1pf-impl))

(define logaddexp-impl
  (make-logaddexp-impl values exp-impl log1p-impl))

(define inv-log-2.f32
  (flsingle (/ 1.0 0.693147180559945309417232121458176)))

(define inv-log-2.f64
  (/ 1.0 0.693147180559945309417232121458176))

(define logaddexp2f-impl
  (make-logaddexp2-impl
   flsingle exp2f-impl log1pf-impl inv-log-2.f32))

(define logaddexp2-impl
  (make-logaddexp2-impl
   values exp2-impl log1p-impl inv-log-2.f64))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;; BOOLEAN ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-representation <bool> #:cost boolean-move-cost)

(define-operations () <bool>
    [true  #:spec (TRUE)  #:impl (const true)  #:fpcore TRUE  #:cost boolean-move-cost]
    [false #:spec (FALSE) #:impl (const false) #:fpcore FALSE #:cost boolean-move-cost])

(define-operations ([x <bool>] [y <bool>]) <bool>
    [and #:spec (and x y) #:impl (lambda v (andmap values v)) #:cost 0.75]
    [or  #:spec (or x y)  #:impl (lambda v (ormap values v))  #:cost 0.5])

(define-operation (not [x <bool>]) <bool>
    #:spec (not x) #:impl not #:cost 0.5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;; BINARY 32 ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-representation <binary32> #:cost 32bit-move-cost)

(define-operation (where.f32 [c <bool>] [t <binary32>] [f <binary32>]) <binary32>
    #:spec (if c t f) #:impl if-impl #:cost 9.25)

(define-operation (neg.f32 [x <binary32>]) <binary32>
    #:spec (neg x) #:impl (compose flsingle -)
    #:fpcore (! :precision binary32 (- x)) #:cost 1.75)

(define-operations ([x <binary32>] [y <binary32>]) <bool>
    [eq.f32 #:spec (== x y) #:impl =          #:cost 7.75]
    [ne.f32 #:spec (!= x y) #:impl (negate =) #:cost 8.25]
    [lt.f32 #:spec (< x y)  #:impl <          #:cost 8.25]
    [gt.f32 #:spec (> x y)  #:impl >          #:cost 8.25]
    [le.f32 #:spec (<= x y) #:impl <=         #:cost 8]
    [ge.f32 #:spec (>= x y) #:impl >=         #:cost 9.25])

(define-operations () <binary32> #:fpcore (! :precision binary32 _)
    [PI.f32       #:spec (PI)       #:impl (const (flsingle pi))      #:fpcore PI       #:cost 32bit-move-cost]
    [E.f32        #:spec (E)        #:impl (const (flsingle (exp 1))) #:fpcore E        #:cost 32bit-move-cost]
    [INFINITY.f32 #:spec (INFINITY) #:impl (const +inf.0)             #:fpcore INFINITY #:cost 32bit-move-cost]
    [NAN.f32      #:spec (NAN)      #:impl (const +nan.0)             #:fpcore NAN      #:cost 32bit-move-cost])

(define-operations ([x <binary32>] [y <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [add.f32      #:spec (+ x y)        #:impl (compose flsingle +)   #:cost 3.25]
    [sub.f32      #:spec (- x y)        #:impl (compose flsingle -)   #:cost 3]
    [mul.f32      #:spec (* x y)        #:impl (compose flsingle *)   #:cost 2.75]
    [div.f32      #:spec (/ x y)        #:impl (compose flsingle /)   #:cost 2.75]
    [pow.f32      #:spec (pow x y)      #:impl (from-libm 'powf)      #:cost 165]
    [copysign.f32 #:spec (copysign x y) #:impl (from-libm 'copysignf) #:cost 8.5]
    [fmax.f32     #:spec (fmax x y)     #:impl (from-libm 'fmaxf)     #:cost 8.5]
    [fmin.f32     #:spec (fmin x y)     #:impl (from-libm 'fminf)     #:cost 8.25]
    [fmod.f32     #:spec (fmod x y)     #:impl (from-libm 'fmodf)     #:cost 34.25])

(define-operation (atan2.f32 [y <binary32>] [x <binary32>]) <binary32>
    #:spec (atan2 y x) #:impl (from-libm 'atan2f)
    #:fpcore (! :precision binary32 (atan2 y x)) #:cost 87.5)

(define-operations ([x <binary32>] [y <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [logaddexp.f32    #:spec (log (+ (exp x) (exp y)))     #:impl logaddexpf-impl  #:cost 121    #:fpcore (logaddexp x y)]
    [logaddexp2.f32   #:spec (log2 (+ (exp2 x) (exp2 y)))  #:impl logaddexp2f-impl #:cost 90.25  #:fpcore (logaddexp2 x y)]
    [xlogy.f32        #:spec (if (== x 0) 0 (* x (log y))) #:impl (from-rival)     #:cost 65.5   #:fpcore (xlogy x y)]
    [floor_divide.f32 #:spec (floor (/ x y))               #:impl (from-rival)     #:cost 58.75  #:fpcore (floor_divide x y)]
    [remainder.f32    #:spec (- x (* y (floor (/ x y))))   #:impl (from-rival)     #:cost 40     #:fpcore (remainder x y)])

(define-operations ([x <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [abs.f32    #:spec (fabs x)   #:impl (from-libm 'fabsf)    #:cost 1.75]
    [acos.f32   #:spec (acos x)   #:impl (from-libm 'acosf)    #:cost 44]
    [acosh.f32  #:spec (acosh x)  #:impl (from-libm 'acoshf)   #:cost 51.5]
    [asin.f32   #:spec (asin x)   #:impl (from-libm 'asinf)    #:cost 34.25]
    [asinh.f32  #:spec (asinh x)  #:impl (from-libm 'asinhf)   #:cost 86.25]
    [atan.f32   #:spec (atan x)   #:impl (from-libm 'atanf)    #:cost 55.5]
    [atanh.f32  #:spec (atanh x)  #:impl (from-libm 'atanhf)   #:cost 69.75]
    [ceil.f32   #:spec (ceil x)   #:impl (from-libm 'ceilf)    #:cost 2]
    [cos.f32    #:spec (cos x)    #:impl (from-libm 'cosf)     #:cost 19]
    [cosh.f32   #:spec (cosh x)   #:impl (from-libm 'coshf)    #:cost 42]
    [erf.f32    #:spec (erf x)    #:impl erff-impl             #:cost 18]
    [exp.f32    #:spec (exp x)    #:impl (from-libm 'expf)     #:cost 23]
    [exp2.f32   #:spec (exp2 x)   #:impl (from-libm 'exp2f)    #:cost 16.75]
    [floor.f32  #:spec (floor x)  #:impl (from-libm 'floorf)   #:cost 2]
    [lgamma.f32 #:spec (lgamma x) #:impl (from-libm 'lgammaf)  #:cost 349.5]
    [log.f32    #:spec (log x)    #:impl (from-libm 'logf)     #:cost 41.5]
    [log10.f32  #:spec (log10 x)  #:impl (from-libm 'log10f)   #:cost 48]
    [log2.f32   #:spec (log2 x)   #:impl (from-libm 'log2f)    #:cost 50]
    [round.f32  #:spec (rint x)   #:impl (from-libm 'rintf)    #:cost 2]
    [sin.f32    #:spec (sin x)    #:impl (from-libm 'sinf)     #:cost 17.25]
    [sinh.f32   #:spec (sinh x)   #:impl (from-libm 'sinhf)    #:cost 42.25]
    [sqrt.f32   #:spec (sqrt x)   #:impl (from-libm 'sqrtf)    #:cost 4]
    [tan.f32    #:spec (tan x)    #:impl (from-libm 'tanf)     #:cost 56]
    [tanh.f32   #:spec (tanh x)   #:impl (from-libm 'tanhf)    #:cost 78]
    [trunc.f32  #:spec (trunc x)  #:impl (from-libm 'truncf)   #:cost 2])

(define-operations ([x <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [rsqrt.f32      #:spec (/ 1 (sqrt x))                                   #:impl (from-rival)                               #:cost 9.5    #:fpcore (rsqrt x)]
    [square.f32     #:spec (* x x)                                          #:impl (compose flsingle sqr)                     #:cost 2      #:fpcore (sqr x)]
    [reciprocal.f32 #:spec (/ 1 x)                                          #:impl (compose flsingle (lambda (x) (/ 1.0 x)))  #:cost 2.25   #:fpcore (reciprocal x)]
    [sinc.f32       #:spec (if (== x 0) 1 (/ (sin (* (PI) x)) (* (PI) x)))  #:impl sincf-impl                                 #:cost 189.5  #:fpcore (sinc x)]
    [sigmoid.f32    #:spec (/ 1 (+ 1 (exp (neg x))))                        #:impl sigmoidf-impl                              #:cost 24.25  #:fpcore (sigmoid x)]
    [frac.f32       #:spec (- x (trunc x))                                  #:impl fracf-impl                                 #:cost 2      #:fpcore (frac x)]
    [sign.f32       #:spec (if (< x 0) -1 (if (> x 0) 1 0))                 #:impl signf-impl                                 #:cost 2.5    #:fpcore (sign x)]
    [rad2deg.f32    #:spec (* x (/ 180 (PI)))                               #:impl (from-rival)                               #:cost 1.75   #:fpcore (rad2deg x)]
    [deg2rad.f32    #:spec (* x (/ (PI) 180))                               #:impl (from-rival)                               #:cost 1.5    #:fpcore (deg2rad x)]
    [erfc.f32       #:spec (- 1 (erf x))                                    #:impl (from-libm 'erfcf)                         #:cost 207    #:fpcore (erfc x)]
    [expm1.f32      #:spec (- (exp x) 1)                                    #:impl (from-libm 'expm1f)                        #:cost 68.5   #:fpcore (expm1 x)]
    [log1p.f32      #:spec (log (+ 1 x))                                    #:impl (from-libm 'log1pf)                        #:cost 46.75  #:fpcore (log1p x)])

(define-operations ([input <binary32>] [x <binary32>] [y <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [addcmul.f32 #:spec (+ input (* x y)) #:impl addcmulf-impl #:cost 4.25 #:fpcore (addcmul input x y)]
    [addcdiv.f32 #:spec (+ input (/ x y)) #:impl addcdivf-impl #:cost 4.25 #:fpcore (addcdiv input x y)])

(define-operation (lerp.f32 [start <binary32>] [end <binary32>] [weight <binary32>]) <binary32>
    #:spec (+ start (* weight (- end start))) #:impl lerpf-impl
    #:fpcore (! :precision binary32 (lerp start end weight)) #:cost 4.25)

(define-operation (hypot.f32 [x <binary32>] [y <binary32>]) <binary32>
    #:spec (sqrt (+ (* x x) (* y y))) #:impl (from-libm 'hypotf)
    #:fpcore (! :precision binary32 (hypot x y)) #:cost 57)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;; BINARY 64 ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-representation <binary64> #:cost 64bit-move-cost)

(define-operation (where.f64 [c <bool>] [t <binary64>] [f <binary64>]) <binary64>
    #:spec (if c t f) #:impl if-impl #:cost 9)

(define-operation (neg.f64 [x <binary64>]) <binary64>
    #:spec (neg x) #:impl -
    #:fpcore (! :precision binary64 (- x)) #:cost 4)

(define-operations ([x <binary64>] [y <binary64>]) <bool>
    [eq.f64 #:spec (== x y) #:impl =          #:cost 8]
    [ne.f64 #:spec (!= x y) #:impl (negate =) #:cost 8]
    [lt.f64 #:spec (< x y)  #:impl <          #:cost 8]
    [gt.f64 #:spec (> x y)  #:impl >          #:cost 8]
    [le.f64 #:spec (<= x y) #:impl <=         #:cost 8.5]
    [ge.f64 #:spec (>= x y) #:impl >=         #:cost 8])

(define-operations () <binary64> #:fpcore (! :precision binary64 _)
    [PI.f64   #:spec (PI)       #:impl (const pi)      #:fpcore PI       #:cost 64bit-move-cost]
    [E.f64    #:spec (E)        #:impl (const (exp 1)) #:fpcore E        #:cost 64bit-move-cost]
    [INFINITY #:spec (INFINITY) #:impl (const +inf.0)  #:fpcore INFINITY #:cost 64bit-move-cost]
    [NAN.f64  #:spec (NAN)      #:impl (const +nan.0)  #:fpcore NAN      #:cost 64bit-move-cost])

(define-operations ([x <binary64>] [y <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [add.f64      #:spec (+ x y)        #:impl +                     #:cost 8]
    [sub.f64      #:spec (- x y)        #:impl -                     #:cost 6.5]
    [mul.f64      #:spec (* x y)        #:impl *                     #:cost 6.5]
    [div.f64      #:spec (/ x y)        #:impl /                     #:cost 6.25]
    [pow.f64      #:spec (pow x y)      #:impl (from-libm 'pow)      #:cost 339.5]
    [copysign.f64 #:spec (copysign x y) #:impl (from-libm 'copysign) #:cost 14.5]
    [fmax.f64     #:spec (fmax x y)     #:impl (from-libm 'fmax)     #:cost 8]
    [fmin.f64     #:spec (fmin x y)     #:impl (from-libm 'fmin)     #:cost 7.75]
    [fmod.f64     #:spec (fmod x y)     #:impl (from-libm 'fmod)     #:cost 72.25])

(define-operation (atan2.f64 [y <binary64>] [x <binary64>]) <binary64>
    #:spec (atan2 y x) #:impl (from-libm 'atan2)
    #:fpcore (! :precision binary64 (atan2 y x)) #:cost 178.25)

(define-operations ([x <binary64>] [y <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [logaddexp.f64    #:spec (log (+ (exp x) (exp y)))     #:impl logaddexp-impl  #:cost 239.75  #:fpcore (logaddexp x y)]
    [logaddexp2.f64   #:spec (log2 (+ (exp2 x) (exp2 y)))  #:impl logaddexp2-impl #:cost 228.25  #:fpcore (logaddexp2 x y)]
    [xlogy.f64        #:spec (if (== x 0) 0 (* x (log y))) #:impl (from-rival)    #:cost 130     #:fpcore (xlogy x y)]
    [floor_divide.f64 #:spec (floor (/ x y))               #:impl (from-rival)    #:cost 126.25  #:fpcore (floor_divide x y)]
    [remainder.f64    #:spec (- x (* y (floor (/ x y))))   #:impl (from-rival)    #:cost 81      #:fpcore (remainder x y)])

(define-operations ([x <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [abs.f64    #:spec (fabs x)   #:impl (from-libm 'fabs)   #:cost 4]
    [acos.f64   #:spec (acos x)   #:impl (from-libm 'acos)   #:cost 102.25]
    [acosh.f64  #:spec (acosh x)  #:impl (from-libm 'acosh)  #:cost 112.75]
    [asin.f64   #:spec (asin x)   #:impl (from-libm 'asin)   #:cost 85]
    [asinh.f64  #:spec (asinh x)  #:impl (from-libm 'asinh)  #:cost 312.5]
    [atan.f64   #:spec (atan x)   #:impl (from-libm 'atan)   #:cost 128.25]
    [atanh.f64  #:spec (atanh x)  #:impl (from-libm 'atanh)  #:cost 173.25]
    [ceil.f64   #:spec (ceil x)   #:impl (from-libm 'ceil)   #:cost 4.25]
    [cos.f64    #:spec (cos x)    #:impl (from-libm 'cos)    #:cost 82.25]
    [cosh.f64   #:spec (cosh x)   #:impl (from-libm 'cosh)   #:cost 138.75]
    [erf.f64    #:spec (erf x)    #:impl (from-libm 'erf)    #:cost 194]
    [exp.f64    #:spec (exp x)    #:impl (from-libm 'exp)    #:cost 62]
    [exp2.f64   #:spec (exp2 x)   #:impl (from-libm 'exp2)   #:cost 52]
    [floor.f64  #:spec (floor x)  #:impl (from-libm 'floor)  #:cost 4]
    [lgamma.f64 #:spec (lgamma x) #:impl (from-rival)        #:cost 1009]
    [log.f64    #:spec (log x)    #:impl (from-libm 'log)    #:cost 123.75]
    [log10.f64  #:spec (log10 x)  #:impl (from-libm 'log10)  #:cost 109.5]
    [log2.f64   #:spec (log2 x)   #:impl (from-libm 'log2)   #:cost 122]
    [round.f64  #:spec (rint x)   #:impl (from-libm 'rint)   #:cost 4]
    [sin.f64    #:spec (sin x)    #:impl (from-libm 'sin)    #:cost 71.5]
    [sinh.f64   #:spec (sinh x)   #:impl (from-libm 'sinh)   #:cost 224.25]
    [sqrt.f64   #:spec (sqrt x)   #:impl (from-libm 'sqrt)   #:cost 7.75]
    [tan.f64    #:spec (tan x)    #:impl (from-libm 'tan)    #:cost 104.25]
    [tanh.f64   #:spec (tanh x)   #:impl (from-libm 'tanh)   #:cost 162.25]
    [trunc.f64  #:spec (trunc x)  #:impl (from-libm 'trunc)  #:cost 4])

(define-operations ([x <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [rsqrt.f64      #:spec (/ 1 (sqrt x))                                   #:impl (from-rival)            #:cost 11.75   #:fpcore (rsqrt x)]
    [square.f64     #:spec (* x x)                                          #:impl sqr                     #:cost 4.25    #:fpcore (sqr x)]
    [reciprocal.f64 #:spec (/ 1 x)                                          #:impl (lambda (x) (/ 1.0 x))  #:cost 4       #:fpcore (reciprocal x)]
    [sinc.f64       #:spec (if (== x 0) 1 (/ (sin (* (PI) x)) (* (PI) x)))  #:impl sinc-impl               #:cost 199.5   #:fpcore (sinc x)]
    [sigmoid.f64    #:spec (/ 1 (+ 1 (exp (neg x))))                        #:impl sigmoid-impl            #:cost 67.75   #:fpcore (sigmoid x)]
    [frac.f64       #:spec (- x (trunc x))                                  #:impl frac-impl               #:cost 4.25    #:fpcore (frac x)]
    [sign.f64       #:spec (if (< x 0) -1 (if (> x 0) 1 0))                 #:impl sign-impl               #:cost 5       #:fpcore (sign x)]
    [rad2deg.f64    #:spec (* x (/ 180 (PI)))                               #:impl (from-rival)            #:cost 3.5     #:fpcore (rad2deg x)]
    [deg2rad.f64    #:spec (* x (/ (PI) 180))                               #:impl (from-rival)            #:cost 4.25    #:fpcore (deg2rad x)]
    [erfc.f64       #:spec (- 1 (erf x))                                    #:impl (from-libm 'erfc)       #:cost 670.5   #:fpcore (erfc x)]
    [expm1.f64      #:spec (- (exp x) 1)                                    #:impl (from-libm 'expm1)      #:cost 136.75  #:fpcore (expm1 x)]
    [log1p.f64      #:spec (log (+ 1 x))                                    #:impl (from-libm 'log1p)      #:cost 107     #:fpcore (log1p x)])

(define-operations ([input <binary64>] [x <binary64>] [y <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [addcmul.f64 #:spec (+ input (* x y)) #:impl addcmul-impl #:cost 8.25 #:fpcore (addcmul input x y)]
    [addcdiv.f64 #:spec (+ input (/ x y)) #:impl addcdiv-impl #:cost 8.25 #:fpcore (addcdiv input x y)])

(define-operation (lerp.f64 [start <binary64>] [end <binary64>] [weight <binary64>]) <binary64>
    #:spec (+ start (* weight (- end start))) #:impl lerp-impl
    #:fpcore (! :precision binary64 (lerp start end weight)) #:cost 8.25)

(define-operation (hypot.f64 [x <binary64>] [y <binary64>]) <binary64>
    #:spec (sqrt (+ (* x x) (* y y))) #:impl (from-libm 'hypot)
    #:fpcore (! :precision binary64 (hypot x y)) #:cost 98.25)
