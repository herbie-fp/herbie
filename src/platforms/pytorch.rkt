#lang s-exp "../syntax/platform-language.rkt"

;; PyTorch platform

(require math/flonum)

(define 64bit-move-cost   2.25)
(define 32bit-move-cost   1.0)
(define boolean-move-cost 0.25)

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
    [logaddexp.f32
     #:spec (log (+ (exp x) (exp y)))
     #:impl
     (lambda (x y)
       (if (and (= x y) (infinite? x))
           x
           (let* ([lo (min x y)]
                  [hi (max x y)]
                  [difference (flsingle (- lo hi))]
                  [exponential (flsingle (flexp difference))]
                  [correction (flsingle (fllog1p exponential))])
             (flsingle (+ correction hi)))))
     #:cost 121
     #:fpcore (logaddexp x y)]
    [logaddexp2.f32
     #:spec (log2 (+ (exp2 x) (exp2 y)))
     #:impl
     (let ([inv-log-2 (flsingle (/ 1.0 (log 2)))])
       (lambda (x y)
         (if (and (= x y) (infinite? x))
             x
             (let* ([lo (min x y)]
                    [hi (max x y)])
               (if (infinite? hi)
                   hi
                   (let* ([difference (flsingle (- lo hi))]
                          [exponential (flsingle (flexp2 difference))]
                          [log-term (flsingle (fllog1p exponential))])
                     (flsingle (flfma log-term inv-log-2 hi))))))))
     #:cost 90.25
     #:fpcore (logaddexp2 x y)])

(define-operations ([x <binary32>] [y <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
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
    [erf.f32    #:spec (erf x)    #:impl (from-libm 'erff)     #:cost 18]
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
    [rsqrt.f32      #:spec (/ 1 (sqrt x))             #:impl (from-rival)                                  #:cost 9.5    #:fpcore (rsqrt x)]
    [square.f32     #:spec (* x x)                    #:impl (compose flsingle sqr)                        #:cost 2      #:fpcore (sqr x)]
    [reciprocal.f32 #:spec (/ 1 x)                    #:impl (compose flsingle (lambda (x) (/ 1.0 x)))     #:cost 2.25   #:fpcore (reciprocal x)]
    [frac.f32       #:spec (- x (trunc x))            #:impl (lambda (x) (flsingle (- x (fltruncate x))))  #:cost 2      #:fpcore (frac x)]
    [rad2deg.f32    #:spec (* x (/ 180 (PI)))         #:impl (from-rival)                                  #:cost 1.75   #:fpcore (rad2deg x)]
    [deg2rad.f32    #:spec (* x (/ (PI) 180))         #:impl (from-rival)                                  #:cost 1.5    #:fpcore (deg2rad x)]
    [erfc.f32       #:spec (- 1 (erf x))              #:impl (from-libm 'erfcf)                            #:cost 207    #:fpcore (erfc x)]
    [expm1.f32      #:spec (- (exp x) 1)              #:impl (from-libm 'expm1f)                           #:cost 68.5   #:fpcore (expm1 x)]
    [log1p.f32      #:spec (log (+ 1 x))              #:impl (from-libm 'log1pf)                           #:cost 46.75  #:fpcore (log1p x)])

(define-operations ([input <binary32>] [x <binary32>] [y <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [addcmul.f32 #:spec (+ input (* x y)) #:impl (lambda (input x y) (flsingle (flfma x y input)))             #:cost 4.25 #:fpcore (addcmul input x y)]
    [addcdiv.f32 #:spec (+ input (/ x y)) #:impl (lambda (input x y) (flsingle (+ input (flsingle (/ x y)))))  #:cost 4.25 #:fpcore (addcdiv input x y)])

(define-operations ([x <binary32>]) <binary32> #:fpcore (! :precision binary32 _)
    [sinc.f32
     #:spec (if (== x 0) 1 (/ (sin (* (PI) x)) (* (PI) x)))
     #:impl
     (lambda (x)
       (if (= x 0)
           1.0
           (let* ([product (flsingle (* (flsingle pi) x))]
                  [sine (flsingle (sin product))])
             (flsingle (/ sine product)))))
     #:cost 189.5
     #:fpcore (sinc x)]
    [sigmoid.f32
     #:spec (/ 1 (+ 1 (exp (neg x))))
     #:impl
     (lambda (x)
       (let* ([negative-x (flsingle (- x))]
              [exponential (flsingle (flexp negative-x))]
              [denominator (flsingle (+ 1.0 exponential))])
         (flsingle (/ 1.0 denominator))))
     #:cost 24.25
     #:fpcore (sigmoid x)]
    [sign.f32
     #:spec (if (< x 0) -1 (if (> x 0) 1 0))
     #:impl
     (lambda (x)
       (cond
         [(> x 0) 1.0]
         [(< x 0) -1.0]
         [else 0.0]))
     #:cost 2.5
     #:fpcore (sign x)])

(define-operation (lerp.f32 [start <binary32>] [end <binary32>] [weight <binary32>]) <binary32>
    #:spec (+ start (* weight (- end start)))
    #:impl (lambda (start end weight)
             (let ([difference (flsingle (- end start))])
               (if (< (abs weight) 0.5)
                   (flsingle (flfma weight difference start))
                   (flsingle (flfma (flsingle (- weight 1.0)) difference end)))))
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
    [logaddexp.f64
     #:spec (log (+ (exp x) (exp y)))
     #:impl
     (lambda (x y)
       (if (and (= x y) (infinite? x))
           x
           (let* ([difference (- x y)]
                  [correction (fllog1p (flexp (- (abs difference))))])
             (+ (max x y) correction))))
     #:cost 239.75
     #:fpcore (logaddexp x y)]
    [logaddexp2.f64
     #:spec (log2 (+ (exp2 x) (exp2 y)))
     #:impl
     (let ([inv-log-2 (/ 1.0 (log 2))])
       (lambda (x y)
         (if (and (= x y) (infinite? x))
             x
             (let* ([difference (- x y)]
                    [log-term (fllog1p (flexp2 (- (abs difference))))]
                    [correction (* log-term inv-log-2)])
               (+ (max x y) correction)))))
     #:cost 228.25
     #:fpcore (logaddexp2 x y)])

(define-operations ([x <binary64>] [y <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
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
    [rsqrt.f64      #:spec (/ 1 (sqrt x))             #:impl (from-rival)                                #:cost 11.75   #:fpcore (rsqrt x)]
    [square.f64     #:spec (* x x)                    #:impl sqr                                         #:cost 4.25    #:fpcore (sqr x)]
    [reciprocal.f64 #:spec (/ 1 x)                    #:impl (lambda (x) (/ 1.0 x))                      #:cost 4       #:fpcore (reciprocal x)]
    [frac.f64       #:spec (- x (trunc x))            #:impl (lambda (x) (- x (fltruncate x)))           #:cost 4.25    #:fpcore (frac x)]
    [rad2deg.f64    #:spec (* x (/ 180 (PI)))         #:impl (from-rival)                                #:cost 3.5     #:fpcore (rad2deg x)]
    [deg2rad.f64    #:spec (* x (/ (PI) 180))         #:impl (from-rival)                                #:cost 4.25    #:fpcore (deg2rad x)]
    [erfc.f64       #:spec (- 1 (erf x))              #:impl (from-libm 'erfc)                           #:cost 670.5   #:fpcore (erfc x)]
    [expm1.f64      #:spec (- (exp x) 1)              #:impl (from-libm 'expm1)                          #:cost 136.75  #:fpcore (expm1 x)]
    [log1p.f64      #:spec (log (+ 1 x))              #:impl (from-libm 'log1p)                          #:cost 107     #:fpcore (log1p x)])

(define-operations ([input <binary64>] [x <binary64>] [y <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [addcmul.f64 #:spec (+ input (* x y)) #:impl (lambda (input x y) (flfma x y input))  #:cost 8.25 #:fpcore (addcmul input x y)]
    [addcdiv.f64 #:spec (+ input (/ x y)) #:impl (lambda (input x y) (+ input (/ x y)))  #:cost 8.25 #:fpcore (addcdiv input x y)])

(define-operations ([x <binary64>]) <binary64> #:fpcore (! :precision binary64 _)
    [sinc.f64
     #:spec (if (== x 0) 1 (/ (sin (* (PI) x)) (* (PI) x)))
     #:impl
     (lambda (x)
       (if (= x 0)
           1.0
           (let ([product (* pi x)])
             (/ (sin product) product))))
     #:cost 199.5
     #:fpcore (sinc x)]
    [sigmoid.f64
     #:spec (/ 1 (+ 1 (exp (neg x))))
     #:impl
     (lambda (x)
       (/ 1.0 (+ 1.0 (flexp (- x)))))
     #:cost 67.75
     #:fpcore (sigmoid x)]
    [sign.f64
     #:spec (if (< x 0) -1 (if (> x 0) 1 0))
     #:impl
     (lambda (x)
       (cond
         [(> x 0) 1.0]
         [(< x 0) -1.0]
         [else 0.0]))
     #:cost 5
     #:fpcore (sign x)])

(define-operation (lerp.f64 [start <binary64>] [end <binary64>] [weight <binary64>]) <binary64>
    #:spec (+ start (* weight (- end start)))
    #:impl (lambda (start end weight)
             (let ([difference (- end start)])
               (if (< (abs weight) 0.5)
                   (flfma weight difference start)
                   (flfma (- weight 1.0) difference end))))
    #:fpcore (! :precision binary64 (lerp start end weight)) #:cost 8.25)

(define-operation (hypot.f64 [x <binary64>] [y <binary64>]) <binary64>
    #:spec (sqrt (+ (* x x) (* y y))) #:impl (from-libm 'hypot)
    #:fpcore (! :precision binary64 (hypot x y)) #:cost 98.25)
