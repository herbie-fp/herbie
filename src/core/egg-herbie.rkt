#lang racket

(require egg-herbie
         (only-in ffi/vector
                  make-u32vector
                  u32vector-length
                  u32vector-set!
                  u32vector-ref
                  list->u32vector
                  u32vector->list))

(require racket/set
         "../utils/common.rkt"
         "../utils/errors.rkt"
         "../utils/timeline.rkt"
         "../syntax/platform.rkt"
         "../syntax/platform-state.rkt"
         "../syntax/syntax.rkt"
         "../syntax/types.rkt"
         "../syntax/block.rkt"
         "rules.rkt")

(provide (struct-out egg-runner)
         make-egraph
         egraph-equal?
         egraph-roots-equal?
         egraph-prove
         egraph-best
         egraph-variations
         deduplicate-exprs
         egraph-analyze-rewrite-impact)

(module+ test
  (require rackunit))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FFI utils

(define (in-u32vector vec)
  (make-do-sequence
   (lambda ()
     (define len (u32vector-length vec))
     (values (lambda (i) (u32vector-ref vec i)) add1 0 (lambda (i) (< i len)) #f #f))))

(define do-lower-prefix "$do-lower.")

(define (do-lower-op repr)
  (string->symbol (format "~a~a" do-lower-prefix (representation->token repr))))

(define (do-lower-op? op)
  (and (symbol? op) (string-prefix? (symbol->string op) do-lower-prefix)))

(define typed-constant-prefix "$do-lower-constant.")
(define typed-variable-prefix "$do-lower-variable.")

(define (typed-constant-op repr)
  (string->symbol (format "~a~a" typed-constant-prefix (representation->token repr))))

(define (typed-variable-op repr)
  (string->symbol (format "~a~a" typed-variable-prefix (representation->token repr))))

(define (typed-leaf-op? op)
  (and (symbol? op)
       (or (string-prefix? (symbol->string op) typed-constant-prefix)
           (string-prefix? (symbol->string op) typed-variable-prefix))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; egg FFI shim
;;
;; egg-herbie requires a bit of nice wrapping
;; - FFIRule: struct defined in egg-herbie
;; - EgraphIter: struct defined in egg-herbie

; Adds expressions returning the root ids
(define (egraph-add-exprs ptr block vs ctx)

  ; pre-allocated id vectors for all the common cases
  (define 0-vec (make-u32vector 0))
  (define 1-vec (make-u32vector 1))
  (define 2-vec (make-u32vector 2))
  (define 3-vec (make-u32vector 3))

  (define (list->u32vec xs)
    (match xs
      [(list) 0-vec]
      [(list x)
       (u32vector-set! 1-vec 0 x)
       1-vec]
      [(list x y)
       (u32vector-set! 2-vec 0 x)
       (u32vector-set! 2-vec 1 y)
       2-vec]
      [(list x y z)
       (u32vector-set! 3-vec 0 x)
       (u32vector-set! 3-vec 1 y)
       (u32vector-set! 3-vec 2 z)
       3-vec]
      [_ (list->u32vector xs)]))

  ; node -> natural
  ; inserts an expression into the e-graph, returning its e-class id.

  (define (insert-node! node)
    (match node
      [(list op ids ...) (egraph_add_node ptr (~s op) (list->u32vec ids))]
      [(? (disjoin symbol? number?) x) (egraph_add_node ptr (~s x) 0-vec)]))

  (define add-to-egraph
    (block-recurse
     block
     (λ (v recurse)
       (define node (val-def v))
       (match node
         [(literal v _) (insert-node! v)]
         [(? number?) (insert-node! node)]
         [(? symbol?) (insert-node! (var->egg-var node ctx))]
         [(approx spec impl) (insert-node! (list '$approx (recurse spec) (recurse impl)))]
         [(list op (app recurse args) ...) (insert-node! (cons op args))]))))

  (for/list ([v (in-list vs)])
    (define v-id (add-to-egraph v)) ; remapping of v
    (egraph_add_root ptr v-id)
    v-id))

(define (seed-do-lower-eclasses! ptr ctx root-ids root-reprs)
  (define reprs (platform-reprs (*active-platform*)))
  (define real-reprs (filter (lambda (repr) (equal? (representation-type repr) 'real)) reprs))
  (define bool-reprs (filter (lambda (repr) (equal? (representation-type repr) 'bool)) reprs))
  (define array-reprs (filter array-representation? reprs))
  (define (type-reprs type)
    (cond
      [(representation? type) (list type)]
      [(equal? type 'real) real-reprs]
      [(equal? type 'bool) bool-reprs]
      [(equal? type 'array) array-reprs]
      [else '()]))
  (define (enode-reprs enode)
    (match enode
      [(? number?) real-reprs]
      [(? symbol? var) (list (context-lookup ctx (egg-var->var var ctx)))]
      [(cons f _)
       (cond
         [(eq? f 'array) array-reprs]
         [(eq? f 'if) (append real-reprs array-reprs)]
         [(eq? f '$approx) reprs]
         [(string-prefix? (symbol->string f) "sound-") real-reprs]
         [(impl-exists? f) (list (impl-info f 'otype))]
         [(operator-exists? f) (type-reprs (operator-info f 'otype))]
         [else '()])]))

  ;; Specs erase casts, so several roots can request different precisions
  ;; for the same class. Keep the markers only for those root classes.
  (define roots (map (curry egraph_find ptr) root-ids))
  (define requested (make-hasheqv))
  (when root-reprs
    (for ([id (in-list roots)]
          [repr (in-list root-reprs)])
      (hash-update! requested id (lambda (rs) (cons repr rs)) '())))
  (define lower-roots (make-hasheqv))
  (for ([id (in-list roots)])
    (hash-set! lower-roots id (make-hash)))

  (define classes (make-hash))
  (for ([id (in-u32vector (egraph_get_eclasses ptr))])
    (define nodes (vector->list (egraph-get-eclass ptr id)))
    (define variables (filter symbol? nodes))
    (define leaves (filter (disjoin symbol? number?) nodes))
    (define outputs (hash-ref requested id '()))
    (define inferred (append-map enode-reprs (if (null? variables) nodes variables)))
    (define types (append inferred outputs))
    ;; A real class may need a cast to any real precision. A variable itself
    ;; is only available at its declared precision, unlike a numeric literal.
    (define markers
      (if (ormap (lambda (r) (eq? (representation-type r) 'real)) types)
          (append real-reprs types)
          types))
    (for ([repr (in-list (remove-duplicates markers))])
      (define supported
        (if (or (null? variables) (member repr inferred))
            leaves
            '()))
      (hash-update! classes repr (lambda (xs) (cons (cons id supported) xs)) '())))

  ;; Egg breaks ties by insertion order. Seed markers by representation in
  ;; descending class order before adding any concrete leaves.
  (define pending '())
  (for ([(repr entries) (in-hash classes)])
    (define op (symbol->string (do-lower-op repr)))
    (for ([entry (in-list entries)])
      (define id (car entry))
      (define children (list->u32vector (list id)))
      (define marker (egraph_add_node ptr op children))
      (when (hash-has-key? lower-roots id)
        (hash-set! (hash-ref lower-roots id) repr marker))
      (for ([leaf (in-list (reverse (cdr entry)))])
        (set! pending (cons (list repr leaf marker children) pending)))))
  (for ([entry (in-list (reverse pending))])
    (match-define (list repr leaf marker children) entry)
    (define op
      (if (number? leaf)
          (typed-constant-op repr)
          (typed-variable-op repr)))
    (define reason
      (format "lower-~a-~a-~a"
              (if (number? leaf) 'constant 'variable)
              (representation->token repr)
              leaf))
    (egraph_add_node_to_eclass_with_reason ptr marker (~s op) children reason))
  (map (curry hash-ref lower-roots) roots))

;; runs rules on an egraph (optional iteration limit)
(define (egraph-run ptr ffi-rules node-limit iter-limit scheduler)
  (define u32_max 4294967295) ; since we can't send option types
  (define node_limit (if node-limit node-limit u32_max))
  (define iter_limit (if iter-limit iter-limit u32_max))
  (define simple_scheduler?
    (match scheduler
      ['backoff #f]
      ['simple #t]
      [_ (error 'egraph-run "unknown scheduler: `~a`" scheduler)]))
  (egraph_run ptr ffi-rules iter_limit node_limit simple_scheduler?))

(define empty-u32vec (make-u32vector 0))

;; Extracts the nodes of an e-class as a vector
;; where each enode is either a symbol, number, or list
(define (egraph-get-eclass ptr id)
  (define eclass (egraph_get_eclass ptr id))
  ; need to fix up any constant operators
  (for ([enode (in-vector eclass)]
        [i (in-naturals)]
        #:when (and (symbol? enode) (not (string-prefix? (symbol->string enode) "$var"))))
    (vector-set! eclass i (cons enode empty-u32vec)))
  eclass)

(define (egraph-expr-equal? ptr expr goal ctx)
  (define-values (block vs) (progs->block (list expr goal) #:ctx ctx))
  (match-define (list id1 id2) (egraph-add-exprs ptr block vs ctx))
  (= id1 id2))

;; returns a flattened list of terms or #f if it failed to expand the proof due to budget
(define (egraph-get-proof ptr expr goal ctx)
  (define egg-expr (expr->egg-expr expr ctx))
  (define egg-goal (expr->egg-expr goal ctx))
  (define str (egraph_get_proof ptr egg-expr egg-goal))
  (cond
    [(<= (string-length str) (*proof-max-string-length*))
     (define converted
       (for/list ([expr (in-port read (open-input-string str))])
         (egg-expr->expr expr ctx)))
     (define expanded (expand-proof converted (box (*proof-max-length*))))
     (if (member #f expanded) #f expanded)]
    [else #f]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eggIR
;;
;; eggIR is an S-expr language nearly identical to Herbie's various IRs
;; consisting of two variants:
;;  - patterns: all variables are prefixed by '?'
;;  - expressions: all variables are normalized into `h<n>` where <n> is an integer
;;

;; Translates a Herbie rule LHS or RHS into a pattern usable by egg.
;; Rules can be over specs or impls.
(define (expr->egg-pattern expr)
  (let loop ([expr expr])
    (match expr
      [(? number?) expr]
      [(? literal?) (literal-value expr)]
      [(? symbol?) (string->symbol (format "?~a" expr))]
      [(approx spec impl) (list '$approx (loop spec) (loop impl))]
      [(list op args ...) (cons op (map loop args))])))

(define (var->egg-var var ctx)
  (define idx (index-of (context-vars ctx) var))
  (string->symbol (format "$var~a" idx)))

(define (egg-var->var egg-var ctx)
  (define idx (string->number (substring (symbol->string egg-var) 4)))
  (list-ref (context-vars ctx) idx))

;; Translates a Herbie expression into an expression usable by egg.
;; Updates translation dictionary upon encountering variables.
;; Result is the expression.
(define (expr->egg-expr expr ctx)
  (let loop ([expr expr])
    (match expr
      [(? number?) expr]
      [(? literal?) (literal-value expr)]
      [(? symbol? x) (var->egg-var x ctx)]
      [(approx spec impl) (list '$approx (loop spec) (loop impl))]
      [(list op args ...) (cons op (map loop args))])))

(define (flatten-let expr)
  (let loop ([expr expr]
             [env (hash)])
    (match expr
      [(? number?) expr]
      [(? symbol?) (hash-ref env expr expr)]
      [`(let (,var
              ,term)
          ,body)
       (loop body (hash-set env var (loop term env)))]
      [`(,op ,args ...) (cons op (map (curryr loop env) args))])))

(define (spec-arg-types op arity)
  (match op
    ['array (make-list arity 'real)]
    [_ (operator-info op 'itype)]))

;; Converts an S-expr from egg into one Herbie understands
;; TODO: typing information is confusing since proofs mean
;; we may process mixed spec/impl expressions;
;; only need `type` to correctly interpret numbers
(define (egg-parsed->expr expr ctx type)
  (let loop ([expr expr]
             [type type])
    (match expr
      [(? number?)
       (if (representation? type)
           (literal expr (representation-name type))
           expr)]
      [(? symbol?)
       (if (string-prefix? (symbol->string expr) "$var")
           (egg-var->var expr ctx)
           (list expr))]
      [(list '$approx spec impl) ; approx
       (define spec-type
         (if (representation? type)
             (representation-type type)
             type))
       (approx (loop spec spec-type) (loop impl type))]
      [`(Explanation ,body ...) `(Explanation ,@(map (lambda (e) (loop e type)) body))]
      [(list 'Rewrite=> rule expr) (list 'Rewrite=> rule (loop expr type))]
      [(list 'Rewrite<= rule expr) (list 'Rewrite<= rule (loop expr type))]
      [(list op args ...)
       #:when (string-prefix? (symbol->string op) "sound-")
       (define op* (string->symbol (substring (symbol->string op) (string-length "sound-"))))
       (define args* (drop-right args 1))
       (cons op* (map loop args* (map (const 'real) args*)))]
      [(list op args ...)
       ;; Unfortunately the type parameter doesn't tell us much because mixed exprs exist
       ;; so if we see something like (and a b) we literally don't know which "and" it is
       (cons op
             (map loop
                  args
                  (cond
                    [(and (operator-exists? op) (impl-exists? op))
                     (if (representation? type)
                         (impl-info op 'itype)
                         (spec-arg-types op (length args)))]
                    [(impl-exists? op) (impl-info op 'itype)]
                    [(operator-exists? op) (spec-arg-types op (length args))])))])))

;; Parses a string from egg into a single S-expr.
(define (egg-expr->expr egg-expr ctx)
  (egg-parsed->expr (flatten-let egg-expr) ctx (context-repr ctx)))

(module+ test
  (require "../syntax/float.rkt"
           "../syntax/load-platform.rkt")
  (activate-platform! (*platform-name*))
  (define ctx (context '(x y z) <binary64> (make-list 3 <binary64>)))

  (define test-exprs
    (list (cons '(+ y x) '(+ $var1 $var0))
          (cons '(+ x y) '(+ $var0 $var1))
          (cons '(- 2 (+ x y)) '(- 2 (+ $var0 $var1)))
          (cons '(- z (+ (+ y 2) x)) '(- $var2 (+ (+ $var1 2) $var0)))
          (cons '(* x y) '(* $var0 $var1))
          (cons '(+ (* x y) 2) '(+ (* $var0 $var1) 2))))

  (let ([egg-graph (egraph_create)])
    (for ([(in expected-out) (in-dict test-exprs)])
      (define out (expr->egg-expr in ctx))
      (define computed-in (egg-expr->expr out ctx))
      (check-equal? out expected-out)
      (check-equal? computed-in in)))

  (check-equal? (egg-expr->expr '(sound-sqrt $var0 $var1) ctx) '(sqrt x))

  (check-equal? (egg-expr->expr '(array $var0 $var1) ctx) '(array x y))
  (check-equal? (egg-expr->expr '(array $var0 $var1 $var2) ctx) '(array x y z))

  (set! ctx (context '(x a b c r) <binary64> (make-list 5 <binary64>)))
  (define extended-expr-list
    (list '(/ (- (exp x) (exp (neg x))) 2)
          '(/ (+ (neg b) (sqrt (- (* b b) (* (* 3 a) c)))) (* 3 a))
          '(/ (+ (neg b) (sqrt (- (* b b) (* (* 3 a) c)))) (* 3 a))
          '(* r 30)
          '(* 23/54 r)
          '(+ 3/2 14/10)))

  (let ([egg-graph (egraph_create)])
    (for ([expr extended-expr-list])
      (define egg-expr (expr->egg-expr expr ctx))
      (check-equal? (egg-expr->expr egg-expr ctx) expr)))

  (define dedup-ctx1 (context '(x y) <binary64> (list <binary64> <binary64>)))
  (define dedup-ctx2 (context '(y x) <binary64> (list <binary64> <binary64>)))
  (define deduped (deduplicate-exprs (list '(+ x y) '(+ y x)) (list dedup-ctx1 dedup-ctx2)))
  (check-equal? (length deduped) 2)
  (check-equal? (first deduped) (second deduped)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proofs
;;
;; Proofs from egg contain let expressions (not Scheme like) as
;; well as other information about rewrites; proof extraction requires
;; some flattening and translation

(define (remove-rewrites proof)
  (match proof
    [`(Rewrite=> ,_ ,something) (remove-rewrites something)]
    [`(Rewrite<= ,_ ,something) (remove-rewrites something)]
    [(list _ ...) (map remove-rewrites proof)]
    [_ proof]))

;; Performs a product, but traverses the elements in order
;; This is the core logic of flattening a proof given flattened proofs for each child of a node
(define (sequential-product elements)
  (cond
    [(empty? elements) (list empty)]
    [else
     (define without-rewrites (remove-rewrites (last (first elements))))
     (append (for/list ([head (first elements)])
               (cons head (map first (rest elements))))
             (for/list ([other (in-list (rest (sequential-product (rest elements))))])
               (cons without-rewrites other)))]))

;; returns a flattened list of terms
;; The first term has no rewrite- the rest have exactly one rewrite
(define (expand-proof-term term budget)
  (let loop ([term term])
    (cond
      [(<= (unbox budget) 0) (list #f)]
      [else
       (match term
         [(? symbol?) (list term)]
         [(? literal?) (list term)]
         [(? number?) (list term)]
         [(approx spec impl)
          (define children (list (loop spec) (loop impl)))
          (cond
            [(member (list #f) children) (list #f)]
            [else
             (define res (sequential-product children))
             (set-box! budget (- (unbox budget) (length res)))
             (map (curry apply approx) res)])]
         [`(Explanation ,body ...) (expand-proof body budget)]
         [(? list?)
          (define children (map loop term))
          (cond
            [(member (list #f) children) (list #f)]
            [else
             (define res (sequential-product children))
             (set-box! budget (- (unbox budget) (length res)))
             res])]
         [_ (error "Unknown proof term ~a" term)])])))

;; Remove the front term if it doesn't have any rewrites
(define (remove-front-term proof)
  (if (equal? (remove-rewrites (first proof)) (first proof))
      (rest proof)
      proof))

;; converts a let-bound tree explanation
;; into a flattened proof for use by Herbie
(define (expand-proof proof budget)
  (define expanded (map (curryr expand-proof-term budget) proof))
  ;; get rid of any unnecessary terms
  (define contiguous (cons (first expanded) (map remove-front-term (rest expanded))))
  ;; append together the proofs
  (define res (apply append contiguous))
  (set-box! budget (- (unbox budget) (length proof)))
  (if (member #f res)
      (list #f)
      res))

(module+ test
  (check-equal? (sequential-product `((1 2) (3 4 5) (6))) `((1 3 6) (2 3 6) (2 4 6) (2 5 6)))

  (check-equal? (expand-proof-term '(Explanation (+ x y) (+ y x)) (box 10)) '((+ x y))))

;; egg rule cache: rule -> FFI-rule
(define/reset *egg-rule-cache* (make-hasheq))

;; Expand and convert the rules for egg.
;; Uses a cache to only expand each rule once.
(define (convert-rules rules)
  (for/list ([ru (in-list rules)])
    (hash-ref! (*egg-rule-cache*)
               ru
               (lambda ()
                 (define input (expr->egg-pattern (rule-input ru)))
                 (define output (expr->egg-pattern (rule-output ru)))
                 (make-ffi-rule (rule-name ru) input output)))))

;; Synthesizes the parts of a lowering rule for a platform implementation.
(define (impl->rule-parts impl)
  (define vars (impl-info impl 'vars))
  (define spec (impl-info impl 'spec))
  (values vars spec (cons impl vars)))

;; Lowering rules using explicit do-lower terms. The e-graph is seeded with
;; do-lower terms for matching existing e-classes
;; before these rules run.
(define (platform-do-lowering-rules [pform (*active-platform*)])
  (define helper-impls
    (for/seteq ([extension (in-list (*platform-extensions*))])
      (fpcore-extension-name extension)))
  (define array-rules (array-lowering-rules pform))
  (define normal-rules
    (append* (for/list ([impl (in-list (platform-impls pform))]
                        #:unless (set-member? helper-impls impl))
               (define vars (impl-info impl 'vars))
               (define var-reprs (map cons vars (impl-info impl 'itype)))
               (define spec (impl-info impl 'spec))
               (define otype (impl-info impl 'otype))
               (list (rule (sym-append 'lower- impl)
                           (list (do-lower-op otype) spec)
                           (cons impl
                                 (for/list ([var (in-list vars)])
                                   (list (do-lower-op (dict-ref var-reprs var)) var)))
                           '(lowering))))))
  (append normal-rules array-rules))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scheduler
;;
;; A mini-interpreter for egraph "schedules" including running egg,
;; pruning certain kinds of nodes, extracting expressions, etc.

;; Runs rules in place. Copy the graph only when branching from the same state.
(define (egraph-run-rules egg-graph
                          egg-rules
                          #:node-limit [node-limit #f]
                          #:iter-limit [iter-limit #f]
                          #:scheduler [scheduler 'backoff])
  (define iteration-data (egraph-run egg-graph egg-rules node-limit iter-limit scheduler))

  (when (egraph_is_unsound_detected egg-graph)
    (warn 'unsound-egraph #:url "faq.html#unsound-egraph" "unsoundness detected in the egraph"))
  (timeline-push! 'stop (~a (egraph_get_stop_reason egg-graph)) 1)
  iteration-data)

(define (egraph-analyze-rewrite-impact block vs ctx iter)
  (define egg-graph (egraph_create))
  (egraph-add-exprs egg-graph block vs ctx)
  (egraph-run-rules egg-graph '())
  (when (> iter 0)
    (egraph-run-rules egg-graph (convert-rules (*rules*)) #:iter-limit iter))
  (define initial-size (iteration-data-num-nodes (last (egraph-run-rules egg-graph '()))))
  (define (size-after graph rules)
    (define data (egraph-run-rules graph (convert-rules rules) #:iter-limit 2))
    (if (empty? data)
        initial-size
        (iteration-data-num-nodes (last data))))
  (define results
    (for/list ([rule (in-list (*rules*))])
      (define size (size-after (egraph_copy egg-graph) (list rule)))
      (cons rule (- size initial-size))))
  (define final-size (size-after egg-graph (*rules*)))
  (values initial-size final-size results))

(define (egraph-run-schedule block vs schedule ctx root-reprs)
  ; allocate the e-graph
  (define egg-graph (egraph_create))

  ; insert expressions into the e-graph
  (define root-ids (egraph-add-exprs egg-graph block vs ctx))
  (define rebuild-data (egraph-run-rules egg-graph '()))

  (define (rewrite-node-limit initial-size)
    (if initial-size
        (max 0 (- (*node-limit*) initial-size))
        (*node-limit*)))

  ; run the schedule
  (define lower-roots #f)
  (for/fold ([rewrite-initial-size (iteration-data-num-nodes (last rebuild-data))])
            ([step (in-list schedule)])
    (define iteration-data
      (match step
        ['lower
         (set! lower-roots (seed-do-lower-eclasses! egg-graph ctx root-ids root-reprs))
         (define rules (convert-rules (platform-do-lowering-rules)))
         (egraph-run-rules egg-graph rules #:iter-limit 1 #:scheduler 'simple)]
        ['unsound
         (define rules (convert-rules (*sound-removal-rules*)))
         (egraph-run-rules egg-graph rules #:iter-limit 1 #:scheduler 'simple)]
        ['rewrite
         (define rules (convert-rules (*rules*)))
         (egraph-run-rules egg-graph rules #:node-limit (rewrite-node-limit rewrite-initial-size))]))

    ; get cost statistics
    (for ([iter (in-list iteration-data)]
          [i (in-naturals)])
      (define cnt (iteration-data-num-nodes iter))
      (define cost (for/sum ([id (in-list root-ids)]) (egraph_get_cost egg-graph id i)))
      (timeline-push! 'egraph i cnt cost (iteration-data-time iter)))

    (if (empty? iteration-data)
        rewrite-initial-size
        (iteration-data-num-nodes (last iteration-data))))

  ; root eclasses may have changed
  (define root-ids* (map (lambda (id) (egraph_find egg-graph id)) root-ids))
  (define lower-roots*
    (and lower-roots
         (for/list ([root-lower-ids (in-list lower-roots)])
           (for/hash ([(repr id) (in-hash root-lower-ids)])
             (values repr (egraph_find egg-graph id))))))
  ; return what we need
  (values root-ids* lower-roots* egg-graph))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public API
;;
;; Most calls to egg should be done through this interface.
;;  - `make-egraph`: constructs an egraph and runs rules on it
;;  - `egraph-equal?`: test if two expressions are equal
;;  - `egraph-prove`: return a proof that two expressions are equal
;;  - `egraph-best`: return a block with the best versions of another block
;;  - `egraph-variations`: return a block with all versions of another block

;; Herbie's version of an egg runner.
;; Defines parameters for running rewrite rules with egg
(struct egg-runner (block schedule ctx new-roots lower-roots egg-graph)
  #:transparent ; for equality
  #:methods gen:custom-write ; for abbreviated printing
  [(define (write-proc alt port mode)
     (fprintf port "#<egg-runner>"))])

;; Constructs an egg runner.
;;
;; The schedule is a list of step symbols:
;;  - `rewrite`: run rewrite rules up to node limit with backoff scheduler
;;  - `unsound`: run sound-removal rules for 1 iteration with simple scheduler
;;  - `lower`: seed and run do-lower rules for 1 iteration
;; `#:root-reprs` preserves requested output types when specs erase casts.
(define (make-egraph block vs schedule ctx #:root-reprs [root-reprs #f])
  (define (oops! fmt . args)
    (apply error 'verify-schedule! fmt args))
  ; verify the schedule
  (for ([step (in-list schedule)])
    (unless (memq step '(lower unsound rewrite))
      (oops! "unknown schedule step `~a`" step)))

  (define-values (root-ids lower-roots egg-graph)
    (egraph-run-schedule block vs schedule ctx root-reprs))

  ; make the runner
  (egg-runner block schedule ctx root-ids lower-roots egg-graph))

(module+ test
  (require "../syntax/load-platform.rkt")
  (activate-platform! "c")
  (test-case "do-lower terms produce implementations"
    (define ctx (context '(x) <binary64> (list <binary64>)))
    (define-values (block vs) (progs->block (list '(+ x 1)) #:ctx ctx))
    (define runner (make-egraph block vs '(lower) ctx))
    (define vals (egraph-best runner block (list <binary64>)))
    (check-equal? (car ((block-exprs block) (first (first vals)))) '+.f64))

  (test-case "do-lower terms handle nullary implementations"
    (define ctx (context '() <binary64> '()))
    (define-values (block vs) (progs->block (list '(PI)) #:ctx ctx))
    (define runner (make-egraph block vs '(lower) ctx))
    (define vals (egraph-best runner block (list <binary64>)))
    (check-equal? ((block-exprs block) (first (first vals))) '(PI.f64)))

  (test-case "do-lower terms use typed leaf rules"
    (define ctx (context '(x) <binary64> (list <binary64>)))
    (define-values (block vs) (progs->block (list 'x 1) #:ctx ctx))
    (define runner (make-egraph block vs '(lower) ctx))
    (define vals (egraph-best runner block (list <binary64> <binary64>)))
    (check-equal? (val-def (first (first vals))) 'x)
    (check-equal? (val-def (first (second vals))) (literal 1 'binary64)))

  (test-case "do-lower terms support nested array representations"
    (define vec (make-array-representation <binary64> <binary64> <binary64>))
    (define mat (make-array-representation vec vec vec))
    (define ctx (context '(x) mat (list mat)))
    (define-values (block vs) (progs->block (list 'x) #:ctx ctx))
    (define runner (make-egraph block vs '(lower) ctx))
    (define vals (egraph-best runner block (list mat)))
    (check-equal? (val-def (first (first vals))) 'x))

  (test-case "do-lower preserves mixed-precision root representations"
    (dynamic-wind (lambda () (activate-platform! "herbie20"))
                  (lambda ()
                    (define ctx (context '(x) <binary64> (list <binary32>)))
                    (define impl-block (block-empty ctx))
                    (define impl-v (block-add! impl-block '(binary32->binary64 x)))
                    (define spec-block (block-empty ctx))
                    (define spec-vs
                      (block-to-spec! impl-block spec-block (list impl-v (block-add! impl-block 'x))))
                    (define reprs (list <binary64> <binary32>))
                    (define runner (make-egraph spec-block spec-vs '(lower) ctx #:root-reprs reprs))
                    (define vals (egraph-best runner impl-block reprs))
                    (check-equal? (map (block-exprs impl-block) (map first vals))
                                  '((binary32->binary64 x) x)))
                  (lambda () (activate-platform! "c")))))

(module+ test
  (test-case "do-lower converts mixed-precision arguments"
    (dynamic-wind
     (lambda () (activate-platform! "herbie20"))
     (lambda ()
       (define ctx (context '(x) <binary64> (list <binary32>)))
       (define-values (block vs) (progs->block (list '(+ x 1)) #:ctx ctx))
       (define runner (make-egraph block vs '(lower) ctx #:root-reprs (list <binary64>)))
       (define exprs
         (map (block-exprs block) (first (egraph-variations runner block (list <binary64>)))))
       (check-not-false
        (member (list '+.f64 (list 'binary32->binary64 'x) (literal 1 'binary64)) exprs equal?))
       (check-false (for/or ([expr (in-list exprs)])
                      (and (list? expr)
                           (= (length expr) 3)
                           (eq? (first expr) '+.f64)
                           (equal? (second expr) 'x)))))
     (lambda () (activate-platform! "c")))))

(module+ test
  (require "../syntax/load-platform.rkt")
  (test-case "initial rebuild canonicalizes exact division literals"
    (activate-platform! "c")
    (define rebuild-ctx (context '(x y) <binary64> (list <binary64> <binary64>)))
    (define expr '(+ (/ 1 2) (* x y)))
    (define-values (block vs) (progs->block (list expr) #:ctx rebuild-ctx))
    (define runner (make-egraph block vs '() rebuild-ctx))
    (define egg-graph (egg-runner-egg-graph runner))
    (define eclasses (u32vector->list (egraph_get_eclasses egg-graph)))

    (check-false (for*/or ([id (in-list eclasses)]
                           [enode (in-vector (egraph-get-eclass egg-graph id))])
                   (match enode
                     [(list '/ _ ...) #t]
                     [_ #f])))))

(define (egraph-equal? runner start end)
  (define ctx (egg-runner-ctx runner))
  (define egg-graph (egg-runner-egg-graph runner))
  (egraph-expr-equal? egg-graph start end ctx))

(define (egraph-roots-equal? runner idx1 idx2)
  (define root-ids (egg-runner-new-roots runner))
  (= (list-ref root-ids idx1) (list-ref root-ids idx2)))

(define (egraph-prove runner start-v end-v)
  (define ctx (egg-runner-ctx runner))
  (define egg-graph (egg-runner-egg-graph runner))
  (define block (egg-runner-block runner))
  (define exprs (block-exprs block))
  (define start (exprs start-v))
  (define end (exprs end-v))

  (unless (egraph-expr-equal? egg-graph start end ctx)
    (error 'egraph-prove "cannot prove ~a is equal to ~a; not equal" start end))
  (define proof (egraph-get-proof egg-graph start end ctx))
  (when (null? proof)
    (error 'egraph-prove "proof extraction failed between`~a` and `~a`" start end))
  proof)

(define/reset *platform-extraction-cost-cache* (make-hasheq))

(define (platform-extraction-cost-table)
  (hash-ref!
   (*platform-extraction-cost-cache*)
   (*active-platform*)
   (lambda ()
     (define (scaled-cost cost)
       (inexact->exact (round (* cost 1000))))
     (define repr-costs
       (for/list ([repr (in-list (platform-reprs (*active-platform*)))])
         (format "repr\t~a\t~a"
                 (representation->token repr)
                 (scaled-cost (platform-repr-cost (*active-platform*) repr)))))
     (define impl-costs
       (filter values
               (for/list ([impl (in-list (platform-impls (*active-platform*)))])
                 (define cost (impl-info impl 'cost))
                 (match (impl-info impl 'aggregate)
                   [(cost-aggregate base) (format "impl\t~a\tif\t~a" impl (scaled-cost base))]
                   [(? procedure? aggregate)
                    #:when (eq? aggregate +)
                    (format "impl\t~a\tsum\t~a" impl (scaled-cost cost))]
                   ;; Preserve the existing AstSize fallback for arbitrary Racket aggregates.
                   [_ #f]))))
     (define pow-exponents
       (for/list ([impl (in-list (platform-impls (*active-platform*)))])
         (match (impl-info impl 'spec)
           [(list 'pow _ exponent)
            (define exponent-idx
              (for/first ([var (in-list (impl-info impl 'vars))]
                          [i (in-naturals)]
                          #:when (equal? var exponent))
                i))
            (and exponent-idx (format "pow\t~a\t~a" impl exponent-idx))]
           [_ #f])))
     (string-join (append repr-costs impl-costs (filter values pow-exponents)) "\n"))))

;; Extract all requested classes into one DAG. A shared spec node (e.g. a
;; number) can still need distinct block values at different precisions.
(define (extract-best runner block ids)
  (define ctx (egg-runner-ctx runner))
  (match-define (list roots nodes)
    (if (null? ids)
        '(() #())
        (egraph_extract_best_batch (egg-runner-egg-graph runner)
                                   (platform-extraction-cost-table)
                                   (list->u32vector ids))))
  (define indices (make-immutable-hasheqv (map cons ids roots)))
  (define vals (make-hash))
  (define (add-node idx type)
    (hash-ref! vals
               (cons idx type)
               (lambda ()
                 (match (vector-ref nodes idx)
                   [(? number? n)
                    (block-push! block
                                 (if (representation? type)
                                     (literal n (representation-name type))
                                     n))]
                   [(? symbol? op)
                    (block-push! block
                                 (if (string-prefix? (symbol->string op) "$var")
                                     (egg-var->var op ctx)
                                     (list op)))]
                   [(list (? typed-leaf-op?) child) (add-node child type)]
                   [(list '$approx spec impl)
                    (define spec-type
                      (if (representation? type)
                          (representation-type type)
                          type))
                    (block-push! block
                                 (approx (val-idx (add-node spec spec-type))
                                         (val-idx (add-node impl type))))]
                   [(cons op args)
                    (define types
                      (if (representation? type)
                          (impl-info op 'itype)
                          (spec-arg-types op (length args))))
                    (block-push! block (cons op (map val-idx (map add-node args types))))]))))
  (lambda (id repr)
    (define idx (hash-ref indices id))
    (and idx (add-node idx repr))))

(define (extraction-roots runner reprs)
  (define graph (egg-runner-egg-graph runner))
  (define lower-roots (egg-runner-lower-roots runner))
  (cond
    [(egraph_is_unsound_detected graph) (map (const #f) reprs)]
    [lower-roots
     (for/list ([root (in-list lower-roots)]
                [repr (in-list reprs)])
       (hash-ref root repr #f))]
    [else (egg-runner-new-roots runner)]))

(define (egraph-best runner block reprs)
  (define roots (extraction-roots runner reprs))
  (define best (extract-best runner block (filter values roots)))
  (for/list ([id (in-list roots)]
             [repr (in-list reprs)])
    (define val (and id (best id repr)))
    (if val
        (list val)
        '())))

(define (egraph-variations runner block reprs)
  (cond
    [(not (egg-runner-lower-roots runner)) (egraph-best runner block reprs)]
    [else
     ;; Keep each possible root operator, but extract its children optimally.
     (define graph (egg-runner-egg-graph runner))
     (define choices
       (for/list ([root (in-list (extraction-roots runner reprs))])
         (if root
             (for/list ([node (in-vector (egraph-get-eclass graph root))]
                        #:unless (do-lower-op? (car node)))
               (cons (car node) (u32vector->list (cdr node))))
             '())))
     (define ids (remove-duplicates (append-map cdr (append* choices))))
     (define best (extract-best runner block ids))
     (for/list ([nodes (in-list choices)]
                [repr (in-list reprs)])
       ;; Intern all children before their parents to preserve block order.
       (define (children node)
         (define op (car node))
         (define types
           (if (typed-leaf-op? op)
               (list repr)
               (impl-info op 'itype)))
         (cons op (map best (cdr node) types)))
       (define (variation node)
         (match node
           [(list (? typed-leaf-op?) val) val]
           [(cons op args)
            (and (andmap values args) (block-push! block (cons op (map val-idx args))))]))
       (remove-duplicates (filter-map variation (map children nodes)) #:key val-idx))]))

(define (deduplicate-exprs exprs ctxs)
  (define ctx (contexts-union ctxs))
  (define-values (block vs) (progs->block exprs #:ctx ctx))
  (define reprs (make-list (length vs) (context-repr ctx)))
  (define runner (make-egraph block vs '(rewrite lower) ctx #:root-reprs reprs))
  (define valss (egraph-best runner block reprs))
  (define block-pull (block-exprs block))
  (for/list ([orig-expr (in-list exprs)]
             [refs (in-list valss)])
    (if (empty? refs)
        orig-expr
        (block-pull (first refs)))))
