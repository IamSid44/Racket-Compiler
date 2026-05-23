#lang racket
(require racket/set racket/stream)
(require racket/fixnum)
(require "interp-Lint.rkt")
(require "interp-Lvar.rkt")
(require "interp-Lif.rkt")
(require "interp-Cvar.rkt")
(require "interp-Cif.rkt")
(require "interp-Lwhile.rkt")
(require "interp-Cwhile.rkt")
(require "interp-Lvec.rkt")
(require "interp-Lvec-prime.rkt")
(require "interp-Lfun.rkt")
(require "interp-Lfun-prime.rkt")
(require "interp-Cvec.rkt")
(require "interp-Cfun.rkt")
(require "interp.rkt")
(require "type-check-Lvar.rkt")
(require "type-check-Lif.rkt")
(require "type-check-Cvar.rkt")
(require "type-check-Cif.rkt")
(require "type-check-Lwhile.rkt")
(require "type-check-Cwhile.rkt")
(require "type-check-Lvec.rkt")
(require "type-check-Lfun.rkt")
(require "type-check-Cvec.rkt")
(require "type-check-Cfun.rkt")
(require "utilities.rkt")
(require graph)
(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lint examples
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The following compiler pass is just a silly one that doesn't change
;; anything important, but is nevertheless an example of a pass. It
;; flips the arguments of +. -Jeremy
(define (flip-exp e)
  (match e
    [(Var x) e]
    [(Prim 'read '()) (Prim 'read '())]
    [(Prim '- (list e1)) (Prim '- (list (flip-exp e1)))]
    [(Prim '+ (list e1 e2)) (Prim '+ (list (flip-exp e2) (flip-exp e1)))]))

(define (flip-Lint e)
  (match e
    [(Program info e) (Program info (flip-exp e))]))


;; Next we have the partial evaluation pass described in the book.
(define (pe-neg r)
  (match r
    [(Int n) (Int (fx- 0 n))]
    [else (Prim '- (list r))]))

(define (pe-add r1 r2)
  (match* (r1 r2)
    [((Int n1) (Int n2)) (Int (fx+ n1 n2))]
    [(_ _) (Prim '+ (list r1 r2))]))

(define (pe-exp e)
  (match e
    [(Int n) (Int n)]
    [(Prim 'read '()) (Prim 'read '())]
    [(Prim '- (list e1)) (pe-neg (pe-exp e1))]
    [(Prim '+ (list e1 e2)) (pe-add (pe-exp e1) (pe-exp e2))]
    [(Prim '- (list e1 e2)) (pe-add (pe-exp e1) (pe-neg (pe-exp e2)))]
    ))

(define (pe-Lint p)
  (match p
    [(Program info e) (Program info (pe-exp e))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HW1 Passes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shrink pass
; It changes all the ANDs and ORs into conditionals for short circuit evaluation

; Shrink a top-level definition by shrinking only its body.
(define (shrink-def d)
  (match d
    [(Def f params rty info body)
     (Def f params rty info (shrink-exp body))]
    [_ (error "Unhandled case in shrink-def" d)]))

(define (shrink-exp e)
  (match e
    [(Int n) e]
    [(Bool b) e]
    [(Var x) e]
    [(Void) e]
    [(Let x rhs body) (Let x (shrink-exp rhs) (shrink-exp body))]
    [(If cnd thn els) (If (shrink-exp cnd) (shrink-exp thn) (shrink-exp els))]
    ; Recursively shrink function position and arguments.
    [(Apply fun args) (Apply (shrink-exp fun) (map shrink-exp args))]
    [(Prim 'and (list e1 e2)) (If (shrink-exp e1) (shrink-exp e2) (Bool #f))] ; Short-circuit evaluation for and and or
    [(Prim 'or (list e1 e2)) (If (shrink-exp e1) (Bool #t) (shrink-exp e2))]
    [(Prim op es) (Prim op (map shrink-exp es))]
    [(SetBang x rhs) (SetBang x (shrink-exp rhs))]
    [(Begin es body) (Begin (map shrink-exp es) (shrink-exp body))]
    [(WhileLoop cnd body) (WhileLoop (shrink-exp cnd) (shrink-exp body))]
    [else (error "Unhandled case in shrink-exp" e)]))

(define (shrink p)
  (match p
    [(ProgramDefsExp info ds body)
     (define ds^ (for/list ([d ds]) (shrink-def d)))
     (ProgramDefsExp info ds^ (shrink-exp body))]
    [(ProgramDefs info ds)
     (ProgramDefs info (for/list ([d ds]) (shrink-def d)))]
    [(Program info e)
     (ProgramDefsExp info '() (shrink-exp e))]
    [else (error "Unhandled case in shrink" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Uniquify pass
; All the variables are replaced with uniquely generated oness

; Uniquify one parameter and extend the local environment.
(define (uniquify-param p env)
  (match p
    [`[,x : ,t]
     (define x^ (gensym x))
     (values `[,x^ : ,t] (dict-set env x x^))]
    [else (error "Unhandled parameter form in uniquify" p)]))

; Uniquify a top-level function body under uniquely renamed parameters.
(define (uniquify-def d)
  (match d
    [(Def f params rty info body)
     (define-values (params^rev env^)
       (for/fold ([acc '()] [env^ '()]) ([p params])
         (define-values (p^ env^^) (uniquify-param p env^))
         (values (cons p^ acc) env^^))) ; Appending to the start and reversing as its an O(1) operation as opposed to appending to the end which is O(n). It is basically a linked list implementation.
     (Def f (reverse params^rev) rty info ((uniquify-exp env^) body))]
    [_ (error "Unhandled case in uniquify-def" d)]))

(define (uniquify-exp env)
  (lambda (e)
    (match e
      ; Keep unbound names unchanged so global function references survive until reveal-functions converts them to FunRef
      [(Var x) (Var (dict-ref env x x))] ; Vars carrying functions are retained
      [(Int n) (Int n)]
      [(Bool b) (Bool b)]
      [(Void) (Void)]
      [(If cnd thn els) (If ((uniquify-exp env) cnd) ((uniquify-exp env) thn) ((uniquify-exp env) els))]
      [(Let x e body)
       (let* ([new-x (gensym x)]
              [new-env (dict-set env x new-x)])
         (Let new-x ((uniquify-exp env) e) ((uniquify-exp new-env) body)))]
      [(Apply fun args)
       (Apply ((uniquify-exp env) fun)
              (for/list ([a args]) ((uniquify-exp env) a)))]
      [(Prim op es)
       (Prim op (for/list ([e es]) ((uniquify-exp env) e)))]
      [(HasType e t)
       (HasType ((uniquify-exp env) e) t)]
      [(SetBang x rhs) (SetBang (dict-ref env x x) ((uniquify-exp env) rhs))]
      [(Begin es body) (Begin (for/list ([e es]) ((uniquify-exp env) e))
                              ((uniquify-exp env) body))]
      [(WhileLoop cnd body) (WhileLoop ((uniquify-exp env) cnd) ((uniquify-exp env) body))]
      [else (error "Unhandled case in uniquify-exp" e)])))

;; uniquify : Lfun -> Lfun
(define (uniquify p)
  (match p
    [(ProgramDefsExp info ds body)
     (define ds^ (for/list ([d ds]) (uniquify-def d)))
     (ProgramDefsExp info ds^ ((uniquify-exp '()) body))]
    [(ProgramDefs info ds)
     (ProgramDefs info (for/list ([d ds]) (uniquify-def d)))]
    [else (error "Unhandled case in uniquify" p)]))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Reveal Functions pass
; Converts references to known top-level functions from Var to FunRef.

; Build an environment that maps each top-level function name to its arity.
(define (collect-fun-arities ds)
  (for/list ([d ds])
    (match d
      [(Def f params _ _ _) (cons f (length params))]
      [other (error "Expected top-level Def in collect-fun-arities" other)])))

; Extract a parameter name from either a typed or untyped parameter form.
(define (param-name p)
  (match p
    [`[,x : ,t] x]
    [else (error "Unhandled parameter form in reveal-functions" p)]))

(define (reveal-functions-exp fun-arities bound e)
  (match e
    [(Int n) e]
    [(Bool b) e]
    [(Void) e]
    [(Var x)
     (if (and (dict-has-key? fun-arities x)
              (not (set-member? bound x))) ; Convert Var to FunRef only if they are not overshadowed by a local binding
         (FunRef x (dict-ref fun-arities x))
         e)]
    [(Let x rhs body)
     (Let x
          (reveal-functions-exp fun-arities bound rhs)
          (reveal-functions-exp fun-arities (set-add bound x) body))]
    [(If cnd thn els)
     (If (reveal-functions-exp fun-arities bound cnd)
         (reveal-functions-exp fun-arities bound thn)
         (reveal-functions-exp fun-arities bound els))]
    [(Apply fun args)
     (Apply (reveal-functions-exp fun-arities bound fun)
            (for/list ([a args])
              (reveal-functions-exp fun-arities bound a)))]
    [(Prim op es)
     (Prim op (for/list ([e es])
                (reveal-functions-exp fun-arities bound e)))]
    [(HasType e t)
     (HasType (reveal-functions-exp fun-arities bound e) t)]
    [(SetBang x rhs)
     (SetBang x (reveal-functions-exp fun-arities bound rhs))]
    [(Begin es body)
     (Begin (for/list ([e es])
              (reveal-functions-exp fun-arities bound e))
            (reveal-functions-exp fun-arities bound body))]
    [(WhileLoop cnd body)
     (WhileLoop (reveal-functions-exp fun-arities bound cnd)
                (reveal-functions-exp fun-arities bound body))]
    [else (error "Unhandled case in reveal-functions-exp" e)]))

(define (reveal-functions-def fun-arities d)
  (match d
    [(Def f params rty info body)
     (define bound (for/set ([p params]) (param-name p)))
     (Def f params rty info (reveal-functions-exp fun-arities bound body))]
    [_ (error "Unhandled case in reveal-functions-def" d)]))

(define (reveal-functions p)
  (match p
    [(ProgramDefsExp info ds body)
     (define fun-arities (collect-fun-arities ds))
     (define ds^ (for/list ([d ds]) (reveal-functions-def fun-arities d)))
     (define body^ (reveal-functions-exp fun-arities (set) body))
     (ProgramDefsExp info ds^ body^)]
    [(ProgramDefs info ds)
     (define fun-arities (collect-fun-arities ds))
     (define ds^ (for/list ([d ds]) (reveal-functions-def fun-arities d)))
     (ProgramDefs info ds^)]
    [else (error "Unhandled case in reveal-functions" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Limit Functions pass
; Limits the number of arguments passed to a function to 6. If greater than 6 arguments are present, puts the 6th and beyond in a tuple which is the 6th argument.
; The change has to be made in the function declaration, the parameters, the return types, the body (needs to define teh variables as vector ref if required), and the body when applying a function should also be modified.

(define max-function-arity 6)

(define (split-at-index xs n)
  (define (split-loop remaining i front)
    (cond
      [(or (null? remaining) (= i n))
       (values (reverse front) remaining)]
      [else
       (split-loop (cdr remaining)
                   (add1 i)
                   (cons (car remaining) front))]))
  (split-loop xs 0 '()))

(define (limited-arity n)
  (if (> n max-function-arity) max-function-arity n))

(define (limit-type t)
  (match t
    [`(,ts ... -> ,rt)
     (define ts^ (for/list ([pt ts]) (limit-type pt)))
     (define rt^ (limit-type rt))
     (if (> (length ts^) max-function-arity)
         (let-values ([(first5 rest) (split-at-index ts^ 5)])
           (define packed `(Vector ,@rest))
           `(,@first5 ,packed -> ,rt^))
         `(,@ts^ -> ,rt^))]
    [`(Vector ,ts ...)
     `(Vector ,@(for/list ([et ts]) (limit-type et)))]
    [other other]))

(define (collect-limited-arities ds)
  (for/list ([d ds])
    (match d
      [(Def f params _ _ _) (cons f (limited-arity (length params)))]
      [_ (error "Expected top-level Def in collect-limited-arities" d)])))

(define (limit-functions-exp arities e)
  (match e
    [(Int n) e]
    [(Bool b) e]
    [(Void) e]
    [(Var x) e]
    [(FunRef f n) (FunRef f (dict-ref arities f n))]
    [(Let x rhs body)
     (Let x
          (limit-functions-exp arities rhs)
          (limit-functions-exp arities body))]
    [(If cnd thn els)
     (If (limit-functions-exp arities cnd)
         (limit-functions-exp arities thn)
         (limit-functions-exp arities els))]
    [(Apply fun args)
     (define fun^ (limit-functions-exp arities fun))
     (define args^ (for/list ([a args]) (limit-functions-exp arities a)))
     (if (> (length args^) max-function-arity)
         (let-values ([(first5 rest) (split-at-index args^ 5)])
           (Apply fun^ (append first5 (list (Prim 'vector rest)))))
         (Apply fun^ args^))]
    [(Prim op es)
     (Prim op (for/list ([e es]) (limit-functions-exp arities e)))]
    [(HasType e t)
     (HasType (limit-functions-exp arities e) (limit-type t))]
    [(SetBang x rhs)
     (SetBang x (limit-functions-exp arities rhs))]
    [(Begin es body)
     (Begin (for/list ([e es]) (limit-functions-exp arities e))
            (limit-functions-exp arities body))]
    [(WhileLoop cnd body)
     (WhileLoop (limit-functions-exp arities cnd)
                (limit-functions-exp arities body))]
    [else (error "Unhandled case in limit-functions-exp" e)]))

(define (limit-functions-def arities d)
  (match d
    [(Def f params rty info body)
     (define params^
       (for/list ([p params])
         (match p
           [`[,x : ,t] `[,x : ,(limit-type t)]]
           [else (error "Unhandled parameter form in limit-functions-def" p)])))
     (define rty^ (limit-type rty))
     (define body^ (limit-functions-exp arities body))
     (if (> (length params^) max-function-arity)
         (let-values ([(first5 rest-params) (split-at-index params^ 5)])
           (define packed-param-var (gensym 'packed-args))
           (define rest-types
             (for/list ([p rest-params])
               (match p
                 [`[,x : ,t] t]
                 [else (error "Unhandled parameter form in limit-functions-def" p)])))
           (define packed-param `[,packed-param-var : (Vector ,@rest-types)])
           (define body-with-unpacks
             (for/fold ([acc body^]) ([p (in-list (reverse rest-params))]
                                      [i (in-naturals 0)])
               (match p
                 [`[,x : ,t]
                  (Let x
                       (Prim 'vector-ref
                             (list (Var packed-param-var)
                                   (Int (- (length rest-params) i 1))))
                       acc)]
                 [else (error "Unhandled parameter form in limit-functions-def" p)])))
           (Def f (append first5 (list packed-param)) rty^ info body-with-unpacks))
         (Def f params^ rty^ info body^))]
    [_ (error "Unhandled case in limit-functions-def" d)]))

(define (limit-functions p)
  (match p
    [(ProgramDefsExp info ds body)
     (define arities (collect-limited-arities ds))
     (define ds^ (for/list ([d ds]) (limit-functions-def arities d)))
     (define body^ (limit-functions-exp arities body))
     (ProgramDefsExp info ds^ body^)]
    [(ProgramDefs info ds)
     (define arities (collect-limited-arities ds))
     (ProgramDefs info
                  (for/list ([d ds]) (limit-functions-def arities d)))]
    [else (error "Unhandled case in limit-functions" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Expose Allocation pass
; All the tuples are wrapped in a HasType node by the typechecker. This pass takes such a node, tries to allocate space for the elements and the tag by calling the garbage collector if necessary and then initializes the tuple with the elements. 
; The order of actions is as follows:
; 1. Generate temporary variables for the elements, recursively call expose allocation on the elements, get the size of the tuple in bytes. 
; 2. The temporary variables are just to set the elements of the tuple in a Let. We create a nested Let for the elements and call the garbage collector before the initialization.
; 3. After the garbage collection, we allocate the space and the address of the allocated space is stored in vec-var (which is gensym 'alloc) and set each of the positions of the tuple with the temporary variables.

; An example transformation of the pass is as follows - 

; (has-type (vector e0…en–1) type)

; (let ([x0 e0]) ... (let ([xn–1 en–1])
; (let ([_ (if (< (+ (global-value free_ptr) bytes)
; (global-value fromspace_end))
; (void)
; (collect bytes))])
; (let ([v (allocate len type)])
; (let ([_ (vector-set! v 0 x0)]) ...
; (let ([_ (vector-set! v n–1 xn–1)])
; v) ... )))) ...)

(define (expose_allocation-exp e)
  (match e
    [(Var x) e]
    [(Int n) e]
    [(Bool b) e]
    [(Void) e]
    [(FunRef f n) e]

    ; The type checker wraps the vector creations in a HasType node
    [(HasType (Prim 'vector es) t)
     (define len (length es))
     (define bytes (+ 8 (* len 8))) ; Includes space for the tag

     (define tmps (for/list ([_ es]) (gensym 'vecinit))) ; Temp names for all the elements
     (define exposed-es (map expose_allocation-exp es)) ; Process each element

     (define vec-var (gensym 'alloc))

     ; Initialization - (let ([_ (vector-set! vec-var 0 tmp0)]) ...)
     (define (build-vector-sets temp-vars index)
       (match temp-vars
         ['() (Var vec-var)]
         [(cons tmp rest-tmps)
          (Let (gensym '_)
               (Prim 'vector-set! (list (Var vec-var) (Int index) (Var tmp)))
               (build-vector-sets rest-tmps (+ index 1)))]))
     (define set-and-return (build-vector-sets tmps 0))

     (define alloc-let (Let vec-var (Allocate len t) set-and-return))

     (define gc-check
       (Let (gensym '_)
            (If (Prim '< (list (Prim '+ (list (GlobalValue 'free_ptr) (Int bytes))) (GlobalValue 'fromspace_end)))
                (Void)
                (Collect bytes))
            alloc-let))

     (define (build-init-lets temp-vars exprs)
       (match* (temp-vars exprs)
         [('() '()) gc-check]
         [((cons tmp rest-tmps) (cons exp rest-exprs)) (Let tmp exp (build-init-lets rest-tmps rest-exprs))]))
     (build-init-lets tmps exposed-es)]

    ; Other cases
    [(Apply fun args) ; fun need not be just a FunRef, can be anything (eg. lfun_test_13)
     (Apply (expose_allocation-exp fun)
            (for/list ([a args]) (expose_allocation-exp a)))]
    [(Prim 'vector-ref es) (Prim 'vector-ref (map expose_allocation-exp es))]
    [(Prim 'vector-set! es) (Prim 'vector-set! (map expose_allocation-exp es))]
    [(Prim 'vector-length es) (Prim 'vector-length (map expose_allocation-exp es))]
    
    [(Let x rhs body) (Let x (expose_allocation-exp rhs) (expose_allocation-exp body))]
    [(If cnd thn els) (If (expose_allocation-exp cnd) (expose_allocation-exp thn) (expose_allocation-exp els))]
    [(Prim op es) (Prim op (map expose_allocation-exp es))]
    [(SetBang x rhs) (SetBang x (expose_allocation-exp rhs))]
    [(Begin es body) (Begin (map expose_allocation-exp es) (expose_allocation-exp body))]
    [(WhileLoop cnd body) (WhileLoop (expose_allocation-exp cnd) (expose_allocation-exp body))]
    [_ (error "Unhandled case in expose_allocation-exp" e)]))

(define (expose_allocation-def d)
  (match d
    [(Def f params rty info body)
     (Def f params rty info (expose_allocation-exp body))]
    [_ (error "Unhandled case in expose_allocation-def" d)]))

(define (expose_allocation p)
  (match p
    [(ProgramDefsExp info ds body)
     (define ds^ (for/list ([d ds]) (expose_allocation-def d)))
     (define body^ (expose_allocation-exp body))
     (ProgramDefsExp info ds^ body^)]
    [(ProgramDefs info ds)
     (ProgramDefs info (for/list ([d ds]) (expose_allocation-def d)))]
    [else (error "Unhandled case in expose_allocation" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Uncover get pass
; This pass uncovers the mutable variables by changing the Var to GetBang if it is mutable. It also collects the set! variables in the program and then uses that set to determine which variables are mutable.

(define (collect-set! e)
  (match e
    [(Var x) (set)]
    [(Int n) (set)]
    [(Bool b) (set)]
    [(Void) (set)]
    [(FunRef f n) (set)]
    
    [(Allocate len t) (set)]
    [(GlobalValue x) (set)]
    [(Collect bytes) (set)]
    
    [(Let x rhs body) (set-union (collect-set! rhs) (collect-set! body))]
    [(If cnd thn els) (set-union (collect-set! cnd) (collect-set! thn) (collect-set! els))]
    [(Apply fun args)
     (set-union (collect-set! fun)
                (apply set-union (set) (map collect-set! args)))]
    [(Prim op es) (apply set-union (set) (map collect-set! es))]
    [(HasType e t) (collect-set! e)]
    [(SetBang x rhs) (set-union (set x) (collect-set! rhs))]
    [(Begin es body) (apply set-union (collect-set! body) (map collect-set! es))]
    [(WhileLoop cnd body) (set-union (collect-set! cnd) (collect-set! body))]
    [else (error "Unhandled case in collect-set!" e)]))

(define (collect-set!-def d)
  (match d
    [(Def _ _ _ _ body) (collect-set! body)]
    [other (error "Unhandled case in collect-set!-def" other)]))

(define ((uncover-get!-exp set!-vars) e)
  (match e
    [(Var x)
     (if (set-member? set!-vars x)
         (GetBang x) ; It is mutable, mark it as a GetBang
         (Var x))]   ; It is immutable, leave it as a Var
    [(Int n) (Int n)]
    [(Bool b) (Bool b)]
    [(Void) (Void)]
    [(FunRef f n) (FunRef f n)]
    [(Let x rhs body) (Let x ((uncover-get!-exp set!-vars) rhs) ((uncover-get!-exp set!-vars) body))]
    [(If cnd thn els) (If ((uncover-get!-exp set!-vars) cnd)
                          ((uncover-get!-exp set!-vars) thn)
                          ((uncover-get!-exp set!-vars) els))]
    [(Apply fun args)
     (Apply ((uncover-get!-exp set!-vars) fun)
            (map (uncover-get!-exp set!-vars) args))]
    [(Prim op es) (Prim op (map (uncover-get!-exp set!-vars) es))]
    [(HasType e t) (HasType ((uncover-get!-exp set!-vars) e) t)]
    [(SetBang x rhs) (SetBang x ((uncover-get!-exp set!-vars) rhs))]
    [(Begin es body) (Begin (map (uncover-get!-exp set!-vars) es) ((uncover-get!-exp set!-vars) body))]
    [(WhileLoop cnd body) (WhileLoop ((uncover-get!-exp set!-vars) cnd) ((uncover-get!-exp set!-vars) body))]

    [(Allocate len t) e]
    [(GlobalValue x) e]
    [(Collect bytes) e]
    [else (error "Unhandled case in uncover-get!-exp" e)]))

(define (uncover-get!-def set!-vars d)
  (match d
    [(Def f params rty info body)
     (Def f params rty info ((uncover-get!-exp set!-vars) body))]
    [other (error "Unhandled case in uncover-get!-def" other)]))

(define (uncover-get! p)
  (match p
    [(ProgramDefsExp info ds body)
     (define mutable-vars
       (set-union
        (collect-set! body)
        (apply set-union (set) (for/list ([d ds]) (collect-set!-def d)))))
     (define ds^ (for/list ([d ds]) (uncover-get!-def mutable-vars d)))
     (define body^ ((uncover-get!-exp mutable-vars) body))
     (ProgramDefsExp info ds^ body^)]
    [(ProgramDefs info ds)
     (define mutable-vars
       (apply set-union (set) (for/list ([d ds]) (collect-set!-def d))))
     (ProgramDefs info (for/list ([d ds]) (uncover-get!-def mutable-vars d)))]
    [else (error "Unhandled case in uncover-get!" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Remove Complex Operands pass
; This pass ensures that all the arguments to primitive operations are simple atoms (variables, literals) and if not, it creates temporary variables for them and adds Let bindings to compute the complex expressions.

; If it is complex, it returns a list of variable and binding. The binding is a list of list of variable and rco_exp e. This is to be able to append the bindings later.
(define (rco_atom e)
  (match e
    [(Var x) (list (Var x) '())]
    [(Int n) #:when (<= (abs n) (expt 2 16)) (list (Int n) '())]
    [(Bool b) (list (Bool b) '())]
    [(Void) (list (Void) '())]
    [else
     (let ([tmp (gensym 'tmp)])
       (list (Var tmp) (list (list tmp (rco_exp e)))))]))

; Returns a list containing: (list-of-atoms combined-bindings)
(define (process-args es)
  (match es
    ['() (list '() '())]
    [(cons e rest)
     (match (rco_atom e)
       [(list atom binding)
        (match (process-args rest)
          [(list atoms bindings)
           (list (cons atom atoms) (append binding bindings))])])]))

; Wrap the body in Let bindings
(define (make-let bindings body)
  (match bindings
    ['() body]
    [(cons b rest)
     (match b
       [(list v e) (Let v e (make-let rest body))])]))

(define (rco_exp e)
  (match e
    [(Var x) (Var x)]
    [(Int n) (Int n)]
    [(Bool b) (Bool b)]
    [(Void) (Void)]
    [(FunRef f n) (FunRef f n)]
    [(GetBang x) (GetBang x)]
    [(SetBang x rhs) (SetBang x (rco_exp rhs))]
    [(Begin es body) (Begin (map rco_exp es) (rco_exp body))]
    [(WhileLoop cnd body) (WhileLoop (rco_exp cnd) (rco_exp body))]
    [(Let x rhs body) (Let x (rco_exp rhs) (rco_exp body))]
    [(If cnd thn els) (If (rco_exp cnd) (rco_exp thn) (rco_exp els))]

    [(Apply fun args)
     (match (rco_atom fun)
       [(list fun-atom fun-bindings)
        (match (process-args args)
          [(list arg-atoms arg-bindings)
           (make-let (append fun-bindings arg-bindings)
                     (Apply fun-atom arg-atoms))])])]

    [(Allocate len t) e]
    [(GlobalValue x) e]
    [(Collect bytes) e]

    [(Prim op es)
     (match (process-args es)
       [(list atoms bindings)
        (make-let bindings (Prim op atoms))])]))

(define (rco_def d)
  (match d
    [(Def f params rty info body)
     (Def f params rty info (rco_exp body))]
    [other (error "Unhandled case in rco_def" other)]))

;; remove-complex-opera* : Lvar -> Lvar^mon
(define (remove-complex-opera* p)
  (match p
    [(ProgramDefsExp info ds body)
     (define ds^ (for/list ([d ds]) (rco_def d)))
     (define body^ (rco_exp body))
     (ProgramDefsExp info ds^ body^)]
    [(ProgramDefs info ds)
     (ProgramDefs info (for/list ([d ds]) (rco_def d)))]
    [else (error "Unhandled case in remove-complex-operan*")]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Explicate control pass
; This pass transforms the tree structure to a linear structure. It also creates basic blocks and labels for the control flow. The basic blocks are stored in the global variable basic-blocks as a list of pairs of label and tail. The tail is a linear structure that ends with a Goto or Return.

(define basic-blocks '())

(define (create_block tail)
  (match tail
    [(Goto label) (Goto label)]
    [else (define label (gensym 'block))
          (set! basic-blocks (cons (cons label tail) basic-blocks))
          (Goto label)]))

(define (explicate_tail e)
  (match e
    [(Var x) (Return (Var x))]
    [(Int n) (Return (Int n))]
    [(Bool b) (Return (Bool b))]
    [(Void) (Return (Void))]
    [(FunRef f n) (Return (FunRef f n))]
    [(GetBang x) (Return (Var x))]
    [(SetBang x rhs) (explicate_assign rhs x (Return (Void)))]
    [(WhileLoop cnd body) (explicate_effect e (Return (Void)))]
    [(Begin es body) (foldr explicate_effect (explicate_tail body) es)]
    [(Let x rhs body) (explicate_assign rhs x (explicate_tail body))]

    [(Allocate len t) (Return (Allocate len t))]
    [(GlobalValue g) (Return (GlobalValue g))]
    [(Prim 'vector-set! es) (Seq (Prim 'vector-set! es) (Return (Void)))]
    [(Collect bytes) (Seq (Collect bytes) (Return (Void)))]
    [(Apply fun args) (TailCall fun args)]

    [(Prim op es) (Return (Prim op es))] ; vector-length and vector-ref are handled here
    [(If cnd thn els) (explicate_pred cnd (explicate_tail thn) (explicate_tail els))]
    [else (error "explicate_tail unhandled case" e)]))

(define (explicate_assign e x cont)
  (match e
    [(Var y) (Seq (Assign (Var x) (Var y)) cont)]
    [(Int n) (Seq (Assign (Var x) (Int n)) cont)]
    [(Bool b) (Seq (Assign (Var x) (Bool b)) cont)]
    [(Void) (Seq (Assign (Var x) (Void)) cont)]
    [(FunRef f n) (Seq (Assign (Var x) (FunRef f n)) cont)]
    [(GetBang y) (Seq (Assign (Var x) (Var y)) cont)]
    [(SetBang y rhs) (explicate_assign rhs y (Seq (Assign (Var x) (Void)) cont))]
    [(Begin es body) (foldr explicate_effect (explicate_assign body x cont) es)]
    [(WhileLoop cnd body) (explicate_effect e (Seq (Assign (Var x) (Void)) cont))]
    [(Let y rhs body) (explicate_assign rhs y (explicate_assign body x cont))]
    [(Apply fun args) (Seq (Assign (Var x) (Call fun args)) cont)]

    [(Allocate len t) (Seq (Assign (Var x) (Allocate len t)) cont)]
    [(GlobalValue g) (Seq (Assign (Var x) (GlobalValue g)) cont)]
    [(Prim 'vector-set! es) (Seq (Prim 'vector-set! es) (Seq (Assign (Var x) (Void)) cont))]
    [(Collect bytes) (Seq (Collect bytes) (Seq (Assign (Var x) (Void)) cont))]
    
    [(Prim op es) (Seq (Assign (Var x) (Prim op es)) cont)] ; vector-length and vector-ref are handled here
    [(If cnd thn els) (define cont-block (create_block cont))
                      (explicate_pred cnd (explicate_assign thn x cont-block) (explicate_assign els x cont-block))]
    [else (error "explicate_assign unhandled case" e)]))

; While and SetBang are not part of this function as they do not set any value
(define (explicate_pred cnd thn els)
  (match cnd
    [(Var x) (IfStmt (Prim 'eq? (list (Var x) (Bool #t)))
                     (create_block thn)
                     (create_block els))]
    [(Bool b) (if b thn els)] ; Partial evaluation - uses 'if' function of racket, not our AST node!
    [(Prim 'not (list e^)) (explicate_pred e^ els thn)] ; Swap branches
    [(Prim op es) #:when (member op '(eq? < <= > >=))
                  (IfStmt (Prim op es) (create_block thn) (create_block els))]
    ; Other boolean-producing primitives (for example, vector-ref of a Boolean slot)
    [(Prim op es)
     (define tmp (gensym 'tmp))
     (explicate_assign (Prim op es) tmp (explicate_pred (Var tmp) thn els))]
    [(Apply fun args)
     (define tmp (gensym 'tmp))
     (explicate_assign (Apply fun args) tmp (explicate_pred (Var tmp) thn els))]
    [(Let x rhs body) (explicate_assign rhs x (explicate_pred body thn els))]
    [(GetBang x) (IfStmt (Prim 'eq? (list (Var x) (Bool #t)))
                         (create_block thn)
                         (create_block els))]
    [(Begin es body) (foldr explicate_effect (explicate_pred body thn els) es)]
    [(If cnd^ thn^ els^)
     (define thn-block (create_block thn))
     (define els-block (create_block els))
     (explicate_pred cnd^ (explicate_pred thn^ thn-block els-block) (explicate_pred els^ thn-block els-block))]
    [else (error "explicate_pred unhandled case" cnd)]))

(define (explicate_effect e cont)
  (match e
    [(Var _) cont]
    [(Int _) cont]
    [(Bool _) cont]
    [(Void) cont]
    [(FunRef _ _) cont]
    [(GetBang _) cont]
    [(Let x rhs body) (explicate_assign rhs x (explicate_effect body cont))]
    [(Prim 'read '()) (Seq (Prim 'read '()) cont)]
    [(Apply fun args) (Seq (Call fun args) cont)]

    [(Allocate len t) cont]
    [(GlobalValue x) cont]
    [(Prim 'vector-set! es) (Seq (Prim 'vector-set! es) cont)]
    [(Collect bytes) (Seq (Collect bytes) cont)]
    
    [(Prim op es) cont]
    [(SetBang x rhs) (explicate_assign rhs x cont)]
    [(Begin es body) (foldr explicate_effect (explicate_effect body cont) es)]
    [(If cnd thn els) (define cont-block (create_block cont))
                      (explicate_pred cnd (explicate_effect thn cont-block) (explicate_effect els cont-block))]
    [(WhileLoop cnd body) (define loop-label (gensym 'loop))
                          (define cont-block (create_block cont))
                          (define body-tail (explicate_effect body (Goto loop-label)))
                          (set! basic-blocks (cons (cons loop-label (explicate_pred cnd body-tail cont-block)) basic-blocks))
                          (Goto loop-label)] 
    [else (error "explicate_effect unhandled case" e)]))

; explicate-control : Lfun^mon -> Cfun
(define (explicate-control-def d)
  (match d
    [(Def f params rty info body)
     (set! basic-blocks '())
     (define start-label (symbol-append f '_start))
     (define start-tail (explicate_tail body))
     (set! basic-blocks (cons (cons start-label start-tail) basic-blocks))
     (Def f params rty info basic-blocks)]
    [other (error "explicate-control-def unhandled case" other)]))

(define (explicate-control p)
  (match p
    [(ProgramDefsExp info ds body)
     (define ds^ (for/list ([d ds]) (explicate-control-def d)))
     (define main-def (explicate-control-def (Def 'main '() 'Integer '() body)))
     (ProgramDefs info (append ds^ (list main-def)))]
    [(Program info e)
     (explicate-control (ProgramDefsExp info '() e))]
    [(ProgramDefs info ds)
     (ProgramDefs info (for/list ([d ds]) (explicate-control-def d)))]
    [else (error "explicate-control unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Select instructions pass
; Thiss pass takes the blocks of program as input and converts them to pseudo x86 instructions

(define (op->cc op)
  (match op
    ['eq? 'e]
    ['< 'l]
    ['<= 'le]
    ['> 'g]
    ['>= 'ge]))

(define calling-convention-regs '(rdi rsi rdx rcx r8 r9))

(define (param->name p)
  (match p
    [`(,x : ,_) x]))

(define (select-instructions-atm a)
  (match a
    [(Int n) (Imm n)]
    [(Var x) (Var x)]
    [(Bool b) (Imm (if b 1 0))] ; Maps #t to 1 and #f to 0
    [(Void) (Imm 0)]
    [(GlobalValue x) (Global x)]
    [(FunRef f arity) (Global f)]))

(define (select-call-args args)
  (for/list ([arg args]
             [reg calling-convention-regs])
    (Instr 'movq (list (select-instructions-atm arg) (Reg reg)))))

(define (select-instructions-smt s)
  (match s
    [(Assign dst (Int n))
     (list (Instr 'movq (list (Imm n) dst)))]
    [(Assign dst (Var y))
     (list (Instr 'movq (list (Var y) dst)))]
    [(Assign dst (Bool b))
     (list (Instr 'movq (list (Imm (if b 1 0)) dst)))]
    [(Assign dst (Void))
     (list (Instr 'movq (list (select-instructions-atm (Void)) dst)))]
    [(Assign dst (FunRef f arity))
     (list (Instr 'leaq (list (Global f) dst)))]
    [(Call fun args)
     (append (select-call-args args)
             (list (IndirectCallq (select-instructions-atm fun) (length args))))] ; This case will get hit when we have Callq in a begin context, to be executed for effect
    [(Assign dst (Call fun args))
     (append
      (select-call-args args)
      (list (IndirectCallq (select-instructions-atm fun) (length args)))
      (if (equal? dst (Reg 'rax))
          '()
          (list (Instr 'movq (list (Reg 'rax) dst)))))]
    [(Prim 'read '()) (list (Callq 'read_int 0))]
    [(Assign dst (Prim 'read '()))
     (list (Callq 'read_int 0)
           (Instr 'movq (list (Reg 'rax) dst)))]
    [(Assign dst (Prim '- (list a)))
     (let ([arg (select-instructions-atm a)])
       (if (equal? dst arg)
           (list (Instr 'negq (list dst))) ; Not strictly necessary as patch instructions will remove the movq if dst and arg are the same anyways.
           (list (Instr 'movq (list arg dst))
                 (Instr 'negq (list dst)))))]
    [(Assign dst (Prim '+ (list a)))
     (let ([arg (select-instructions-atm a)])
       (if (equal? dst arg)
           '()
           (list (Instr 'movq (list arg dst))))) ]
    [(Assign dst (Prim '+ (list a1 a2)))
     (let ([arg1 (select-instructions-atm a1)]
           [arg2 (select-instructions-atm a2)])
       (cond
         [(equal? dst arg1) (list (Instr 'addq (list arg2 dst)))]
         [(equal? dst arg2) (list (Instr 'addq (list arg1 dst)))]
         [else (list (Instr 'movq (list arg1 dst))
                     (Instr 'addq (list arg2 dst)))]))]
    [(Assign dst (Prim '- (list a1 a2)))
     (let ([arg1 (select-instructions-atm a1)]
           [arg2 (select-instructions-atm a2)])
       (if (equal? dst arg1)
           (list (Instr 'subq (list arg2 dst)))
           (list (Instr 'movq (list arg1 dst))
                 (Instr 'subq (list arg2 dst)))))]
    [(Assign dst (Prim 'not (list a)))
     (let ([arg (select-instructions-atm a)])
       (if (equal? dst arg)
           (list (Instr 'xorq (list (Imm 1) dst)))
           (list (Instr 'movq (list arg dst))
                 (Instr 'xorq (list (Imm 1) dst)))))]
    [(Assign dst (Prim op (list a1 a2))) #:when (member op '(eq? < <= > >=))
                                         (let ([arg1 (select-instructions-atm a1)]
                                               [arg2 (select-instructions-atm a2)])
                                           (list (Instr 'cmpq (list arg2 arg1))
                                                 (Instr 'set (list (op->cc op) (ByteReg 'al)))
                                                 (Instr 'movzbq (list (ByteReg 'al) dst))))]
    [(Assign dst (GlobalValue x))
     (list (Instr 'movq (list (Global x) dst)))]
    [(Collect bytes)
     (list (Instr 'movq (list (Reg 'r15) (Reg 'rdi)))
           (Instr 'movq (list (Imm bytes) (Reg 'rsi)))
           (Instr 'movq (list (Reg 'r15) (Reg 'rcx))) ; Also set Windows x64 argument registers for native execution.
           (Instr 'movq (list (Imm bytes) (Reg 'rdx))) ; Also set Windows x64 argument registers for native execution.
           (Callq 'collect 2))]
    [(Assign dst (Prim 'vector-ref (list tup (Int n))))
     (let ([tup-arg (select-instructions-atm tup)])
       (list (Instr 'movq (list tup-arg (Reg 'r11)))
             (Instr 'movq (list (Deref 'r11 (* 8 (+ n 1))) dst))))]
    [(Prim 'vector-set! (list tup (Int n) rhs))
     (let ([tup-arg (select-instructions-atm tup)]
           [rhs-arg (select-instructions-atm rhs)])
       (list (Instr 'movq (list tup-arg (Reg 'r11)))
             (Instr 'movq (list rhs-arg (Deref 'r11 (* 8 (+ n 1)))))))]
    [(Assign dst (Prim 'vector-length (list tup)))
     (let ([tup-arg (select-instructions-atm tup)])
       (list (Instr 'movq (list tup-arg (Reg 'r11)))
             (Instr 'movq (list (Deref 'r11 0) (Reg 'rax)))
             (Instr 'sarq (list (Imm 1) (Reg 'rax)))
             (Instr 'andq (list (Imm 63) (Reg 'rax)))
             (Instr 'movq (list (Reg 'rax) dst))))]
    [(Assign dst (Allocate len types))

     ; Helper returns 1 if the type is a pointer
     (define (type->pointer-bit t)
       (match t
         [(list 'Vector _ ...) 1]
         [_ 0]))

     ; Recursively loops through the types to build the pointer mask
     (define (compute-tag element-types bit-index current-tag)
       (match element-types
         ['() current-tag]
         [(cons first-type rest-types)
          (define is-ptr (type->pointer-bit first-type))
          (define updated-tag (bitwise-ior current-tag (arithmetic-shift is-ptr bit-index)))
          (compute-tag rest-types (+ bit-index 1) updated-tag)]))

     ; Full tag
     (define tag 
       (let ()
         (define element-types 
           (match types 
             [(list 'Vector ts ...) ts])) ; Originally types is of the form (Vector Int ...), we are extracting the (Int ...) part into ts
            
         (define initial-tag (bitwise-ior 1 (arithmetic-shift len 1)))
         (compute-tag element-types 7 initial-tag)))

     (list (Instr 'movq (list (Global 'free_ptr) (Reg 'r11)))
           (Instr 'addq (list (Imm (* 8 (+ len 1))) (Global 'free_ptr)))
           (Instr 'movq (list (Imm tag) (Deref 'r11 0)))
           (Instr 'movq (list (Reg 'r11) dst)))]))

(define (select-instructions-tail t)
  (match t
    [(Goto label) (list (Jmp label))]
    [(IfStmt (Prim op (list a1 a2)) (Goto thn) (Goto els))
     (let ([arg1 (select-instructions-atm a1)]
           [arg2 (select-instructions-atm a2)])
       (list (Instr 'cmpq (list arg2 arg1))
             (JmpIf (op->cc op) thn)
             (Jmp els)))]
    [(TailCall fun args)
     (append
      (select-call-args args)
      (list (TailJmp (select-instructions-atm fun) (length args))))]
    [(Return (Int n))
     (list (Instr 'movq (list (Imm n) (Reg 'rax)))
           (Jmp 'conclusion))]
    [(Return (Var x))
     (list (Instr 'movq (list (Var x) (Reg 'rax)))
           (Jmp 'conclusion))]
    [(Return (Bool b))
     (list (Instr 'movq (list (Imm (if b 1 0)) (Reg 'rax)))
           (Jmp 'conclusion))]
    [(Return (FunRef f arity))
     (append
      (select-instructions-smt (Assign (Reg 'rax) (FunRef f arity)))
      (list (Jmp 'conclusion)))]
    [(Return (Prim op es))
     (append
      (select-prim-to-rax op es)
      (list (Jmp 'conclusion)))]
    [(Seq s rest)
     (append (select-instructions-smt s)
             (select-instructions-tail rest))]
    
    [(Return (Allocate len types))
     (append (select-instructions-smt (Assign (Reg 'rax) (Allocate len types)))
             (list (Jmp 'conclusion)))]
    [(Return (GlobalValue x))
     (list (Instr 'movq (list (Global x) (Reg 'rax)))
           (Jmp 'conclusion))]
    [(Return (Void))
     (list (Instr 'movq (list (Imm 0) (Reg 'rax)))
           (Jmp 'conclusion))]))

(define (select-prim-to-rax op es)
  (match op
    ['read
     (list (Callq 'read_int 0))]

    ['-
     (match es
       [(list a)
        (let ([arg (select-instructions-atm a)])
          (list
           (Instr 'movq (list arg (Reg 'rax)))
           (Instr 'negq (list (Reg 'rax)))))]
       [(list a1 a2)
        (let ([arg1 (select-instructions-atm a1)]
              [arg2 (select-instructions-atm a2)])
          (list
           (Instr 'movq (list arg1 (Reg 'rax)))
           (Instr 'subq (list arg2 (Reg 'rax)))))])]

    ['+
     (match es
       [(list a)
        (list (Instr 'movq (list (select-instructions-atm a) (Reg 'rax))))]
       [(list a1 a2)
        (let ([arg1 (select-instructions-atm a1)]
              [arg2 (select-instructions-atm a2)])
          (list
           (Instr 'movq (list arg1 (Reg 'rax)))
           (Instr 'addq (list arg2 (Reg 'rax)))))] )]
    ['not
     (let ([arg (select-instructions-atm (first es))])
       (list (Instr 'movq (list arg (Reg 'rax)))
             (Instr 'xorq (list (Imm 1) (Reg 'rax)))))]
    [op #:when (member op '(eq? < <= > >=))
        (let ([arg1 (select-instructions-atm (first es))]
              [arg2 (select-instructions-atm (second es))])
          (list (Instr 'cmpq (list arg2 arg1))
                (Instr 'set (list (op->cc op) (ByteReg 'al)))
                (Instr 'movzbq (list (ByteReg 'al) (Reg 'rax)))))]

    ['vector-ref
     (let ([tup-arg (select-instructions-atm (first es))]
           [n (match (second es) [(Int n) n])])
       (list (Instr 'movq (list tup-arg (Reg 'r11)))
             (Instr 'movq (list (Deref 'r11 (* 8 (+ n 1))) (Reg 'rax)))))]

    ['vector-length ; The length is stored in bits 1 through 6 of the 64-bit tag.
     (let ([tup-arg (select-instructions-atm (first es))])
       (list (Instr 'movq (list tup-arg (Reg 'r11))) 
             (Instr 'movq (list (Deref 'r11 0) (Reg 'rax))) ; Read the tag (offset 0) into %rax
             (Instr 'sarq (list (Imm 1) (Reg 'rax))) ; Shift right 1 bit to drop the forwarding bit
             (Instr 'andq (list (Imm 63) (Reg 'rax)))))])) ; Bitwise AND with 63 (binary ...000111111) to extract the 6 length bits

(define (select-instructions-def d)
  (match d
    [(Def f params rty info blocks)
     (define start-label (symbol-append f '_start))
     (define arg-moves
       (for/list ([param params]
                  [reg calling-convention-regs])
         (Instr 'movq (list (Reg reg) (Var (param->name param))))))
     (define selected-blocks
       (for/list ([b blocks])
         (match b
           [(cons label tail)
            (cons label (Block '() (select-instructions-tail tail)))])))
     (define selected-blocks-with-params
       (for/list ([b selected-blocks])
         (match b
           [(cons label (Block binfo instrs))
            (if (eq? label start-label)
                (cons label (Block binfo (append arg-moves instrs)))
                b)])))
     (Def f
          '()
          rty
          (dict-set info 'num-params (length params))
          selected-blocks-with-params)]))

; select-instructions : Cfun -> x86fun
(define (select-instructions p)
  (match p
    [(ProgramDefs info ds)
     (X86ProgramDefs info
                     (for/list ([d ds])
                       (select-instructions-def d)))]
    [else (error "select-instructions unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Uncover live pass
; This pass performs liveness analysis to determine the live variables at any point in the program

(define (byte->reg b)
  (match b
    [(or 'ah 'al) 'rax]
    [(or 'bh 'bl) 'rbx]
    [(or 'ch 'cl) 'rcx]
    [(or 'dh 'dl) 'rdx]))

(define (arg-locs a)
  (match a
    [(Imm _) (set)]
    [(Var x) (set x)]
    [(Reg r) (set r)]
    [(ByteReg r) (set (byte->reg r))]
    [_ (set)]))

; Registers used to pass arguments according to the x86-64 calling convention
; arity indicates the number of arguments being passed
; By convention, if arity is n, the first n registers in arg-regs are used
(define arg-regs calling-convention-regs)

(define (arity->arg-reg-set arity)
  (list->set (take arg-regs (min arity (length arg-regs)))))

(define (reads instr)
  (match instr
    [(Instr 'movq (list s d)) (arg-locs s)]
    [(Instr 'leaq (list s d)) (arg-locs s)]
    [(Instr 'addq (list s d)) (set-union (arg-locs s) (arg-locs d))]
    [(Instr 'subq (list s d)) (set-union (arg-locs s) (arg-locs d))]
    [(Instr 'xorq (list s d)) (set-union (arg-locs s) (arg-locs d))]
    [(Instr 'negq (list d)) (arg-locs d)]
    [(Instr 'pushq (list a)) (set-union (arg-locs a) (set 'rsp))]
    [(Instr 'popq (list a)) (set 'rsp)]
    [(Callq _ arity) (arity->arg-reg-set arity)]
    [(IndirectCallq target arity)
     (set-union (arity->arg-reg-set arity)
                (arg-locs target))]
    [(TailJmp target arity)
     (set-union (arity->arg-reg-set arity)
                (arg-locs target))]
    [(Jmp _) (set)]
    [(Retq) (set 'rax 'rsp)]
    [(Instr 'cmpq (list a1 a2)) (set-union (arg-locs a1) (arg-locs a2))]
    [(Instr 'movzbq (list s d)) (arg-locs s)]
    [(Instr 'set (list cc d)) (set)]
    [(JmpIf _ _) (set)]
    [_ (set)]))

; callq is asssume to overwrite all of these registers
(define caller-saved (list 'rax 'rcx 'rdx 'rsi 'rdi 'r8 'r9 'r10 'r11))
(define caller-saved-set (list->set caller-saved))

(define (writes instr)
  (match instr
    [(Instr 'movq (list _ d)) (arg-locs d)]
    [(Instr 'leaq (list _ d)) (arg-locs d)]
    [(Instr 'addq (list _ d)) (arg-locs d)]
    [(Instr 'subq (list _ d)) (arg-locs d)]
    [(Instr 'xorq (list _ d)) (arg-locs d)]
    [(Instr 'negq (list d)) (arg-locs d)]
    [(Instr 'pushq (list _)) (set 'rsp)]
    [(Instr 'popq (list d)) (set-union (arg-locs d) (set 'rsp))]
    [(Callq _ _) caller-saved-set]
    [(IndirectCallq _ _) caller-saved-set]
    [(Jmp _) (set)]
    [(Retq) (set 'rsp)]
    [(Instr 'cmpq (list a1 a2)) (set)]
    [(Instr 'movzbq (list s d)) (arg-locs d)]
    [(Instr 'set (list cc d)) (arg-locs d)]
    [(JmpIf _ _) (set)]
    [_ (set)]))

(define (transfer-instr instr live-after)
  (set-union (set-subtract live-after (writes instr)) (reads instr)))

; Returns a list of live-after sets in the same order as the instructions
(define (uncover-live-instrs instrs live-at-exit)
  (define (helper instrs-rev live-after acc)
    (match instrs-rev
      ['() acc]
      [(cons instr rest)
       (define live-before (transfer-instr instr live-after))
       (helper rest live-before (cons live-after acc))]))
  (helper (reverse instrs) live-at-exit '()))

; Algorithm for dataflow analysis by keeping track of worklist
(define (analyze_dataflow G transfer bottom join)

  ; in-neighbors returns only successors, so we need to store the transpose
  (define G-transpose (transpose G))
  
  (define mapping (make-hash))
  (for ([v (in-vertices G)])
    (hash-set! mapping v bottom))

  (define (process-worklist worklist)
    (match worklist
      ['() mapping] ; Reached a fixed point
      [(cons v rest-wl)
       
       ; Update the live-before of current block
       ; To update the live-before set, get the live-after set by taking the union from CFG
       (define joined-live-afters (for/fold ([acc bottom])
                                            ([n (in-neighbors G v)]) ; vertices v is pointing TO
                                    (join acc (hash-ref mapping n bottom))))

       ; Now update the live-before mapping using the transfer function
       (define new-mapping (transfer v joined-live-afters))

       ; If mapping changed, add its predecessors into the worklist
       (define old-mapping (hash-ref mapping v bottom))
       (if (equal? old-mapping new-mapping)
           (process-worklist rest-wl)
           (begin
             (hash-set! mapping v new-mapping)
             (process-worklist (append rest-wl (for/list ([n (in-neighbors G-transpose v)] #:when (not (member n rest-wl))) ; vertices pointing TO v
                                                 n)))))]))
  (process-worklist (get-vertices G)))
  

; uncover-live : x86int -> x86int
; Performs liveness analysis and stores live-after sets in block info
(define (uncover-live-blocks blocks)
  (define cfg (directed-graph '()))
  (for ([b blocks]) (add-vertex! cfg (car b))) ; Add all the labels as nodes

  (for ([b blocks]) ; Add edges between Jmps of parent blocks to child blocks
    (match b
      [(cons u (Block _ instrs))
       (for ([instr instrs])
         (match instr
           [(Jmp target) (unless (has-edge? cfg u target) (add-directed-edge! cfg u target))]
           [(JmpIf _ target) (unless (has-edge? cfg u target) (add-directed-edge! cfg u target))]
           [_ (void)]))]))

  (unless (has-vertex? cfg 'conclusion)
    (add-vertex! cfg 'conclusion))

  ; The block-level transfer function
  (define (transfer label live-after)
    (if (eq? label 'conclusion)
        (set 'rax 'rsp) ; Base case: only rax and rsp are live at the very end
        (match (dict-ref blocks label #f)
          [#f (set)]
          [(Block binfo instrs)
           (define live-afters (uncover-live-instrs instrs live-after))
           (if (null? instrs)
               live-after
               (transfer-instr (first instrs) (first live-afters)))])))

  ; Pass the transpose of the CFG, hanled appropriately in the function
  (define mapping (analyze_dataflow cfg transfer (set) set-union))

  ; Reconstruct the blocks with their final, converged liveness sets
  (for/list ([b blocks])
    (define label (car b))
    (define block (cdr b))
    (define binfo (match block [(Block info _) info]))
    (define binstrs (match block [(Block _ instrs) instrs]))

    ; The true live-after of a block is the union of the live-before of its successors
    (define live-after
      (for/fold ([acc (set)])
                ([succ (in-neighbors cfg label)])
        (set-union acc (hash-ref mapping succ (set)))))

    (define live-afters (uncover-live-instrs binstrs live-after))
    (cons label (Block (dict-set binfo 'lives live-afters) binstrs))))

; uncover-live : x86int/x86defs -> x86int/x86defs
; Performs liveness analysis and stores live-after sets in block info
(define (uncover-live p)
  (match p
    [(X86ProgramDefs info ds)
     (X86ProgramDefs info
                     (for/list ([d ds])
                       (match d
                         [(Def f params rty dinfo blocks)
                          (Def f params rty dinfo (uncover-live-blocks blocks))]
                         [other (error "uncover-live unhandled definition" other)])))]
    [else (error "uncover-live unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Build Interference pass
; This pass constructs the interference graph based on the live-after sets computed in the previous pass. Two variables interfere if they are live at the same time, meaning they cannot be allocated to the same register.

(define (add-interfere! g u v)
  (unless (or (equal? u v) (has-edge? g u v))
    (add-edge! g u v)))

(define callee-saved '(rbx r12 r13 r14))
(define callee-saved-set (list->set callee-saved))

(define all-machine-regs '(rax rsp rbp rcx rdx rsi rdi r8 r9 r10 r11 r12 r13 r14 r15))

(define (is-tuple-type? t)
  (match t
    [(list 'Vector _ ...) #t]
    [_ #f]))

(define (call-like-instr? i)
  (match i
    [(or (Callq _ _) (IndirectCallq _ _) (TailJmp _ _)) #t]
    [_ #f]))

(define (build-interference-graph info blocks)
  (define g (undirected-graph '()))
  (define locals-types (dict-ref info 'locals-types '()))

  (for ([r all-machine-regs])
    (add-vertex! g r))
  (for ([v (dict-keys locals-types)])
    (add-vertex! g v))

  (for ([b blocks])
    (match b
      [(cons _ (Block binfo instrs))
       (define lives (dict-ref binfo 'lives))
       (for ([i instrs]
             [live-after lives])
         (match i
           [(or (Instr 'movq (list s d)) (Instr 'movzbq (list s d)))
            (define d-locs (arg-locs d))
            (define s-locs (arg-locs s))
            (unless (set-empty? d-locs)
              (define d-loc (set-first d-locs))
              (for ([v (set->list live-after)])
                (unless (and (not (set-empty? s-locs)) (equal? (set-first s-locs) v))
                  (add-interfere! g d-loc v))))]
           [(? call-like-instr?)
            (for ([v (set->list live-after)])
              (for ([r caller-saved])
                (add-interfere! g v r))

              ; Tuple values live across any call (runtime or user-defined) must avoid
              ; caller-saved and callee-saved homes so they are forced to spill.
              (define v-type (dict-ref locals-types v #f))
              (when (is-tuple-type? v-type)
                (for ([r callee-saved])
                  (add-interfere! g v r))))]
           [_
            (for ([d (set->list (writes i))])
              (for ([v (set->list live-after)])
                (add-interfere! g d v)))]))]))
  g)

(define (build_interference p)
  (match p
    [(X86ProgramDefs info ds)
     (X86ProgramDefs info
                     (for/list ([d ds])
                       (match d
                         [(Def f params rty dinfo blocks)
                          (define g (build-interference-graph dinfo blocks))
                          (Def f params rty (dict-set dinfo 'conflicts g) blocks)]
                         [other (error "build_interference unhandled definition" other)])))]
    [else (error "build_interference unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Allocate registers pass
; This pass uses the DSATUR graph coloring algorithm to assign registers to variables based on the interference graph. If there are not enough registers, some variables will be spilled to the stack. Tuple types are forced to spill and are ONLY found on the root stack

(require "priority_queue.rkt")

(define alloc-regs '(rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14))

(define fixed-reg-colors
  (hash
   'rax -1
   'rsp -2
   'rbp -3
   'r11 -4
   'r15 -5
   ; Allocable registers have fixed colors 
   'rcx 0
   'rdx 1
   'rsi 2
   'rdi 3
   'r8  4
   'r9  5
   'r10 6
   'rbx 7
   'r12 8
   'r13 9
   'r14 10))

(define (color->loc c num-callee)
  (cond
    [(< c 0)
     (Reg (case c
            [(-1) 'rax]
            [(-2) 'rsp]
            [(-3) 'rbp]
            [(-4) 'r11]
            [(-5) 'r15]))]
    [(< c (length alloc-regs))
     (Reg (list-ref alloc-regs c))]
    [else
     (Deref 'rbp (* -8 (+ 1 num-callee (- c (length alloc-regs)))))]))

; PQ item is of type - (cons vertex saturation-set)
; read as 'a has lower or equal priority as b if set-count of a is larger or equal as b'
; since it is a min-heap, it will pop low priority elements first
(define (vertex<=? a b)
  (>= (set-count (cdr a)) (set-count (cdr b))))

(define (color-graph g vars)

  (define color (make-hash))  ; v -> color
  (define sat (make-hash))    ; v -> saturation set
  (define handle (make-hash)) ; v -> pq handle

  (for ([(r c) (in-hash fixed-reg-colors)])
    (hash-set! color r c))

  (for ([v vars])
    (hash-set! sat v
               (for/set ([n (in-neighbors g v)] #:when (hash-has-key? fixed-reg-colors n))
                 (hash-ref fixed-reg-colors n))))

  (define pq (make-pqueue vertex<=?))

  (for ([v vars])
    (define h (pqueue-push! pq (cons v (hash-ref sat v))))
    (hash-set! handle v h))

  (define (choose-color sat-set)
    (define (loop c)
      (if (set-member? sat-set c)
          (loop (add1 c))
          c))
    (loop 0))

  ; DSATUR loop
  (define (process-queue)
    (when (positive? (pqueue-count pq))
      (define item (pqueue-pop! pq))
      (define u (car item))
      (define u-sat (cdr item))

      (define c (choose-color u-sat))
      (hash-set! color u c)
      (hash-remove! sat u)

      (for ([v (in-neighbors g u)] #:when (hash-has-key? sat v))
        (define old (hash-ref sat v))
        (define h (hash-ref handle v))
        (unless (set-member? old c)
          (hash-set! sat v (set-add old c))
          (set-node-key! h (cons v (hash-ref sat v)))
          (pqueue-decrease-key! pq h))) ; Adding elements to the sat-set decreases priority and we need to percolate up again
      (process-queue)))

  (process-queue)
  color)

(define (allocate-registers-body info blocks)
  (let* ([conflicts (dict-ref info 'conflicts)]
         [locals-types (dict-ref info 'locals-types '())]
         [locals (dict-keys locals-types)]
         [coloring (color-graph conflicts locals)]
         [used-callee (for/set ([(u c) (in-hash coloring)]
                                #:when (and (not (hash-has-key? fixed-reg-colors u))
                                            (>= c 0)
                                            (< c (length alloc-regs))))
                        (let ([reg-sym (match (color->loc c 0)
                                         [(Reg r) r])])
                          (if (set-member? callee-saved-set reg-sym)
                              reg-sym
                              #f)))]
         [used-callee (set-remove used-callee #f)]
         [num-callee (set-count used-callee)]

         [var->loc (make-hash)]
         [root-spill-count 0]
         [regular-spill-count 0])

    ; Assign physical locations based on color AND type
    (for ([(v c) (in-hash coloring)])
      (cond
        ; Fixed registers
        [(hash-has-key? fixed-reg-colors v)
         (hash-set! var->loc v (color->loc (hash-ref fixed-reg-colors v) 0))]
        ; Allocatable registers
        [(< c (length alloc-regs))
         (hash-set! var->loc v (color->loc c 0))]
        ; Spills
        [else
         (define t (dict-ref locals-types v 'Any))
         (if (is-tuple-type? t)
             ; Route to Root Stack (%r15)
             (begin
               (set! root-spill-count (add1 root-spill-count))
               (hash-set! var->loc v (Deref 'r15 (* -8 root-spill-count))))
             ; Route to Regular Stack (%rbp)
             (begin
               (set! regular-spill-count (add1 regular-spill-count))
               (hash-set! var->loc v (Deref 'rbp (* -8 (+ num-callee regular-spill-count))))))]))

    ; Update info dict
    (define stack-space (* 8 regular-spill-count))
    (define new-info (dict-set* info
                                'stack-space stack-space
                                'used-callee used-callee
                                'num-root-spills root-spill-count
                                'colors coloring))

    (define (assign-arg a)
      (match a
        [(Var x) (hash-ref var->loc x)]
        [_ a]))

    (define (assign-instr i)
      (match i
        [(Instr op args) (Instr op (map assign-arg args))]
        [(IndirectCallq target arity) (IndirectCallq (assign-arg target) arity)]
        [(TailJmp target arity) (TailJmp (assign-arg target) arity)]
        [_ i]))

    (values new-info
            (for/list ([b blocks])
              (match b
                [(cons label (Block b-info instrs))
                 (cons label (Block b-info (map assign-instr instrs)))])))))

(define (allocate-registers p)
  (match p
    [(X86ProgramDefs info ds)
     (X86ProgramDefs info
                     (for/list ([d ds])
                       (match d
                         [(Def f params rty dinfo blocks)
                          (let-values ([(dinfo^ blocks^) (allocate-registers-body dinfo blocks)])
                            (Def f params rty dinfo^ blocks^))]
                         [other (error "allocate-registers unhandled definition" other)])))]
    [else (error "allocate-registers unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Patch Instructions pass
; Fixes invalid and useless instructions

(define (mem? a)
  (match a
    [(Deref _ _) #t]
    [(Global _) #t]
    [_ #f]))

(define (imm? a)
  (match a
    [(Imm _) #t]
    [_ #f]))

(define (patch-instr i)
  (match i
    [(Instr 'movq (list src dst))
     (cond
       [(equal? src dst) '()]  ; Delete trivial move - can get generated when using allocate registers method
       [(and (mem? src) (mem? dst))
        (list
         (Instr 'movq (list src (Reg 'rax)))
         (Instr 'movq (list (Reg 'rax) dst)))]
       [else (list i)])]
    [(Instr 'leaq (list src dst))
     (cond
       ; leaq destination must be a register.
       [(mem? dst)
        (list
         (Instr 'leaq (list src (Reg 'rax)))
         (Instr 'movq (list (Reg 'rax) dst)))]
       [else (list i)])]
    [(Instr 'movzbq (list src dst))
     (cond
       [(mem? dst)  ; second arg of movzbq must be a register
        (list
         (Instr 'movzbq (list src (Reg 'rax)))
         (Instr 'movq (list (Reg 'rax) dst)))]
       [else (list i)])]
    [(Instr 'cmpq (list src dst))
     (cond
       [(imm? dst)  ; second arg must not be an immediate
        (list
         (Instr 'movq (list dst (Reg 'rax)))
         (Instr 'cmpq (list src (Reg 'rax))))]
       [(and (mem? src) (mem? dst))  ; at most one memory ref
        (list
         (Instr 'movq (list src (Reg 'rax)))
         (Instr 'cmpq (list (Reg 'rax) dst)))]
       [else (list i)])]
    [(Instr op (list src dst))
     (cond
       [(and (mem? src) (mem? dst))
        (list
         (Instr 'movq (list src (Reg 'rax)))
         (Instr op (list (Reg 'rax) dst)))]
       [else (list i)])]
    [(TailJmp (Reg 'rax) arity)
     (list i)]
    [(TailJmp target arity)
     (define move-to-rax
       (match target
         [(Global _) (Instr 'leaq (list target (Reg 'rax)))]
         [_ (Instr 'movq (list target (Reg 'rax)))]))
     (list move-to-rax
           (TailJmp (Reg 'rax) arity))]
    [_ (list i)]))  

(define (patch-block b)
  (match b
    [(Block info instrs)
     (Block info (apply append (map patch-instr instrs)))]))

;; patch-instructions : x86defs -> x86defs
(define (patch-instructions-def d)
  (match d
    [(Def f params rty info blocks)
     (Def f
          params
          rty
          info
          (for/list ([b blocks])
            (match b
              [(cons label block)
               (cons label (patch-block block))])))]
    [other (error "patch-instructions-def unhandled definition" other)]))

(define (patch-instructions p)
  (match p
    [(X86ProgramDefs info ds)
     (X86ProgramDefs info
                     (for/list ([d ds])
                       (patch-instructions-def d)))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Prelude and Conclusion Pass
; Converts x86Defcallq* to x86callq* by generating a prelude and conclusion
; for each function, translating TailJmp to an epilogue + IndirectJmp, and
; flattening all function blocks into a single X86Program.

(define (align-to-16 n)
  (if (zero? (modulo n 16)) n (+ n 8)))

(define (function-frame-layout info)
  (define stack-space (dict-ref info 'stack-space 0))
  (define used-callee (dict-ref info 'used-callee (set)))
  (define callee-lst (sort (set->list used-callee) symbol<?))
  (define callee-space (* 8 (length callee-lst)))
  ; Reserve 32-byte shadow space for calls on Windows x64.
  (define shadow-space (if (equal? (system-type 'os) 'windows) 32 0))
  (define total-needed (+ stack-space callee-space shadow-space))
  (define adjust-amount (- (align-to-16 total-needed) callee-space))
  (define num-root-spills (dict-ref info 'num-root-spills 0))
  (define root-space (* 8 num-root-spills))
  (values callee-lst adjust-amount num-root-spills root-space))

(define (epilogue-core callee-lst adjust-amount root-space)
  (append
   (if (zero? adjust-amount)
       '()
       (list (Instr 'addq (list (Imm adjust-amount) (Reg 'rsp)))))
   (for/list ([r (reverse callee-lst)])
     (Instr 'popq (list (Reg r))))
   (if (zero? root-space)
       '()
       (list (Instr 'subq (list (Imm root-space) (Reg 'r15)))))
   (list (Instr 'popq (list (Reg 'rbp))))))

(define (prologue f start-label callee-lst adjust-amount num-root-spills root-space)
  (append
   (list (Instr 'pushq (list (Reg 'rbp)))
         (Instr 'movq (list (Reg 'rsp) (Reg 'rbp))))
   (for/list ([r callee-lst])
     (Instr 'pushq (list (Reg r))))
   (if (zero? adjust-amount)
       '()
       (list (Instr 'subq (list (Imm adjust-amount) (Reg 'rsp)))))
   (if (eq? f 'main)
       (list (Instr 'movq (list (Imm 65536) (Reg 'rdi)))
             (Instr 'movq (list (Imm 65536) (Reg 'rsi)))
             (Instr 'movq (list (Imm 65536) (Reg 'rcx))) ; Also set Windows x64 argument registers.
             (Instr 'movq (list (Imm 65536) (Reg 'rdx))) ; Also set Windows x64 argument registers.
             (Callq 'initialize 2)
             (Instr 'movq (list (Global 'rootstack_begin) (Reg 'r15))))
       '())
   (if (zero? root-space)
       '()
       (list (Instr 'addq (list (Imm root-space) (Reg 'r15)))))
   ; r15 points one slot past the frame, so initialize at negative offsets.
   (for/list ([i (in-range num-root-spills)])
     (Instr 'movq (list (Imm 0) (Deref 'r15 (* -8 (add1 i))))))
   (list (Jmp start-label))))

(define (rewrite-function-block b conclusion-label epi-core)
  (match b
    [(cons label (Block binfo instrs))
     (define instrs^
       (apply append
              (for/list ([i instrs])
                (match i
                  [(Jmp 'conclusion) (list (Jmp conclusion-label))]
                  [(TailJmp target arity)
                   (append epi-core
                           (list (IndirectJmp target)))]
                  [other (list other)]))))
     (cons label (Block binfo instrs^))]))

(define (prelude-and-conclusion-def d)
  (match d
    [(Def f params rty info blocks)
     (define start-label (symbol-append f '_start))
     (define conclusion-label (symbol-append f '_conclusion))
     (define-values (callee-lst adjust-amount num-root-spills root-space)
       (function-frame-layout info))
     (define epi-core (epilogue-core callee-lst adjust-amount root-space))
     (define patched-blocks
       (for/list ([b blocks])
         (rewrite-function-block b conclusion-label epi-core)))
     (append
      (list (cons f
                  (Block '()
                         (prologue f start-label callee-lst adjust-amount num-root-spills root-space))))
      patched-blocks
      (list (cons conclusion-label
                  (Block '() (append epi-core (list (Retq)))))))]
    [other (error "prelude-and-conclusion-def unhandled definition" other)]))

; prelude-and-conclusion : x86defs -> x86
(define (prelude-and-conclusion p)
  (match p
    [(X86ProgramDefs info ds)
     (X86Program info
                 (apply append
                        (for/list ([d ds])
                          (prelude-and-conclusion-def d))))]
    [else (error "prelude-and-conclusion unhandled case" p)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Define the compiler passes to be used by interp-tests and the grader
;; Note that your compiler file (the file that defines the passes)
;; must be named "compiler.rkt"
(define (interp-Lfun-prime/defs-exp p)
  (match p
    [(ProgramDefsExp info ds body)
     (define main-def (Def 'main '() 'Integer '() body))
     (interp-Lfun-prime (ProgramDefs info (append ds (list main-def))))]
    [else (interp-Lfun-prime p)]))

(define compiler-passes
  `(
    ;; Uncomment the following passes as you finish them.
    ("shrink" ,shrink ,interp-Lfun ,type-check-Lfun)
    ("uniquify" ,uniquify ,interp-Lfun ,type-check-Lfun)
    ("reveal functions" ,reveal-functions ,interp-Lfun-prime/defs-exp ,type-check-Lfun-has-type)
    ("limit functions" ,limit-functions ,interp-Lfun-prime/defs-exp ,type-check-Lfun-has-type)
    ("expose allocation" ,expose_allocation ,interp-Lfun-prime/defs-exp ,type-check-Lfun-has-type)
    ("uncover get!" ,uncover-get! ,interp-Lfun-prime/defs-exp ,type-check-Lfun-has-type)
    ("remove complex opera*" ,remove-complex-opera* ,interp-Lfun-prime/defs-exp ,type-check-Lfun-has-type)
    ("explicate control" ,explicate-control ,interp-Cfun ,type-check-Cfun)
    ("instruction selection" ,select-instructions ,interp-pseudo-x86-3)
    ("uncover live" ,uncover-live ,interp-pseudo-x86-3)
    ("build interference" ,build_interference ,interp-pseudo-x86-3)
    ("allocate registers" ,allocate-registers ,interp-x86-3)
    ("patch instructions" ,patch-instructions ,interp-x86-3)
    ("prelude-and-conclusion" ,prelude-and-conclusion #f)
    ))