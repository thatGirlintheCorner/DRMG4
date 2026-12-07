#lang typed/racket

(require typed/rackunit)

;; Finished full implementation of DRMG 7 including type-check and parse-type functions.

;; ‹expr› ::= ‹num›
;;         |  ‹id›
;;         |  ‹string›
;;         |  { if ‹expr› ‹expr› ‹expr› }
;;         |  { local [‹id›:‹ty›=‹expr›]* in ‹expr› }
;;         |  { rocal [‹id›:‹ty›=‹expr›] in ‹expr› }
;;         |  { % [‹id›:‹ty›]* -> ‹expr› }
;;         |  { begin ‹expr› ‹expr›* }
;;         |  { make-array ‹expr› ‹expr› }
;;         |  { aref ‹expr› ‹expr› }
;;         |  { aset! ‹expr› ‹expr› ‹expr› }
;;         |  { ‹expr› ‹expr›* }

;; ‹ty› ::= Real
;;       |  Bool
;;       |  Str
;;       |  Null
;;       |  { Arr ‹ty› }
;;       |  { ‹ty›* -> ‹ty› }

;; keywords cannot be if, local, rocal, =, %, :, ->, in, begin

;; Data Definitions

;; define types
(define-type Ty (U NumT BoolT StrT NullT ArrT FunT))
(struct NumT () #:transparent)
(struct BoolT () #:transparent)
(struct StrT () #:transparent)
(struct NullT () #:transparent)
(struct ArrT ([a-ty : Ty]) #:transparent)
(struct FunT ([p-tys : (Listof Ty)] [ret-ty : Ty]) #:transparent)

;; define type environment
(define-type TEnv (Listof TBinding))
(struct TBinding ([s : Symbol] [t : Ty]) #:transparent)

;; define environment
(struct Binding ([name : Symbol] [loc : Natural]))
(define-type Env (Listof Binding))

;; define expressions
(define-type ExprC (U NumC IdC StrC IfC LamC AppC RocalC BeginC MakeArrC AsetC ArefC))

;; ExprC structs
(struct NumC ([n : Real]) #:transparent)
(struct IdC ([i : Symbol]) #:transparent)
(struct StrC ([s : String]) #:transparent)
(struct IfC ([cond : ExprC] [t : ExprC] [f : ExprC]) #:transparent)
(struct LamC ([args : (Listof IdC)] [a-tys : (Listof Ty)] [body : ExprC]) #:transparent)
(struct AppC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
(struct RocalC ([func : IdC] [f-ty : Ty] [body : ExprC] [in : ExprC]) #:transparent)
(struct BeginC ([exprs : (Listof ExprC)]) #:transparent)
(struct MakeArrC ([len : ExprC] [init-val : ExprC]) #:transparent)
(struct AsetC ([arr : ExprC] [idx : ExprC] [new-val : ExprC]) #:transparent)
(struct ArefC ([arr : ExprC] [idx : ExprC]) #:transparent)

;; define values
(define-type Value (U NumV BoolV StrV CloV PrimV ArrayV NullV))

;; Value structs
(struct NumV ([n : Real]) #:transparent)
(struct BoolV ([b : Boolean]) #:transparent)
(struct StrV ([s : String]) #:transparent)
(struct CloV ([args : (Listof Symbol)] [body : ExprC] [env : Env]) #:transparent)
(struct PrimV ([op : Symbol] ) #:transparent)
(struct ArrayV ([start : Natural] [len : Natural]) #:transparent)
(struct NullV () #:transparent)

;; Functions

;; make-store
;; creates the store with all primitives and standard values preloaded
(define (make-store [sz : Natural]) : (Vectorof Value)
  (if (< sz 12)
      (error "DRMG: store size is too small")
      (let ([store : (Vectorof Value)
                   (make-vector sz (ann (NullV) Value))])
        (vector-set! store 0 (NumV 12))
        (vector-set! store 1 (BoolV #t))
        (vector-set! store 2 (BoolV #f))
        (vector-set! store 3 (PrimV '+))
        (vector-set! store 4 (PrimV '-))
        (vector-set! store 5 (PrimV '*))
        (vector-set! store 6 (PrimV '/))
        (vector-set! store 7 (PrimV '<=))
        (vector-set! store 8 (PrimV 'substring))
        (vector-set! store 9 (PrimV 'strlen))
        (vector-set! store 10 (PrimV 'num-eq?))
        (vector-set! store 11 (PrimV 'str-eq?))
        store)))

;; top environment
;; creates an environment with primitives and standard values linked to proper locations in the store
(define top-env (list
                 (Binding 'true 1)
                 (Binding 'false 2)
                 (Binding '+ 3)
                 (Binding '- 4)
                 (Binding '* 5)
                 (Binding '/ 6)
                 (Binding '<= 7)
                 (Binding 'substring 8)
                 (Binding 'strlen 9)
                 (Binding 'num-eq? 10)
                 (Binding 'str-eq? 11)))

;; top-tenv
;; creates a type environment with primitives and standard types
(define top-tenv (list
                  (TBinding 'true (BoolT))
                  (TBinding 'false (BoolT))
                  (TBinding '+ (FunT (list (NumT) (NumT)) (NumT)))
                  (TBinding '- (FunT (list (NumT) (NumT)) (NumT)))
                  (TBinding '* (FunT (list (NumT) (NumT)) (NumT)))
                  (TBinding '/ (FunT (list (NumT) (NumT)) (NumT)))
                  (TBinding '<= (FunT (list (NumT) (NumT)) (BoolT)))
                  (TBinding 'substring (FunT (list (StrT) (NumT) (NumT)) (StrT)))
                  (TBinding 'strlen (FunT (list (StrT)) (NumT)))
                  (TBinding 'num-eq? (FunT (list (NumT) (NumT)) (BoolT)))
                  (TBinding 'str-eq? (FunT (list (StrT) (StrT)) (BoolT)))))

;; set-next
;; stores a provided value at the next available position in the store
(define (set-next [store : (Vectorof Value)] [val : Value]) : Void
  ;;if there is no more room in the snack error
  (if (> (+ (NumV-n (cast (vector-ref store 0) NumV)) 1) (vector-length store)) (error "DRMG: Store ran out of space")
      ;; set the thing at the empty space to be the value we want it to be
      (begin  (vector-set! (cast store (Vectorof Any)) (cast (NumV-n (cast (vector-ref store 0) NumV)) Integer) val)
              ;; increment the first value
              (vector-set! store 0 (NumV (+ (NumV-n (cast (vector-ref store 0) NumV)) 1))))))

;; get-next
;; returns the index of the next available spot in the store 
(define (get-next [store : (Vectorof Value)]) : Natural
  (cast (NumV-n (cast (vector-ref store 0) NumV)) Natural))

;; check-id
;; check for the validity of ids
(define (check-id [id : Symbol]) : Boolean
  (cond
    [(equal? id 'if) #f]
    [(equal? id '=) #f]
    [(equal? id 'local) #f]
    [(equal? id '%) #f]
    [(equal? id '->) #f]
    [(equal? id 'in) #f]
    [(equal? id 'rocal) #f]
    [(equal? id 'begin) #f]
    [(equal? id ':) #f]
    [else #t]))

;; serialize
;; takes in a value from DRMG and returns a string
(define (serialize [val : Value]) : String
  (match val
    [(NumV n) (format "~v" n)]
    [(BoolV b) (if b "true" "false")]
    [(StrV s) (format "~v" s)]
    [(CloV _ _ _) "#<procedure>"]
    [(PrimV _) "#<primop>"]
    [(ArrayV _ _) "#<array>"]
    [(NullV) "#<null>"]))

;; lookup
;; look up Binding in current environment
(define (lookup [for : Symbol] [env : Env]) : Integer
  (match env
    ['() (error 'lookup "DRMG: ~e not found" for)]
    [(cons (Binding name loc) r)
     (if (check-id name) (cond
                           [(symbol=? for name) loc]
                           [else (lookup for r)])
         (error 'lookup "DRMG: ~e is not a valid name" for))]))

;; lookup-ty
;; look up Binding in current environment
(define (lookup-ty [for : Symbol] [env : TEnv]) : Ty
  (match env
    ['() (error 'lookup-ty "DRMG: ~e not found" for)]
    [(cons (TBinding name ty) r)
     (if (check-id name) (cond
                           [(symbol=? for name) ty]
                           [else (lookup-ty for r)])
         (error 'lookup "DRMG: ~e is not a valid name" for))]))

;; extend-env
;; extend current environment to include interpretations of arguments
(define (extend-env [a-names : (Listof Symbol)]
                    [args : (Listof Value)] [clo-env : Env] [store : (Vectorof Value)]) : Env
  (match* (a-names args)
    [('() '()) clo-env]
    [('() l)
     (define vals : (Listof String)
       (for/list ([i l])
         (serialize i)))
     (error 'extend-env "DRMG: ~e must have associated names" vals)]
    [(l '())
     (error 'extend-env "DRMG: ~e must have associated values" l)]
    [((cons f-names r-names) (cons f-args r-args))
     (begin
       ;; save location
       (define f-args-loc (get-next store))
       ;; store arg value at loc
       (set-next store f-args)
       (cons (Binding f-names (cast f-args-loc Nonnegative-Integer))
             (extend-env r-names r-args clo-env store)))]))

;; get-args
;; get all symbols of args from a LamC
(define (get-args [a : (Listof IdC)]) : (Listof Symbol)
  (match a
    ['() '()]
    [(cons f r) (cons (IdC-i f) (get-args r))]))

;; data?
;; predicate for if a given value contains data or not
(define (data? [v : Value])
  (match v
    [(NumV _) #t]
    [(StrV _) #t]
    [(BoolV _) #t]
    [_ #f]))

;; apply-op
;; apply the primitive operations to given values
(define (apply-op [op : Symbol] [vals : (Listof Value)] [store : (Vectorof Value)]) : Value
  (match* (op vals)
    [('+ (list (NumV a) (NumV b))) (NumV (+ a b))]
    [('- (list (NumV a) (NumV b))) (NumV (- a b))]
    [('* (list (NumV a) (NumV b))) (NumV (* a b))]
    [('/ (list (NumV a) (NumV b)))
     (if (= b 0)
         (error 'apply-op "DRMG: cannot divide ~e by 0" a)
         (NumV (/ a b)))]
    [('<= (list (NumV a) (NumV b))) (BoolV (<= a b))]
    [('substring
      (list (StrV s) (NumV (? natural? start)) (NumV (? natural? stop))))
     (if (<= 0 start stop (string-length s))
         (StrV (substring s start stop))
         (error 'apply-op "DRMG: invalid use of substring"))]
    [('strlen (list (StrV s))) (NumV (string-length s))]
    [('num-eq? (list (NumV a) (NumV b))) (BoolV (equal? a b))]
    [('str-eq? (list (StrV a) (StrV b))) (BoolV (equal? a b))]
    [(o v)
     (define vals : (Listof String)
       (for/list ([i v])
         (serialize i)))
     (error 'apply-op "DRMG: invalid use of ~e on ~e" o vals)]))


;; parse
;; parse a given s-sexpression and returns the proper AST
(define (parse [s : Sexp]) : ExprC
  (match s
    ;; if
    [(list 'if con ift iff) (IfC (parse con) (parse ift) (parse iff))]
    [(list 'begin exprs ...) (BeginC (map parse exprs))]
    [(list 'make-array len val) (MakeArrC (parse len) (parse val))]
    [(list 'aset! arr idx val) (AsetC (parse arr) (parse idx) (parse val))]
    [(list 'aref arr idx) (ArefC (parse arr) (parse idx))]
    ;; NumC
    [(? real? n) (NumC n)]
    ;; IdC
    [(? symbol? sym) (if (check-id sym) (IdC sym)
                         (error "DRMG: Invalid id name" s))]
    ;;StrC
    [(? string? str) (StrC str)]
    ;;LamC
    ;;(struct LamC ([args : (Listof IdC)] [body : ExprC]) #:transparent)
    [(list '% args ... '-> body)
     (match args
       [(list (list ids ': types) ...)
        (let ([parsed-args (for/list : (Listof IdC)
                             ([id (cast ids (Listof Sexp))])
                                 (cast (parse id) IdC))]
              [parsed-types (for/list : (Listof Ty)
                              ([type (cast types (Listof Sexp))])
                              (parse-type type))])
          (if (equal? (length (remove-duplicates parsed-args))
                      (length parsed-args))
              (LamC parsed-args parsed-types (parse body))
              (error "DRMG: duplicate variables")))])] 
    ;;local
    ;; local
    [(list 'local bindings ... 'in body)
     (match bindings
       [(list (list ids ': types '= exprs) ...)
        (let* ([params
                (for/list : (Listof IdC)
                  ([id (cast ids (Listof Sexp))])
                  (cast (parse id) IdC))]
               [p-types
                (map parse-type (cast types (Listof Sexp)))]
               [exprs
                (map parse (cast exprs (Listof Sexp)))])
          (if (= (length (remove-duplicates params))
                 (length params))
              (AppC (LamC params p-types (parse body)) exprs)
              (error 'parse "DRMG: duplicate variables")))]
       [_ (error 'parse "DRMG: Invalid local bindings")])]
    ;;rocal
    [(list 'rocal (list (? symbol? func) ': type '=  body) 'in in)
     (RocalC (IdC func) (parse-type type) (parse body) (parse in))]
    ;;AppC
    [(list fun args ...) (AppC (parse fun)
                               (for/list ([arg (in-list args)])
                                 (parse arg)))]
    ;; improper syntax
    [e (error "DRMG: Syntax error on input" e)]))

;; parse-type
;; parses an Sexp and returns the type of the expression
(define (parse-type [s : Sexp]) : Ty
  (match s
    ['Real (NumT)]
    ['Str (StrT)]
    ['Bool (BoolT)]
    ['Null (NullT)]
    [(list 'Arr ty) (ArrT (parse-type ty))]
    [(list args ... '-> ret) (FunT (map parse-type (cast args (Listof Sexp))) (parse-type ret))]))

;; check-param-types
;; checks that the types of the provided arguments match the expected types of the
;; corresponding parameters
(define (check-param-types [as : (Listof ExprC)] [ts : (Listof Ty)] [env : TEnv]) : Void
  (match* (as ts)
    [('() '()) (void)]
    [('() _) (error 'check-param-types "DRMG: too many arguments given")]
    [(_ '()) (error 'check-param-types "DRMG: not enough arguments given")]
    [( (cons f-as r-as) (cons f-ts r-ts))
 (if (equal? (type-check f-as env) f-ts)
     (check-param-types r-as r-ts env)
     (error 'check-param-types
            "DRMG: incorrect type given for ~e" f-as))]))

;; type checker
;; goes through the ASTs of the program and evaluates them in the given type env
;; returns the type of the expression or signals a type error

;;(struct LamC ([args : (Listof IdC)] [body : ExprC]) #:transparent)
;;(struct AppC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
;;(struct RocalC ([func : IdC] [body : ExprC] [in : ExprC]) #:transparent)

(define (type-check [e : ExprC] [env : TEnv]) : Ty
  (match e
    [(NumC n) (NumT)]
    [(StrC s) (StrT)]
    [(IdC s) (lookup-ty s env)]
    [(IfC c t f)
     (match (type-check c env)
       [(BoolT)
        (define t-ty (type-check t env))
        (define f-ty (type-check f env))
        (if (equal? t-ty f-ty)
            t-ty
            (error 'type-check "DRMG: then and else cases must have the same type"))]
       [_ (error 'type-check "DRMG: if conditions must evaluate to a boolean")])
     ]
    [(AppC f as)
     (define f-ty (type-check f env))
     (define a-tys (for/list : (Listof Ty) ([a as])
                     (type-check a env)))
     (match f-ty
       [(FunT ids ret) (begin
                         (for ([id ids] [a-ty a-tys])
                           (if (equal? id a-ty)
                               (void)
                               (error 'type-check
                                      "DRMG: provided argument should match specified type")))
                         ret)]
       [_ (error 'type-check "DRMG: ~e is not a valid function" f)])]
    ;;(struct LamC ([args : (Listof IdC)] [a-tys : (Listof Ty)] [body : ExprC]) #:transparent)
    ;;i definetly don't think this was the easiest way I could've done this...
    [(LamC args argtyps body)
     ;;add all of the args and argtypes into the environment
     (define new-env
       (append env
               (for/list : (Listof TBinding) ([a args] [t argtyps])
                 (TBinding (IdC-i a) t))))
     (FunT argtyps (type-check body new-env))] ;;idk if this is rightncxnnl
    ;;(struct RocalC ([func : IdC] [body : ExprC] [in : ExprC]) #:transparent)
    [(RocalC f f-ty body in)
     (define new-env (cons (TBinding (IdC-i f) f-ty) env))

     (define body-ty (type-check body new-env))

     (if (equal? body-ty f-ty)
         (type-check in new-env)
         (error 'type-check
                "DRMG: Recursive definition has incorrect type. Expected: ~e, Actual: ~e"
                f-ty body-ty))]
    ;; begin
    [(BeginC exprs)
     (define types (for/list : (Listof Ty) ([e exprs])
                     (type-check e env)))
     (last types)]
    ;; make-array
    ;;(struct ArrT ([a-ty : Ty]) #:transparent)
    [(MakeArrC size value)
     (if (NumT? (type-check size env))
         (ArrT (type-check value env))
         (error 'type-check "DRMG: size must be a real number"))]
    ;; aset!
    ;; (struct AsetC ([arr : ExprC] [idx : ExprC] [new-val : ExprC]) #:transparent)
    ;;(struct NullT () #:transparent)
    ;;(struct ArrT ([a-ty : Ty]) #:transparent)
    #;(    procedure

           (aset! array idx newval) → Null

           array : {Arr T}
           idx : Real
           newval : T)
    [(AsetC array idx value)
     (define arr-type (type-check array env))
     (match arr-type
       [(ArrT a-ty)
        (define id-type (type-check idx env))
        (if (NumT? id-type)
            (let ([val-typ (type-check value env)])
                   (if (equal? a-ty val-typ)
                       (NullT)
                       (error 'type-check "DRMG: Expected: ~e, Actual: ~e" a-ty id-type)))
            (error 'type-check "DRMG: Expected: NumT, Actual: ~e" id-type))] ;;id if i did this right
       [_ (error 'type-check "DRMG: Expected: ArrT, Actual: ~e" arr-type)])]
    ;; aref
    [(ArefC array idx)
     (define arr-type (type-check array env))
     (match arr-type
       [(ArrT a-ty)
        (define id-type (type-check idx env))
        (if (NumT? id-type)
            a-ty ;;??
            (error 'type-check "DRMG: Expected: NumT, Actual: ~e" id-type))]
       [_ (error 'type-check "DRMG: Expected: ArrT, Actual: ~e" arr-type)])]))
 
;; interp
;; interperates provided abstact sytax trees in the form of ExprC's into values
(define (interp [exp : ExprC] [env : Env] [store : (Vectorof Value)]) : Value
  (match exp
    ;; NumC
    [(NumC n) (NumV n)]
    ;; StrC
    [(StrC s) (StrV s)]
    ;; IdC 
    [(IdC i) (vector-ref store (lookup i env))]
    ;; LamC
    [(LamC a _ b) (CloV (get-args a) b env)]
    ;; AppC
    [(AppC f as)
     (define vals : (Listof Value)
       (for/list ([a as])
         (interp a env store))) 
     (match (interp f env store)
       [(CloV syms body clo-env)
        ;; interp body w extened env
        (interp body
                ;; extend current env with interpretations of args
                (extend-env syms vals clo-env store)
                store)]
       [(PrimV op) (apply-op op vals store)]
       [other (error 'interp "DRMG: ~e must be a valid function" (serialize other))])]
    ;; if
    [(IfC c t f)
     (match (interp c env store)
       [(BoolV #t) (interp t env store)]
       [(BoolV #f) (interp f env store)]
       [other (error 'interp "DRMG: ~e must evaluate to a boolean value"
                     (serialize other))])]
    ;; rocal
    [(RocalC f _ b in)
     (begin  (define f-loc (get-next store))
             (set-next store (StrV "bogus"))
             (define new-env (cons (Binding (IdC-i f) f-loc) env))
             (vector-set! store f-loc (interp b new-env store))
             (interp in new-env store))]
    ;; begin
    [(BeginC exprs)
     (define vals (for/list : (Listof Value) ([e exprs])
                    (interp e env store)))
     (last vals)]
    ;; make-array
    [(MakeArrC size value)
     (define sz (interp size env store))
     (define val (interp value env store))
     (match sz
       [(NumV (? real? sz))
        (if (< sz 1) (error 'apply-op "DRMG: size is too small ~e" sz)
            (begin
              (for ([i (in-range sz)])
                (set-next store val)) 
              (ArrayV (cast (- (get-next store) sz) Natural) (cast sz Natural))))]
       [_ (error 'interp "DRMG: size must be a real number")])]
    ;; aset!
    [(AsetC array idx value)
     (define arr (interp array env store))
     (define i (interp idx env store))
     (define val (interp value env store))
     (match* (arr i val)
       [((ArrayV start len) (NumV (? exact-nonnegative-integer? index)) val)
        (if (>= index len)
            (error 'apply-op "DRMG: index out of bounds")
            (begin
              (vector-set! store (+ start index) val)
              (NullV)))]
       [(_ _ _) (error 'interp "DRMG: aset! requires an array, an index, and a value")])]
    ;; aref
    [(ArefC array idx)
     (define arr (interp array env store))
     (define i (interp idx env store))
     (match* (arr i)
       [((ArrayV start len) (NumV (? exact-nonnegative-integer? index)))
        (if (or (>= index len) (< len 0))
            (error 'apply-op "DRMG: index out of bounds")
            (vector-ref store (+ start index)))]
       [(_ _) (error 'interp "DRMG: aref must be given an array and an index")])]))

;; top-interp
;; calls parse and interp on a given program
;; returns a string of the included ExprC's and the final result
(define (top-interp [s : Sexp]) : String
  (define parsed-code (parse s))
  (begin
    (type-check parsed-code top-tenv)
    (serialize (interp parsed-code top-env (make-store 2000)))))

;; Tests

(define error-store (make-store 12))

(check-exn (regexp (regexp-quote "DRMG: Store ran out of space"))
           (lambda () (set-next error-store (NumV 1))))

(check-exn (regexp (regexp-quote "DRMG: store size is too small"))
           (lambda () (make-store 1)))

(check-equal? (top-interp '{strlen "hello"}) "5")

(check-equal? (top-interp '{substring "hello" 0 4}) "\"hell\"")

(define test-store (make-store 2000))

(check-equal? (interp (NumC 3) top-env test-store) (NumV 3))
(check-equal? (interp (StrC "hello") top-env test-store) (StrV "hello"))
(check-equal? (interp (IfC (AppC (IdC '<=) (list (NumC 2) (NumC 3)))
                           (NumC 2) (NumC 3)) top-env test-store) (NumV 2))
(check-equal? (interp (AppC (IdC 'strlen) (list (StrC "hello"))) top-env test-store) (NumV 5))
(check-equal? (interp
               (AppC (IdC 'substring) (list (StrC "hello") (NumC 0) (NumC 4)))
               top-env test-store) (StrV "hell"))
(check-exn (regexp (regexp-quote "DRMG: invalid use of substring"))
           (lambda () (interp
                       (AppC (IdC 'substring) (list (StrC "hello") (NumC 0) (NumC 7)))
                       top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: invalid use of 'strlen on '(\"2\")"))
           (lambda () (interp
                       (AppC (IdC 'strlen) (list (NumC 2)))
                       top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: \"1\" must evaluate to a boolean value"))
           (lambda () (interp (IfC (AppC (IdC '/) (list (NumC 2) (NumC 2)))
                                   (NumC 2)
                                   (NumC 1)) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: \"true\" must be a valid function"))
           (lambda () (interp (AppC (IdC 'true) (list (NumC 2) (NumC 2))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: 'hi not found"))
           (lambda () (interp (AppC (IdC '-) (list (NumC 3) (IdC 'hi))) top-env test-store)))

;; tests for parse

;;NumC check
(check-equal? (parse 1) (NumC 1))
;;IdC check
(check-equal? (parse 'b) (IdC 'b))
;;IfC check
(check-equal? (parse '{if {<= 10 0}
                          1
                          0})
              (IfC (AppC (IdC '<=) (list (NumC 10) (NumC 0) )) (NumC 1) (NumC 0)))
;;StrC check
(check-equal? (parse "string") (StrC "string"))

(check-exn (regexp (regexp-quote "DRMG: duplicate variables"))
           (lambda () (parse '{% [x : Real] [x : Real] -> {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG: Syntax error on input '()"))
           (lambda () (parse '())))

(check-equal? (check-id 'rocal) #f)

(check-exn (regexp (regexp-quote "DRMG: size is too small 0"))
           (lambda () (top-interp '{make-array 0 1})))

(check-equal? (top-interp '{begin {+ 1 2}}) "3")

(check-equal? (top-interp '{local
                        [z : Real = {+ 9 14}]
                        [y : Real = 98]
                        in
                        {+ z y}}) "121")

(check-equal?
 (top-interp
  '{rocal [f : {Real -> Real} =
           {% [x : Real] ->
              {if {<= x 0}
                  0
                  {f {- x 1}}}}]
     in {f 3}})
 "0")

(check-equal? (check-id 'if) #f)
(check-equal? (check-id '=) #f)
(check-equal? (check-id 'local) #f)
(check-equal? (check-id '%) #f)
(check-equal? (check-id '->) #f)
(check-equal? (check-id 'in) #f)
(check-equal? (check-id 'hi) #t)
(check-equal? (check-id 'rocal) #f)
(check-equal? (check-id 'begin) #f)
(check-equal? (check-id ':) #f)

(check-equal? (serialize (NumV 3)) "3")
(check-equal? (serialize (BoolV #t)) "true")
(check-equal? (serialize (BoolV #f)) "false")
(check-equal? (serialize (StrV "hello")) "\"hello\"")
(check-equal? (serialize (CloV '() (NumC 3) '())) "#<procedure>")
(check-equal? (serialize (PrimV '+)) "#<primop>")
(check-equal? (serialize (ArrayV 1 1)) "#<array>")
(check-equal? (serialize (NullV)) "#<null>")

;; Test lambda application
(check-equal?
 (top-interp '{{% [x : Real] -> {+ x 1}} 5})
 "6")

;; Test nested local bindings
(check-equal?
 (top-interp
  '{local [x : Real = 5]
          [y : Real = 10]
     in {local [z : Real = {+ x y}]
         in {+ z 1}}})
 "16")

;; Test array creation and access
(check-equal?
 (top-interp '{aref {make-array 3 7} 1})
 "7")

;; Test array mutation
(check-equal?
 (top-interp
  '{local [a : {Arr Real} = {make-array 3 0}]
     in {begin
          {aset! a 1 9}
          {aref a 1}}})
 "9")

;; Test array out-of-bounds access
(check-exn
 (regexp (regexp-quote "index out of bounds"))
 (lambda ()
   (interp
    (ArefC (MakeArrC (NumC 2) (NumC 5)) (NumC 3))
    top-env
    (make-store 2000))))

;; Make an array of numbers
(check-equal?
 (type-check (MakeArrC (NumC 5) (NumC 10)) top-tenv)
 (ArrT (NumT)))

;; Make an array with an invalid size type
(check-exn
 (regexp (regexp-quote "size must be a real number"))
 (lambda ()
   (type-check (MakeArrC (StrC "hello") (NumC 5)) top-tenv)))

;; Access an element in an array
(check-equal?
 (type-check
  (ArefC (MakeArrC (NumC 3) (NumC 5)) (NumC 0))
  top-tenv)
 (NumT))

;; Access an array using a non-number index
(check-exn
 (regexp (regexp-quote "Expected: NumT"))
 (lambda ()
   (type-check
    (ArefC (MakeArrC (NumC 3) (NumC 5)) (StrC "hello"))
    top-tenv)))

;; Attempt to access an element from a non-array
(check-exn
 (regexp (regexp-quote "Expected: ArrT"))
 (lambda ()
   (type-check (ArefC (NumC 5) (NumC 0)) top-tenv)))

;; Set an array element
(check-equal?
 (type-check
  (AsetC (MakeArrC (NumC 3) (NumC 5))
         (NumC 0)
         (NumC 10))
  top-tenv)
 (NullT))

;; Set an array element to the wrong type
(check-exn
 (regexp (regexp-quote "Expected:"))
 (lambda ()
   (type-check
    (AsetC (MakeArrC (NumC 3) (NumC 5))
           (NumC 0)
           (StrC "hello"))
    top-tenv)))

;; Test data? with different value types
(check-equal? (data? (NumV 5)) #t)
(check-equal? (data? (StrV "hello")) #t)
(check-equal? (data? (BoolV #t)) #t)
(check-equal? (data? (CloV '() (NumC 5) top-env)) #f)
(check-equal? (data? (ArrayV 1 2)) #f)
(check-equal? (data? (NullV)) #f)

;; Test lookup-ty
(check-equal? (lookup-ty 'true top-tenv) (BoolT))

(check-exn
 (regexp (regexp-quote "not found"))
 (lambda () (lookup-ty 'missing top-tenv)))

;; Test get-args
(check-equal?
 (get-args (list (IdC 'x) (IdC 'y)))
 '(x y))

;; Test get-next and set-next
(define next-test-store (make-store 20))
(check-equal? (get-next next-test-store) 12)

(set-next next-test-store (NumV 42))

(check-equal? (get-next next-test-store) 13)
(check-equal? (vector-ref next-test-store 12) (NumV 42))

;; Tests for MakeArrC errors

;; Size is not a number
(check-exn (regexp (regexp-quote "DRMG: size must be a real number"))
           (lambda ()
             (interp (MakeArrC (StrC "hello") (NumC 5))
                     top-env
                     (make-store 2000))))

;; Size is zero
(check-exn (regexp (regexp-quote "DRMG: size is too small"))
           (lambda ()
             (interp (MakeArrC (NumC 0) (NumC 5))
                     top-env
                     (make-store 2000))))

;; Size is negative
(check-exn (regexp (regexp-quote "DRMG: size is too small"))
           (lambda ()
             (interp (MakeArrC (NumC -2) (NumC 5))
                     top-env
                     (make-store 2000))))

;; Not enough space in the store to create the array
(check-exn (regexp (regexp-quote "DRMG: Store ran out of space"))
           (lambda ()
             (interp (MakeArrC (NumC 1) (NumC 5))
                     top-env
                     (make-store 12))))


;; Tests for AsetC errors

;; First argument is not an array
(check-exn (regexp (regexp-quote
                    "DRMG: aset! requires an array, an index, and a value"))
           (lambda ()
             (interp (AsetC (NumC 5) (NumC 0) (NumC 10))
                     top-env
                     (make-store 2000))))

;; Index is not a number
(check-exn (regexp (regexp-quote
                    "DRMG: aset! requires an array, an index, and a value"))
           (lambda ()
             (interp (AsetC (MakeArrC (NumC 2) (NumC 5))
                            (StrC "hello")
                            (NumC 10))
                     top-env
                     (make-store 2000))))

;; Index is negative
(check-exn (regexp (regexp-quote
                    "DRMG: aset! requires an array, an index, and a value"))
           (lambda ()
             (interp (AsetC (MakeArrC (NumC 2) (NumC 5))
                            (NumC -1)
                            (NumC 10))
                     top-env
                     (make-store 2000))))

;; Index is a non-integer number
(check-exn (regexp (regexp-quote
                    "DRMG: aset! requires an array, an index, and a value"))
           (lambda ()
             (interp (AsetC (MakeArrC (NumC 2) (NumC 5))
                            (NumC 1.5)
                            (NumC 10))
                     top-env
                     (make-store 2000))))

;; Index is outside the array's bounds
(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda ()
             (interp (AsetC (MakeArrC (NumC 2) (NumC 5))
                            (NumC 2)
                            (NumC 10))
                     top-env
                     (make-store 2000))))


;; Tests for ArefC errors

;; First argument is not an array
(check-exn (regexp (regexp-quote
                    "DRMG: aref must be given an array and an index"))
           (lambda ()
             (interp (ArefC (NumC 5) (NumC 0))
                     top-env
                     (make-store 2000))))

;; Index is not a number
(check-exn (regexp (regexp-quote
                    "DRMG: aref must be given an array and an index"))
           (lambda ()
             (interp (ArefC (MakeArrC (NumC 2) (NumC 5))
                            (StrC "hello"))
                     top-env
                     (make-store 2000))))

;; Index is negative
(check-exn (regexp (regexp-quote
                    "DRMG: aref must be given an array and an index"))
           (lambda ()
             (interp (ArefC (MakeArrC (NumC 2) (NumC 5))
                            (NumC -1))
                     top-env
                     (make-store 2000))))

;; Index is a non-integer number
(check-exn (regexp (regexp-quote
                    "DRMG: aref must be given an array and an index"))
           (lambda ()
             (interp (ArefC (MakeArrC (NumC 2) (NumC 5))
                            (NumC 1.5))
                     top-env
                     (make-store 2000))))

;; Index is outside the array's bounds
(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda ()
             (interp (ArefC (MakeArrC (NumC 2) (NumC 5))
                            (NumC 2))
                     top-env
                     (make-store 2000))))
;; Name does not exist in the environment
(check-exn (regexp (regexp-quote "DRMG: 'missing not found"))
           (lambda ()
             (lookup 'missing top-env)))

;; Environment contains an invalid keyword
(check-exn (regexp (regexp-quote "DRMG: 'missing is not a valid name"))
           (lambda ()
             (lookup 'missing
                     (list (Binding 'if 1)))))

;; Type name does not exist in the environment
(check-exn (regexp (regexp-quote "DRMG: 'missing not found"))
           (lambda ()
             (lookup-ty 'missing top-tenv)))

;; Environment contains an invalid keyword
(check-exn (regexp (regexp-quote "DRMG: 'missing is not a valid name"))
           (lambda ()
             (lookup-ty 'missing
                        (list (TBinding 'if (NumT))))))

;; More values than names
(check-exn (regexp (regexp-quote "must have associated names"))
           (lambda ()
             (extend-env '()
                         (list (NumV 5))
                         top-env
                         (make-store 2000))))

;; More names than values
(check-exn (regexp (regexp-quote "must have associated values"))
           (lambda ()
             (extend-env '(x)
                         '()
                         top-env
                         (make-store 2000))))

;; Invalid identifier (keyword used as an identifier)
(check-exn (regexp (regexp-quote "DRMG: Invalid id name"))
           (lambda ()
             (parse 'if)))

;; Duplicate lambda parameter names
(check-exn (regexp (regexp-quote "DRMG: duplicate variables"))
           (lambda ()
             (parse '{% [x : Real] [x : Real] -> x})))

;; Duplicate local variable names
(check-exn (regexp (regexp-quote "DRMG: duplicate variables"))
           (lambda ()
             (parse '{local [x : Real = 1]
                           [x : Real = 2]
                      in x})))

;; Invalid local binding syntax
(check-exn (regexp (regexp-quote "DRMG: Invalid local bindings"))
           (lambda ()
             (parse '{local [x Real = 1] in x})))

;; Invalid local identifier
(check-exn (regexp (regexp-quote "DRMG: Invalid id name"))
           (lambda ()
             (parse '{local [if : Real = 1] in 1})))

;; type-check: if condition is not a boolean
(check-exn (regexp (regexp-quote "if conditions must evaluate to a boolean"))
           (lambda ()
             (type-check
              (IfC (NumC 1) (NumC 2) (NumC 3))
              top-tenv)))

;; type-check: if branches have different types
(check-exn (regexp (regexp-quote "then and else cases must have the same type"))
           (lambda ()
             (type-check
              (IfC (IdC 'true) (NumC 1) (StrC "hello"))
              top-tenv)))

;; type-check: calling something that is not a function
(check-exn (regexp (regexp-quote "is not a valid function"))
           (lambda ()
             (type-check
              (AppC (NumC 5) (list (NumC 2)))
              top-tenv)))

;; type-check: function argument has the wrong type
(check-exn (regexp (regexp-quote "provided argument should match specified type"))
           (lambda ()
             (type-check
              (AppC (IdC '+) (list (StrC "hello") (NumC 2)))
              top-tenv)))

;; type-check: recursive definition has the wrong type
(check-exn (regexp (regexp-quote
                    "Recursive definition has incorrect type"))
           (lambda ()
             (type-check
              (RocalC (IdC 'x) (NumT) (StrC "hello") (NumC 1))
              top-tenv)))

;; type-check: make-array size is not a number
(check-exn (regexp (regexp-quote "size must be a real number"))
           (lambda ()
             (type-check
              (MakeArrC (StrC "hello") (NumC 0))
              top-tenv)))

;; type-check: aset! given something that is not an array
(check-exn (regexp (regexp-quote "Expected: ArrT"))
           (lambda ()
             (type-check
              (AsetC (NumC 5) (NumC 0) (NumC 10))
              top-tenv)))

;; type-check: aset! index is not a number
(check-exn (regexp (regexp-quote "Expected: NumT"))
           (lambda ()
             (type-check
              (AsetC
               (MakeArrC (NumC 3) (NumC 0))
               (StrC "hello")
               (NumC 10))
              top-tenv)))

;; type-check: aset! new value has the wrong type
(check-exn (regexp (regexp-quote "Expected:"))
           (lambda ()
             (type-check
              (AsetC
               (MakeArrC (NumC 3) (NumC 0))
               (NumC 0)
               (StrC "hello"))
              top-tenv)))

;; type-check: aref given something that is not an array
(check-exn (regexp (regexp-quote "Expected: ArrT"))
           (lambda ()
             (type-check
              (ArefC (NumC 5) (NumC 0))
              top-tenv)))

;; type-check: aref index is not a number
(check-exn (regexp (regexp-quote "Expected: NumT"))
           (lambda ()
             (type-check
              (ArefC
               (MakeArrC (NumC 3) (NumC 0))
               (StrC "hello"))
              top-tenv)))
;; apply-op: arithmetic operations
(check-equal? (apply-op '+ (list (NumV 3) (NumV 4)) (make-store 2000))
              (NumV 7))

(check-equal? (apply-op '- (list (NumV 7) (NumV 4)) (make-store 2000))
              (NumV 3))

(check-equal? (apply-op '* (list (NumV 3) (NumV 4)) (make-store 2000))
              (NumV 12))

(check-equal? (apply-op '/ (list (NumV 8) (NumV 2)) (make-store 2000))
              (NumV 4))

;; apply-op: division by zero
(check-exn (regexp (regexp-quote "cannot divide"))
           (lambda ()
             (apply-op '/ (list (NumV 8) (NumV 0)) (make-store 2000))))

;; apply-op: comparison
(check-equal? (apply-op '<= (list (NumV 3) (NumV 4)) (make-store 2000))
              (BoolV #t))

(check-equal? (apply-op '<= (list (NumV 5) (NumV 4)) (make-store 2000))
              (BoolV #f))

;; apply-op: substring
(check-equal? (apply-op 'substring
                        (list (StrV "hello") (NumV 1) (NumV 4))
                        (make-store 2000))
              (StrV "ell"))

;; apply-op: invalid substring bounds
(check-exn (regexp (regexp-quote "invalid use of substring"))
           (lambda ()
             (apply-op 'substring
                       (list (StrV "hello") (NumV 2) (NumV 1))
                       (make-store 2000))))

(check-exn (regexp (regexp-quote "invalid use of substring"))
           (lambda ()
             (apply-op 'substring
                       (list (StrV "hello") (NumV 0) (NumV 10))
                       (make-store 2000))))

;; apply-op: strlen
(check-equal? (apply-op 'strlen (list (StrV "hello")) (make-store 2000))
              (NumV 5))

(check-equal? (apply-op 'strlen (list (StrV "")) (make-store 2000))
              (NumV 0))

;; apply-op: num-eq?
(check-equal? (apply-op 'num-eq? (list (NumV 5) (NumV 5)) (make-store 2000))
              (BoolV #t))

(check-equal? (apply-op 'num-eq? (list (NumV 5) (NumV 3)) (make-store 2000))
              (BoolV #f))

(check-exn (regexp (regexp-quote "DRMG: Invalid id name"))
           (lambda ()
             (parse '{local [if : Real = 1] in 1})))

;; num-eq?: equal numbers
(check-equal? (apply-op 'num-eq? (list (NumV 5) (NumV 5)) (make-store 2000))
              (BoolV #t))

;; num-eq?: different numbers
(check-equal? (apply-op 'num-eq? (list (NumV 5) (NumV 3)) (make-store 2000))
              (BoolV #f))

;; str-eq?: equal strings
(check-equal? (apply-op 'str-eq? (list (StrV "hi") (StrV "hi")) (make-store 2000))
              (BoolV #t))

;; str-eq?: different strings
(check-equal? (apply-op 'str-eq? (list (StrV "hi") (StrV "bye")) (make-store 2000))
              (BoolV #f))

(check-exn (regexp (regexp-quote "DRMG: Invalid id name"))
           (lambda ()
             (parse '{% [if : Real] -> 1})))

;; Basic types
(check-equal? (parse-type 'Real)
              (NumT))

(check-equal? (parse-type 'Str)
              (StrT))

(check-equal? (parse-type 'Bool)
              (BoolT))

(check-equal? (parse-type 'Null)
              (NullT))

;; Array types
(check-equal? (parse-type '(Arr Real))
              (ArrT (NumT)))

(check-equal? (parse-type '(Arr Str))
              (ArrT (StrT)))

;; Nested array types
(check-equal? (parse-type '(Arr (Arr Real)))
              (ArrT (ArrT (NumT))))

;; Function type with one parameter
(check-equal? (parse-type '(Real -> Str))
              (FunT (list (NumT)) (StrT)))

;; Function type with multiple parameters
(check-equal? (parse-type '(Real Str Bool -> Null))
              (FunT (list (NumT) (StrT) (BoolT)) (NullT)))

;; Function type with no parameters
(check-equal? (parse-type '(-> Real))
              (FunT '() (NumT)))

;; Function returning an array
(check-equal? (parse-type '(Real -> (Arr Str)))
              (FunT (list (NumT)) (ArrT (StrT))))

;; Nested function type
(check-equal? (parse-type '((Real -> Str) -> Bool))
              (FunT (list (FunT (list (NumT)) (StrT))
                          )
                    (BoolT)))

;; Invalid type
(check-exn exn:fail?
           (lambda () (parse-type 'Integer)))

;; Invalid array type
(check-exn exn:fail?
           (lambda () (parse-type '(Arr Integer))))

;; Both lists are empty
(check-not-exn
 (lambda ()
   (check-param-types '() '() top-tenv)))

;; Too many expected types (as written in your function)
(check-exn
 (regexp (regexp-quote "too many arguments given"))
 (lambda ()
   (check-param-types
    '()
    (list (NumT))
    top-tenv)))

(check-exn
 (regexp (regexp-quote "not enough arguments given"))
 (lambda ()
   (check-param-types
    (list (NumC 5))
    '()
    top-tenv)))

;; Incorrect type: string provided instead of number
(check-exn
 (regexp (regexp-quote "incorrect type given"))
 (lambda ()
   (check-param-types
    (list (StrC "hello"))
    (list (NumT))
    top-tenv)))

;; Incorrect type among multiple arguments
(check-exn
 (regexp (regexp-quote "incorrect type given"))
 (lambda ()
   (check-param-types
    (list (NumC 5) (StrC "hello"))
    (list (NumT) (BoolT))
    top-tenv)))