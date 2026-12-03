#lang typed/racket

(require typed/rackunit)

;; WRITE PROGRESS STATEMENT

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
        (vector-set! store 0 (NumV 17))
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
    ['() (error 'lookup "DRMG: ~e not found" for)]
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
    [('num-eq? (list a b)) (if (and (real? a) (real? b))
                               (BoolV (equal? a b))
                               (BoolV #f))]
    [('str-eq? (list a b)) (if (and (string? a) (string? b))
                               (BoolV (equal? a b))
                               (BoolV #f))]
    ;; TODO: move to interp - array is no longer a primitive
    [('array (list vals ...)) (if (< (length vals) 1)
                                  (error 'apply-op "DRMG: must give values") ;;this is a bad error message
                                  (begin
                                    (for ([v vals])
                                      (set-next store v))
                                    (ArrayV (cast (- (get-next store) (length vals)) Natural) (length vals))))] 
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
                             (if (IdC? (parse id))
                                 (cast (parse id) IdC)
                                 (error "DRMG: wrong type")
                                 ))]
              [parsed-types (for/list : (Listof Ty)
                              ([type (cast types (Listof Sexp))])
                              (parse-type type))])
          (if (equal? (length (remove-duplicates parsed-args))
                      (length parsed-args))
              (LamC parsed-args parsed-types (parse body))
              (error "DRMG: duplicate variables")))])]
    ;;local
    [(list 'local args ... 'in body)
     (match args
       [(list (list args ': types '= exprs) ...)
        (let* ([arg-list (cast args (Listof (Listof Sexp)))]
               [params (for/list : (Listof IdC) 
                         ([arg arg-list])
                         (if (and (= (length arg) 3) (equal? (second arg) '=))
                             ;; has to have 3 elements and the second must be =
                             (cast (parse (first arg)) IdC)
                             ;; the first is the IdC, the x in x = 3
                             (error 'parse "DRMG: Syntax error on input")))]
               [p-types (map parse-type types)])
          (if (equal? (length (remove-duplicates params))
                      (length params))
              (AppC (LamC params p-types (parse body))
                    (for/list : (Listof ExprC)
                      ([expr exprs])
                      (parse expr)))
              (error 'parse "DRMG: duplicate variables")))])]
    ;;rocal
    [(list 'rocal (list (? symbol? func) ': type '=  body) 'in in)
     (RocalC (IdC func) (parse-type type) (parse body) (parse in))]
    ;;AppC
    [(list fun args ...) (AppC (parse fun)
                               (for/list ([arg (in-list args)])
                                 (parse arg)))]
    [(list 'begin exprs ...) (BeginC (map parse exprs))]
    [(list 'make-array len val) (MakeArrC (parse len) (parse val))]
    [(list 'aset! arr idx val) (AsetC (parse arr) (parse idx) (parse val))]
    [(list 'aref arr idx) (ArefC (parse arr) (parse idx))]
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
    [(list args ... '-> ret) (FunT (map parse-type args) (parse-type ret))]))

;; check-param-types
;; checks that the types of the provided arguments match the expected types of the
;; corresponding parameters
(define (check-param-types [as : (Listof ExprC)] [ts : (Listof Ty)] [env : TEnv]) : Void
  (match* (as ts)
    [('() '()) (void)]
    [('() _) (error 'check-param-types "DRMG: too many arguments given")]
    [(_ '()) (error 'check-param-types "DRMG: not enough arguments given")]
    [((cons f-as r-as) (cons f-ts r-ts)) (if (equal? (type-check f-as env) r-ts)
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
     (define a-tys (for/list ([a as])
                     (type-check a env)))
     (match f-ty
       [(FunT ids ret) (begin
                         (for ([id ids] [a-ty a-tys])
                           (if (equal? id a-ty)
                               (void)
                               (error 'type-check
                                      "provided argument should match specified type")))
                         ret)]
       [_ (error 'type-check "~e is not a valid function" f)])]
    ;;(struct LamC ([args : (Listof IdC)] [a-tys : (Listof Ty)] [body : ExprC]) #:transparent)
    ;;i definetly don't think this was the easiest way I could've done this...
    [(LamC args argtyps body)
     ;;add all of the args and argtypes into the environment
     (define new-env env) ;;create a new environment that consists fo what's already in the environment
     ;;for each arg and argtyp make those two into a tbinding and then make that into a list and then apend that to the new environment
     (for ([i (in-range (length args))])
       (append new-env (list (TBinding (list-ref args i) (list-ref argtyps i)))))
     (FunT argtyps type-check body new-env)] ;;idk if this is rightncxnnl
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
     (define types (for/list ([e exprs])
                     (type-check e env)))
     (last types)]
    ;; make-array
    ;;(struct ArrT ([a-ty : Ty]) #:transparent)
    [(MakeArrC size value)
     (if (NumT? (type-check size env))
         ;;check the type of each value and make sure that they are all the same type
         (let ([first-type (type-check (first value) env)])
           (begin
           (for ([v value])
             (if (equal? first-type v) ;;if this value is the same as the first value
                 (ArrT first-type) ;;do nothing
                 (error 'type-check "DRMG: all values in an array must be the same type")))
           (ArrT first-type))) ;;get the type of the first value in the list and then check each other value against that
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
            (let ([val-typ (type-check value)])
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
       [_ (error 'type-check "DRMG: Expected: ArrT, Actual: ~e" arr-type)])
     (define arr (interp array env make-store))
     (define i (interp idx env make-store))
     (match* (arr i)
       [((ArrayV start len) (NumV (? exact-nonnegative-integer? index))) (if (or (>= index len) (< len 0))
                                                                             (error 'apply-op "DRMG: index out of bounds")
                                                                             (vector-ref make-store (+ start index)))]
       [(_ _) (error 'interp "DRMG: aref must be given an array and an index")])]))
 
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
     (define vals (for/list ([e exprs])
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
       [((ArrayV start len) (NumV (? exact-nonnegative-integer? index))) (if (or (>= index len) (< len 0))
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

(check-equal? (vector-ref error-store 0) (NumV 13))

(check-exn (regexp (regexp-quote "DRMG: Store ran out of space"))
           (lambda () (set-next error-store (NumV 1))))

(check-exn (regexp (regexp-quote "DRMG: store size is too small"))
           (lambda () (make-store 1)))

(check-equal? (top-interp '{local
                             [fact = {% self n -> {if {<= n 0}
                                                      1
                                                      {* {self self {- n 1}} n}}}]
                             in
                             {fact fact 12}}) "479001600")

(check-equal? (top-interp '{strlen "hello"}) "5")

(check-equal? (top-interp '{substring "hello" 0 4}) "\"hell\"")

(define test-store (make-store 1000))

(check-equal? (interp (NumC 3) top-env test-store) (NumV 3))
(check-equal? (interp (StrC "hello") top-env test-store) (StrV "hello"))
(check-equal? (interp (IfC (AppC (IdC '<=) (list (NumC 2) (NumC 3)))
                           (NumC 2) (NumC 3)) top-env test-store) (NumV 2))
(check-equal? (interp (IfC (AppC (IdC '<=) (list (NumC 3) (NumC 2)))
                           (NumC 2) (NumC 3)) top-env test-store) (NumV 3))
(check-equal? (interp (AppC (LamC (list (IdC 'x))
                                  (AppC (IdC '+) (list (NumC 2) (IdC 'x))))
                            (list (NumC 1))) top-env test-store) (NumV 3))
(check-equal? (interp (AppC (LamC (list (IdC 'x))
                                  (AppC (IdC '-) (list (NumC 2) (IdC 'x))))
                            (list (NumC 1))) top-env test-store) (NumV 1))
(check-equal? (interp (AppC (LamC (list (IdC 'x))
                                  (AppC (IdC '*) (list (NumC 2) (IdC 'x))))
                            (list (NumC 1))) top-env test-store) (NumV 2))
(check-equal? (interp (AppC (LamC (list (IdC 'x))
                                  (AppC (IdC '/) (list (NumC 2) (IdC 'x))))
                            (list (NumC 1))) top-env test-store) (NumV 2))
(check-equal? (interp (AppC (IdC 'equal?) (list (NumC 2) (StrC "hi"))) top-env test-store)
              (BoolV #f))
(check-equal? (interp (AppC (IdC 'equal?) (list (NumC 2) (NumC 2))) top-env test-store)
              (BoolV #t))
(check-equal? (interp (AppC (IdC 'equal?) (list
                                           (AppC (IdC '<=) (list (NumC 2) (NumC 3)))
                                           (NumC 2))) top-env test-store) (BoolV #f))
(check-equal? (interp (AppC (IdC 'equal?) (list (LamC (list (IdC 'x))
                                                      (AppC (IdC '/) (list (NumC 2) (IdC 'x))))
                                                (NumC 2))) top-env test-store) (BoolV #f))
(check-exn (regexp (regexp-quote "DRMG: cannot divide 2 by 0"))
           (lambda () (interp (AppC (LamC (list (IdC 'x))
                                          (AppC (IdC '/) (list (NumC 2) (IdC 'x))))
                                    (list (NumC 0))) top-env test-store)))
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
(check-exn (regexp (regexp-quote "DRMG: 'local is not a valid name"))
           (lambda () (interp (AppC (LamC (list (IdC 'local))
                                          (AppC (IdC '+) (list (NumC 2) (IdC 'local))))
                                    (list (NumC 1))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: '(\"2\") must have associated names"))
           (lambda () (interp (AppC (LamC (list (IdC 'x))
                                          (AppC (IdC '+) (list (NumC 2) (IdC 'x))))
                                    (list (NumC 1) (NumC 2))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: '(y) must have associated values"))
           (lambda () (interp (AppC (LamC (list (IdC 'x) (IdC 'y))
                                          (AppC (IdC '+) (list (IdC 'x) (IdC 'y))))
                                    (list (NumC 1))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: user-error in \"1\""))
           (lambda () (interp (AppC (IdC 'error) (list (NumC 1))) top-env test-store)))

;; '{{% a -> {a 1 2}} {% a b -> {+ a b}}}
(define tree (AppC (LamC (list (IdC 'a)) (AppC (IdC 'a) (list (NumC 1) (NumC 2))))
                   (list (LamC (list (IdC 'a) (IdC 'b)) (AppC (IdC '+) (list (IdC 'a) (IdC 'b)))))))
(check-equal? (interp tree top-env test-store) (NumV 3))

#; '{local
      [fact = {% self n -> {if {<= n 0}
                               1
                               {* {self self {- n 1}} n}}}]
      in
      {fact fact 12}}
(define recurs (AppC (LamC (list (IdC 'fact))
                           (AppC (IdC 'fact)
                                 (list (IdC 'fact) (NumC 12))))
                     (list (LamC (list (IdC 'self) (IdC 'n))
                                 (IfC (AppC (IdC '<=) (list (IdC 'n) (NumC 0)))
                                      (NumC 1)
                                      (AppC (IdC '*)
                                            (list (AppC (IdC 'self)
                                                        (list (IdC 'self)
                                                              (AppC (IdC '-)
                                                                    (list (IdC 'n) (NumC 1)))))
                                                  (IdC 'n))))))))
(check-equal? (interp recurs top-env test-store) (NumV 479001600))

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
;;LamC check
;;(struct LamC ([args : (Listof IdC)] [body : ExprC]) #:transparent)
(check-equal? (parse '{% x -> {+ x 4}}) (LamC (list (IdC 'x)) (AppC (IdC '+) (list (IdC 'x) (NumC 4)))))
;;test local
#;{local
    [z = {+ 9 14}]
    [y = 98]
    in
    {+ z y}}
;;(struct AppC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
(check-equal? (parse '{local
                        [z = {+ 9 14}]
                        [y = 98]
                        in
                        {+ z y}})
              (AppC (LamC (list (IdC 'z) (IdC 'y)) (AppC (IdC '+) (list (IdC 'z) (IdC 'y))))
                    (list (AppC (IdC '+) (list (NumC 9) (NumC 14))) (NumC 98))))

(check-exn (regexp (regexp-quote "DRMG: Invalid id name 'if"))
           (lambda () (parse '{% if -> {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG: wrong type")) 
           (lambda () (parse '{% 1 2 3 -> {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG: duplicate variables"))
           (lambda () (parse '{% x x -> {+ x 4}})))
 
(check-exn (regexp (regexp-quote "DRMG: Syntax error on input"))
           (lambda () (parse '{local [z] in {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG: Syntax error on input"))
           (lambda () (parse '{local [z + f] [y = 1] in {+ x y}})))
(check-exn (regexp (regexp-quote "DRMG: duplicate variables"))
           (lambda () (parse '{local [z = 1] [z = 1] [y = 1] in {+ x y}})))
 
(check-exn (regexp (regexp-quote "DRMG: Syntax error on input '()"))
           (lambda () (parse '())))

;; while
(define while
  '{% out-guard out-body ->
      {rocal [while = {% guard body ->
                         {if {guard}
                             {local [ignored = {body}]
                               in
                               {while guard body}}
                             0}}]
             in
             {while out-guard out-body}}})

;; in-order
(define in-order
  '{% arr sz ->
      {local [i = 0]
        [ordered = true]
        in
        {local [ignored =
                        {while
                         {% -> {if ordered {<= i {- sz 2}} false}}
                         {% ->
                            {if {<= {aref arr i} {aref arr {+ i 1}}}
                                {i := {+ i 1}}
                                {ordered := false}}}}]
          in
          ordered}}})

(check-equal?
 (top-interp
  '{{% arr sz ->
       {local [i = 0]
         [ordered = true]
         [while = {% out-guard out-body ->
                     {rocal [while = {% guard body ->
                                        {if {guard}
                                            {local [ignored = {body}]
                                              in
                                              {while guard body}}
                                            0}}]
                            in
                            {while out-guard out-body}}}]
         in
         {local [ignored =
                         {while
                          {% -> {if ordered {<= i {- sz 2}} false}}
                          {% ->
                             {if {<= {aref arr i} {aref arr {+ i 1}}}
                                 {i := {+ i 1}}
                                 {ordered := false}}}}]
           in
           ordered}}}
    {array 1 2}
    2})
 "true")

(check-equal?
 (top-interp
  '{{% arr sz ->
       {local [i = 0]
         [ordered = true]
         [while = {% out-guard out-body ->
                     {rocal [while = {% guard body ->
                                        {if {guard}
                                            {local [ignored = {body}]
                                              in
                                              {while guard body}}
                                            0}}]
                            in
                            {while out-guard out-body}}}]
         in
         {local [ignored =
                         {while
                          {% -> {if ordered {<= i {- sz 2}} false}}
                          {% ->
                             {if {<= {aref arr i} {aref arr {+ i 1}}}
                                 {i := {+ i 1}}
                                 {ordered := false}}}}]
           in
           ordered}}}
    {array 2 1}
    2})
 "false")

(check-equal? (check-id ':=) #f)

(check-equal? (check-id 'rocal) #f)

(check-equal? (top-interp '{make-array 3 0}) "#<array>")

(check-equal? (top-interp '{aset! {array 1 2} 1 0}) "#<null>")

(check-exn (regexp (regexp-quote "DRMG: size is too small 0"))
           (lambda () (top-interp '{make-array 0 1})))

(check-exn (regexp (regexp-quote "DRMG: must give values"))
           (lambda () (top-interp '{array})))

(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda () (top-interp '{aref {array 1} 2})))

(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda () (top-interp '{aset! {array 1} 3 2})))

(check-equal? (top-interp '{begin {+ 1 2}}) "3")

(check-equal? (check-id 'if) #f)
(check-equal? (check-id '=) #f)
(check-equal? (check-id 'local) #f)
(check-equal? (check-id '%) #f)
(check-equal? (check-id '->) #f)
(check-equal? (check-id 'in) #f)
(check-equal? (check-id 'hi) #t)
(check-equal? (check-id 'rocal) #f)
(check-equal? (check-id ':=) #f)

(check-equal? (serialize (NumV 3)) "3")
(check-equal? (serialize (BoolV #t)) "true")
(check-equal? (serialize (BoolV #f)) "false")
(check-equal? (serialize (StrV "hello")) "\"hello\"")
(check-equal? (serialize (CloV '() (NumC 3) '())) "#<procedure>")
(check-equal? (serialize (PrimV '+)) "#<primop>")
(check-equal? (serialize (ArrayV 1 1)) "#<array>")
(check-equal? (serialize (NullV)) "#<null>")