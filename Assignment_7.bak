#lang typed/racket

(require typed/rackunit)

;; Finished full implementation of parse and interp with environments.
;; Implemented all primV's and tested with recursive functions.

;; DRMG4 Grammer
;; <expr> ::= <num>
;;         |  <id>
;;         |  <string>
;;         |  { if <expr> <expr> <expr> }
;;         |  { local [<id> = <expr>]* in <expr> }
;;         |  {% <id>* -> <expr> }
;;         |  { <expr> <expr>* }
;; ... id CANNOT be if, =, local, %, ->, in

;; define DRMG4 data types
(define-type ExprC (U numC idC strC ifC lamC appC setC rocalC))
(define-type Value (U numV boolV strV cloV primV arrayV nullV))

;; define Environment-related data types
(struct binding ([name : Symbol] [loc : Natural]))
(define-type Env (Listof binding))

;; ExprC type structs
(struct numC ([n : Real]) #:transparent)
(struct idC ([i : Symbol]) #:transparent)
(struct strC ([s : String]) #:transparent)
(struct ifC ([cond : ExprC] [t : ExprC] [f : ExprC]) #:transparent)
(struct lamC ([args : (Listof idC)] [body : ExprC]) #:transparent)
(struct appC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
(struct setC ([thing : idC] [index : ExprC]) #:transparent) ;; AHHHHHHHHHHHHHH
(struct rocalC ([func : idC] [body : ExprC] [in : ExprC]) #:transparent)


;; Value type structs
(struct numV ([n : Real]) #:transparent)
(struct boolV ([b : Boolean]) #:transparent)
(struct strV ([s : String]) #:transparent)
(struct cloV ([args : (Listof Symbol)] [body : ExprC] [env : Env]) #:transparent)
(struct primV ([op : Symbol] ) #:transparent)
(struct arrayV ([start : Natural] [len : Natural]) #:transparent)
(struct nullV () #:transparent)


(define (make-store [sz : Natural]) : (Vectorof Value)
  (if (< sz 17)
      (error "DRMG: store size is too small")
      (let ([store : (Vectorof Value)
                   (make-vector sz (ann (nullV) Value))])
        (vector-set! store 0 (numV 17))
        (vector-set! store 1 (boolV #t))
        (vector-set! store 2 (boolV #f))
        (vector-set! store 3 (primV '+))
        (vector-set! store 4 (primV '-))
        (vector-set! store 5 (primV '*))
        (vector-set! store 6 (primV '/))
        (vector-set! store 7 (primV '<=))
        (vector-set! store 8 (primV 'substring))
        (vector-set! store 9 (primV 'strlen))
        (vector-set! store 10 (primV 'equal?))
        (vector-set! store 11 (primV 'error))
        (vector-set! store 12 (primV 'make-array))
        (vector-set! store 13 (primV 'array))
        (vector-set! store 14 (primV 'aref))
        (vector-set! store 15 (primV 'aset!))
        (vector-set! store 16 (primV 'begin))
        store)))

(check-exn (regexp (regexp-quote "DRMG: store size is too small"))
           (lambda () (make-store 1)))

;; top environment
;;now we bind each thing to a spot in the store
(define top-env (list
                 (binding 'true 1)
                 (binding 'false 2)
                 (binding '+ 3)
                 (binding '- 4)
                 (binding '* 5)
                 (binding '/ 6)
                 (binding '<= 7)
                 (binding 'substring 8)
                 (binding 'strlen 9)
                 (binding 'equal? 10)
                 (binding 'error 11)
                 (binding 'make-array 12)
                 (binding 'array 13)
                 (binding 'aref 14)
                 (binding 'aset! 15)
                 (binding 'begin 16)))

(define (set-next [store : (Vectorof Value)] [val : Value]) : Void
  ;;if there is no more room in the snack error
  (if (> (+ (numV-n (cast (vector-ref store 0) numV)) 1) (vector-length store)) (error "DRMG: Store ran out of space")
      ;; set the thing at the empty space to be the value we want it to be
      (begin  (vector-set! (cast store (Vectorof Any)) (cast (numV-n (cast (vector-ref store 0) numV)) Integer) val)
              ;; increment the first value
              (vector-set! store 0 (numV (+ (numV-n (cast (vector-ref store 0) numV)) 1))))))

(define error-store (make-store 17))

(check-equal? (vector-ref error-store 0) (numV 17))

(check-exn (regexp (regexp-quote "DRMG: Store ran out of space"))
           (lambda () (set-next error-store (numV 1))))

(define (get-next [store : (Vectorof Value)]) : Natural
  (cast (numV-n (cast (vector-ref store 0) numV)) Natural))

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
    [(equal? id ':=) #f]
    [else #t]))

(check-equal? (check-id 'if) #f)
(check-equal? (check-id '=) #f)
(check-equal? (check-id 'local) #f)
(check-equal? (check-id '%) #f)
(check-equal? (check-id '->) #f)
(check-equal? (check-id 'in) #f)
(check-equal? (check-id 'hi) #t)
(check-equal? (check-id 'rocal) #f)
(check-equal? (check-id ':=) #f)


;; serialize
;; takes in a value from DRMG4 and returns a string
(define (serialize [val : Value]) : String
  (match val
    [(numV n) (format "~v" n)]
    [(boolV b) (if b "true" "false")]
    [(strV s) (format "~v" s)]
    [(cloV _ _ _) "#<procedure>"]
    [(primV _) "#<primop>"]
    [(arrayV _ _) "#<array>"]
    [(nullV) "#<null>"]))

(check-equal? (serialize (numV 3)) "3")
(check-equal? (serialize (boolV #t)) "true")
(check-equal? (serialize (boolV #f)) "false")
(check-equal? (serialize (strV "hello")) "\"hello\"")
(check-equal? (serialize (cloV '() (numC 3) '())) "#<procedure>")
(check-equal? (serialize (primV '+)) "#<primop>")
(check-equal? (serialize (arrayV 1 1)) "#<array>")
(check-equal? (serialize (nullV)) "#<null>")

;; lookup
;; look up binding in current environment
(define (lookup [for : Symbol] [env : Env]) : Integer
  (match env
    ['() (error 'lookup "DRMG: ~e not found" for)]
    [(cons (binding name loc) r)
     (if (check-id name) (cond
                           [(symbol=? for name) loc]
                           [else (lookup for r)])
         (error 'lookup "DRMG: ~e is not a valid name" for))]))

;; extend-env
;; extend current environment to include interpretations of arguments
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
       (cons (binding f-names (cast f-args-loc Nonnegative-Integer))
             (extend-env r-names r-args clo-env store)))]))

;; get-args
;; get all symbols of args from a lamC
(define (get-args [a : (Listof idC)]) : (Listof Symbol)
  (match a
    ['() '()]
    [(cons f r) (cons (idC-i f) (get-args r))]))

;; data?
;; predicate for if a given value contains data or not
(define (data? [v : Value])
  (match v
    [(numV _) #t]
    [(strV _) #t]
    [(boolV _) #t]
    [_ #f]))

;; apply-op
;; apply the primitive operations to given values
(define (apply-op [op : Symbol] [vals : (Listof Value)] [store : (Vectorof Value)]) : Value
  (match* (op vals)
    [('+ (list (numV a) (numV b))) (numV (+ a b))]
    [('- (list (numV a) (numV b))) (numV (- a b))]
    [('* (list (numV a) (numV b))) (numV (* a b))]
    [('/ (list (numV a) (numV b)))
     (if (= b 0)
         (error 'apply-op "DRMG: cannot divide ~e by 0" a)
         (numV (/ a b)))]
    [('<= (list (numV a) (numV b))) (boolV (<= a b))]
    [('substring
      (list (strV s) (numV (? natural? start)) (numV (? natural? stop))))
     (if (<= 0 start stop (string-length s))
         (strV (substring s start stop))
         (error 'apply-op "DRMG: invalid use of substring"))]
    [('strlen (list (strV s))) (numV (string-length s))]
    [('equal? (list a b)) (if (and (data? a) (data? b))
                              (boolV (equal? a b))
                              (boolV #f))]
    [('error (list v)) (error 'apply-op "DRMG: user-error in ~e" (serialize v))]
    [('make-array (list (numV (? real? sz)) val))
     (if (< sz 1) (error 'apply-op "DRMG: size is too small ~e" sz)
         (begin
           (for ([i (in-range sz)])
             (set-next store val)) 
           (arrayV (cast (- (get-next store) sz) Natural) (cast sz Natural))))]
    [('array (list vals ...)) (if (< (length vals) 1)
                                  (error 'apply-op "DRMG: must give values") ;;this is a bad error message
                                  (begin
                                    (for ([v vals])
                                      (set-next store v))
                                    (arrayV (cast (- (get-next store) (length vals)) Natural) (length vals))))]
    [('aref (list (arrayV start len)
                  (numV (? exact-nonnegative-integer? index))))
     (if (or (>= index len) (< len 0))
         (error 'apply-op "DRMG: index out of bounds")
         (vector-ref store (+ start index)))]
    [('aset! (list (arrayV start len)
                   (numV (? exact-nonnegative-integer? index))
                   val))
     (if (>= index len)
         (error 'apply-op "DRMG: index out of bounds")
         (begin
           (vector-set! store (+ start index) val)
           (nullV)))]
    [('begin (list params ...)) (last (cast params (Listof Value)))] 
    [(o v)
     (define vals : (Listof String)
       (for/list ([i v])
         (serialize i)))
     (error 'apply-op "DRMG: invalid use of ~e on ~e" o vals)]))


;; parse
;;parse without checking 4 duplicates
(define (parse [s : Sexp]) : ExprC
  (match s
    ;; if
    [(list 'if con ift iff) (ifC (parse con) (parse ift) (parse iff))]
    ;; numC
    [(? real? n) (numC n)]
    ;; idC
    [(? symbol? sym) (if (check-id sym) (idC sym)
                         (error "DRMG4: Invalid id name" s))]
    ;;StrC
    [(? string? str) (strC str)]
    ;;lamC
    ;;(struct lamC ([args : (Listof idC)] [body : ExprC]) #:transparent)
    [(list '% args ... '-> body)
     (let ([parsed-args (for/list : (Listof idC)
                          ([arg (cast args (Listof Sexp))])
                          (if (idC? (parse arg))
                              (cast (parse arg) idC)
                              (error "DRMG4: wrong type")
                              )

                          )])
       (if (equal? (length (remove-duplicates parsed-args))
                   (length parsed-args))
           (lamC parsed-args (parse body))
           (error "DRMG4: duplicate variables")))]
    ;;local
    [(list 'local args ... 'in body)
     (let* ([arg-list (cast args (Listof (Listof Sexp)))]
            [params (for/list : (Listof idC) 
                      ([arg arg-list])
                      (if (and (= (length arg) 3) (equal? (second arg) '=))
                          ;; has to have 3 elements and the second must be =
                          (cast (parse (first arg)) idC)
                          ;; the first is the idC, the x in x = 3
                          (error 'parse "DRMG4: Syntax error on input")))])
       (if (equal? (length (remove-duplicates params))
                   (length params))
           (appC (lamC params (parse body))
                 (for/list : (Listof ExprC)
                   ([arg arg-list])
                   (parse (third arg))))
           (error 'parse "DRMG4: duplicate variables")))]
    ;;rocal
    [(list 'rocal (list (? symbol? func) '=  body) 'in in)
     (rocalC (idC func) (parse body) (parse in))]
    ;; setC mutation
    [(list (? symbol? sym) ':= index) (setC (idC sym) (parse index))]
    ;;appC
    [(list fun args ...) (appC (parse fun)
                               (for/list ([arg (in-list args)])
                                 (parse arg)))]
    ;; improper syntax
    [e (error "DRMG4: Syntax error on input" e)]))

;; interp
;; interperates provided abstact sytax trees in the form of ExprC's into values
(define (interp [exp : ExprC] [env : Env] [store : (Vectorof Value)]) : Value
  (match exp
    ;; numC
    [(numC n) (numV n)]
    ;; strC
    [(strC s) (strV s)]
    ;; idC 
    [(idC i) (vector-ref store (lookup i env))]
    ;; lamC
    [(lamC a b) (cloV (get-args a) b env)]
    ;;setC
    [(setC sym loc)
     (begin
       (vector-set! store
                    (lookup (idC-i sym) env)
                    (interp loc env store))
       (nullV))] ;;????????
    ;; appC
    [(appC f as)
     (define vals : (Listof Value)
       (for/list ([a as])
         (interp a env store))) 
     (match (interp f env store)
       [(cloV syms body clo-env)
        ;; interp body w extened env
        (interp body
                ;; extend current env with interpretations of args
                (extend-env syms vals clo-env store)
                store)]
       [(primV op) (apply-op op vals store)]
       [other (error 'interp "DRMG: ~e must be a valid function" (serialize other))])]
    ;; ifC
    [(ifC c t f)
     (match (interp c env store)
       [(boolV #t) (interp t env store)]
       [(boolV #f) (interp f env store)]
       [other (error 'interp "DRMG: ~e must evaluate to a boolean value"
                     (serialize other))])]
    [(rocalC f b in)
     (begin  (define f-loc (get-next store))
             (set-next store (strV "bogus"))
             (define new-env (cons (binding (idC-i f) f-loc) env))
             (vector-set! store f-loc (interp b new-env store))
             (interp in new-env store))]
    ))

;; top-interp
;; calls parse and interp on a given program
;; returns a string of the included ExprC's and the final result
(define (top-interp [s : Sexp] [mem : Natural]) : String
  (serialize (interp (parse s) top-env (make-store mem))))

;;all the tests are broken now bc they need a store... YAY
(check-equal? (top-interp '{local
                             [fact = {% self n -> {if {<= n 0}
                                                      1
                                                      {* {self self {- n 1}} n}}}]
                             in
                             {fact fact 12}} 1000) "479001600")

(check-equal? (top-interp '{strlen "hello"} 1000) "5")

(check-equal? (top-interp '{substring "hello" 0 4} 1000) "\"hell\"")

(define test-store (make-store 1000))

(check-equal? (interp (numC 3) top-env test-store) (numV 3))
(check-equal? (interp (strC "hello") top-env test-store) (strV "hello"))
(check-equal? (interp (ifC (appC (idC '<=) (list (numC 2) (numC 3)))
                           (numC 2) (numC 3)) top-env test-store) (numV 2))
(check-equal? (interp (ifC (appC (idC '<=) (list (numC 3) (numC 2)))
                           (numC 2) (numC 3)) top-env test-store) (numV 3))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '+) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env test-store) (numV 3))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '-) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env test-store) (numV 1))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '*) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env test-store) (numV 2))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '/) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env test-store) (numV 2))
(check-equal? (interp (appC (idC 'equal?) (list (numC 2) (strC "hi"))) top-env test-store)
              (boolV #f))
(check-equal? (interp (appC (idC 'equal?) (list (numC 2) (numC 2))) top-env test-store)
              (boolV #t))
(check-equal? (interp (appC (idC 'equal?) (list
                                           (appC (idC '<=) (list (numC 2) (numC 3)))
                                           (numC 2))) top-env test-store) (boolV #f))
(check-equal? (interp (appC (idC 'equal?) (list (lamC (list (idC 'x))
                                                      (appC (idC '/) (list (numC 2) (idC 'x))))
                                                (numC 2))) top-env test-store) (boolV #f))
(check-exn (regexp (regexp-quote "DRMG: cannot divide 2 by 0"))
           (lambda () (interp (appC (lamC (list (idC 'x))
                                          (appC (idC '/) (list (numC 2) (idC 'x))))
                                    (list (numC 0))) top-env test-store)))
(check-equal? (interp (appC (idC 'strlen) (list (strC "hello"))) top-env test-store) (numV 5))
(check-equal? (interp
               (appC (idC 'substring) (list (strC "hello") (numC 0) (numC 4)))
               top-env test-store) (strV "hell"))
(check-exn (regexp (regexp-quote "DRMG: invalid use of substring"))
           (lambda () (interp
                       (appC (idC 'substring) (list (strC "hello") (numC 0) (numC 7)))
                       top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: invalid use of 'strlen on '(\"2\")"))
           (lambda () (interp
                       (appC (idC 'strlen) (list (numC 2)))
                       top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: \"1\" must evaluate to a boolean value"))
           (lambda () (interp (ifC (appC (idC '/) (list (numC 2) (numC 2)))
                                   (numC 2)
                                   (numC 1)) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: \"true\" must be a valid function"))
           (lambda () (interp (appC (idC 'true) (list (numC 2) (numC 2))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: 'hi not found"))
           (lambda () (interp (appC (idC '-) (list (numC 3) (idC 'hi))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: 'local is not a valid name"))
           (lambda () (interp (appC (lamC (list (idC 'local))
                                          (appC (idC '+) (list (numC 2) (idC 'local))))
                                    (list (numC 1))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: '(\"2\") must have associated names"))
           (lambda () (interp (appC (lamC (list (idC 'x))
                                          (appC (idC '+) (list (numC 2) (idC 'x))))
                                    (list (numC 1) (numC 2))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: '(y) must have associated values"))
           (lambda () (interp (appC (lamC (list (idC 'x) (idC 'y))
                                          (appC (idC '+) (list (idC 'x) (idC 'y))))
                                    (list (numC 1))) top-env test-store)))
(check-exn (regexp (regexp-quote "DRMG: user-error in \"1\""))
           (lambda () (interp (appC (idC 'error) (list (numC 1))) top-env test-store)))

;; '{{% a -> {a 1 2}} {% a b -> {+ a b}}}
(define tree (appC (lamC (list (idC 'a)) (appC (idC 'a) (list (numC 1) (numC 2))))
                   (list (lamC (list (idC 'a) (idC 'b)) (appC (idC '+) (list (idC 'a) (idC 'b)))))))
(check-equal? (interp tree top-env test-store) (numV 3))

#; '{local
      [fact = {% self n -> {if {<= n 0}
                               1
                               {* {self self {- n 1}} n}}}]
      in
      {fact fact 12}}
(define recurs (appC (lamC (list (idC 'fact))
                           (appC (idC 'fact)
                                 (list (idC 'fact) (numC 12))))
                     (list (lamC (list (idC 'self) (idC 'n))
                                 (ifC (appC (idC '<=) (list (idC 'n) (numC 0)))
                                      (numC 1)
                                      (appC (idC '*)
                                            (list (appC (idC 'self)
                                                        (list (idC 'self)
                                                              (appC (idC '-)
                                                                    (list (idC 'n) (numC 1)))))
                                                  (idC 'n))))))))
(check-equal? (interp recurs top-env test-store) (numV 479001600))

;; tests for parse

;;numC check
(check-equal? (parse 1) (numC 1))
;;idC check
(check-equal? (parse 'b) (idC 'b))
;;ifC check
(check-equal? (parse '{if {<= 10 0}
                          1
                          0})
              (ifC (appC (idC '<=) (list (numC 10) (numC 0) )) (numC 1) (numC 0)))
;;strC check
(check-equal? (parse "string") (strC "string"))
;;lamC check
;;(struct lamC ([args : (Listof idC)] [body : ExprC]) #:transparent)
(check-equal? (parse '{% x -> {+ x 4}}) (lamC (list (idC 'x)) (appC (idC '+) (list (idC 'x) (numC 4)))))
;;test local
#;{local
    [z = {+ 9 14}]
    [y = 98]
    in
    {+ z y}}
;;(struct appC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
(check-equal? (parse '{local
                        [z = {+ 9 14}]
                        [y = 98]
                        in
                        {+ z y}})
              (appC (lamC (list (idC 'z) (idC 'y)) (appC (idC '+) (list (idC 'z) (idC 'y))))
                    (list (appC (idC '+) (list (numC 9) (numC 14))) (numC 98))))

(check-exn (regexp (regexp-quote "DRMG4: Invalid id name 'if"))
           (lambda () (parse '{% if -> {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG4: wrong type")) 
           (lambda () (parse '{% 1 2 3 -> {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG4: duplicate variables"))
           (lambda () (parse '{% x x -> {+ x 4}})))
 
(check-exn (regexp (regexp-quote "DRMG4: Syntax error on input"))
           (lambda () (parse '{local [z] in {+ x 4}})))

(check-exn (regexp (regexp-quote "DRMG4: Syntax error on input"))
           (lambda () (parse '{local [z + f] [y = 1] in {+ x y}})))
(check-exn (regexp (regexp-quote "DRMG4: duplicate variables"))
           (lambda () (parse '{local [z = 1] [z = 1] [y = 1] in {+ x y}})))
 
(check-exn (regexp (regexp-quote "DRMG4: Syntax error on input '()"))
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
;; def in-order(arr, sz):
;;  i = 0
;;  while (i <= sz - 2):
;;    if (arr[i] <= arr[i+1]):
;;      i++
;;   else:
;;      return false
;;  return true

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
    2}
  1000)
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
    2}
  1000)
 "false")

(check-equal? (check-id ':=) #f)

(check-equal? (check-id 'rocal) #f)

(check-equal? (top-interp '{make-array 3 0} 100) "#<array>")

(check-equal? (top-interp '{aset! {array 1 2} 1 0} 100) "#<null>")

(check-exn (regexp (regexp-quote "DRMG: size is too small 0"))
           (lambda () (top-interp '{make-array 0 1} 100)))

(check-exn (regexp (regexp-quote "DRMG: must give values"))
           (lambda () (top-interp '{array} 100)))

(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda () (top-interp '{aref {array 1} 2} 100)))

(check-exn (regexp (regexp-quote "DRMG: index out of bounds"))
           (lambda () (top-interp '{aset! {array 1} 3 2} 100)))

(check-equal? (top-interp '{begin {+ 1 2}} 100) "3") 