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
(define-type ExprC (U numC idC strC ifC lamC appC))
(define-type Value (U numV boolV strV cloV primV))

;; define Environment-related data types
(struct binding ([name : Symbol] [val : Value]))
(define-type Env (Listof binding))

;; ExprC type structs
(struct numC ([n : Real]) #:transparent)
(struct idC ([i : Symbol]) #:transparent)
(struct strC ([s : String]) #:transparent)
(struct ifC ([cond : ExprC] [t : ExprC] [f : ExprC]) #:transparent)
(struct lamC ([args : (Listof idC)] [body : ExprC]) #:transparent)
(struct appC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)

;; Value type structs
(struct numV ([n : Real]) #:transparent)
(struct boolV ([b : Boolean]) #:transparent)
(struct strV ([s : String]) #:transparent)
(struct cloV ([args : (Listof Symbol)] [body : ExprC] [env : Env]) #:transparent)
(struct primV ([op : Symbol] ) #:transparent)

;; top environment
(define top-env (list
                 (binding 'true (boolV #t))
                 (binding 'false (boolV #f))
                 (binding '+ (primV '+))
                 (binding '- (primV '-))
                 (binding '* (primV '*))
                 (binding '/ (primV '/))
                 (binding '<= (primV '<=))
                 (binding 'substring (primV 'substring))
                 (binding 'strlen (primV 'strlen))
                 (binding 'equal? (primV 'equal?))
                 (binding 'error (primV 'error))
                 (binding 'println (primV 'println))
                 (binding 'read-num (primV 'read-num))
                 (binding 'read-str (primV 'read-str))
                 (binding 'begin (primV 'begin))
                 (binding '++ (primV '++))))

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
    [else #t]))

(check-equal? (check-id 'if) #f)
(check-equal? (check-id '=) #f)
(check-equal? (check-id 'local) #f)
(check-equal? (check-id '%) #f)
(check-equal? (check-id '->) #f)
(check-equal? (check-id 'in) #f)
(check-equal? (check-id 'hi) #t)

;; serialize
;; takes in a value from DRMG4 and returns a string
(define (serialize [val : Value]) : String
  (match val
    [(numV n) (format "~v" n)]
    [(boolV b) (if b "true" "false")]
    [(strV s) (format "~v" s)]
    [(cloV _ _ _) "#<procedure>"]
    [(primV _) "#<primop>"]))

(check-equal? (serialize (numV 3)) "3")
(check-equal? (serialize (boolV #t)) "true")
(check-equal? (serialize (boolV #f)) "false")
(check-equal? (serialize (strV "hello")) "\"hello\"")
(check-equal? (serialize (cloV '() (numC 3) '())) "#<procedure>")
(check-equal? (serialize (primV '+)) "#<primop>")

;; lookup
;; look up binding in current environment
(define (lookup [for : Symbol] [env : Env]) : Value
  (match env
    ['() (error 'lookup "DRMG: ~e not found" for)]
    [(cons (binding name val) r)
     (if (check-id name) (cond
                           [(symbol=? for name) val]
                           [else (lookup for r)])
         (error 'lookup "DRMG: ~e is not a valid name" for))]))

;; extend-env
;; extend current environment to include interpretations of arguments
(define (extend-env [a-names : (Listof Symbol)] [args : (Listof Value)] [clo-env : Env]) : Env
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
     (cons (binding f-names f-args)
           (extend-env r-names r-args clo-env))]))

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
(define (apply-op [op : Symbol] [vals : (Listof Value)]) : Value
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
    [('println (list (strV s))) (begin (displayln s)
                                (boolV #t))] ;;IS THERE A WAY TO SET THE RETURN VALUE TO BE ANY???
    [('read-num '()) (begin (display "> ")
                     (flush-output)
                     (define n (read-line))
                     (if (real? n) (numV n) (error 'apply-op "DRMG: read-num requires a real number")))]
    [('read-str '()) (begin (display "> ")
                     (flush-output)
                     (define s (read-line))
                     (if (string? s) (strV s) (strV "")))]
    [('begin (list params ...)) (last (cast (for/list : (Listof Any) ([p : ExprC (cast params (Listof ExprC))])
                                    (interp p top-env)) (Listof Value)))]
    [('++ a b ...) ];;CODE THAT NEEDS FIXING RIGHT HERE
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
    #;{local
        [z = {+ 9 14}]
        [y = 98]
        in
        {+ z y}}
    #;{{% z y -> {+ z y}}
       {+ 9 14}
       98}
    ;;(struct appC ([func : ExprC] [args : (Listof ExprC)]) #:transparent)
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
    ;;appC
    [(list fun args ...) (appC (parse fun)
                               (for/list ([arg (in-list args)])
                                 (parse arg)))]
    ;; improper syntax
    [e (error "DRMG4: Syntax error on input" e)]))

;; interp
;; interperates provided abstact sytax trees in the form of ExprC's into values
(define (interp [exp : ExprC] [env : Env]) : Value
  (match exp
    ;; numC
    [(numC n) (numV n)]
    ;; strC
    [(strC s) (strV s)]
    ;; idC 
    [(idC i) (lookup i env)]
    ;; lamC
    [(lamC a b) (cloV (get-args a) b env)]
    ;; appC
    [(appC f as)
     (define vals : (Listof Value)
       (for/list ([a as])
         (interp a env))) 
     (match (interp f env)
       [(cloV syms body clo-env)
        ;; interp body w extened env
        (interp body
                ;; extend current env with interpretations of args
                (extend-env syms vals clo-env))]
       [(primV op) (apply-op op vals)]
       [other (error 'interp "DRMG: ~e must be a valid function" (serialize other))])]
    ;; ifC
    [(ifC c t f)
     (match (interp c env)
       [(boolV #t) (interp t env)]
       [(boolV #f) (interp f env)]
       [other (error 'interp "DRMG: ~e must evaluate to a boolean value"
                     (serialize other))])]))

;; top-interp
;; calls parse and interp on a given program
;; returns a string of the included ExprC's and the final result
(define (top-interp [s : Sexp]) : String
  (serialize (interp (parse s) top-env)))

(check-equal? (top-interp '{local
                             [fact = {% self n -> {if {<= n 0}
                                                      1
                                                      {* {self self {- n 1}} n}}}]
                             in
                             {fact fact 12}}) "479001600")

(check-equal? (top-interp '{strlen "hello"}) "5")

(check-equal? (top-interp '{substring "hello" 0 4}) "\"hell\"")

(check-equal? (interp (numC 3) top-env) (numV 3))
(check-equal? (interp (strC "hello") top-env) (strV "hello"))
(check-equal? (interp (ifC (appC (idC '<=) (list (numC 2) (numC 3)))
                           (numC 2) (numC 3)) top-env) (numV 2))
(check-equal? (interp (ifC (appC (idC '<=) (list (numC 3) (numC 2)))
                           (numC 2) (numC 3)) top-env) (numV 3))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '+) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env) (numV 3))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '-) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env) (numV 1))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '*) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env) (numV 2))
(check-equal? (interp (appC (lamC (list (idC 'x))
                                  (appC (idC '/) (list (numC 2) (idC 'x))))
                            (list (numC 1))) top-env) (numV 2))
(check-equal? (interp (appC (idC 'equal?) (list (numC 2) (strC "hi"))) top-env)
              (boolV #f))
(check-equal? (interp (appC (idC 'equal?) (list (numC 2) (numC 2))) top-env)
              (boolV #t))
(check-equal? (interp (appC (idC 'equal?) (list
                                           (appC (idC '<=) (list (numC 2) (numC 3)))
                                           (numC 2))) top-env) (boolV #f))
(check-equal? (interp (appC (idC 'equal?) (list (lamC (list (idC 'x))
                                                      (appC (idC '/) (list (numC 2) (idC 'x))))
                                                (numC 2))) top-env) (boolV #f))
(check-exn (regexp (regexp-quote "DRMG: cannot divide 2 by 0"))
           (lambda () (interp (appC (lamC (list (idC 'x))
                                          (appC (idC '/) (list (numC 2) (idC 'x))))
                                    (list (numC 0))) top-env)))
(check-equal? (interp (appC (idC 'strlen) (list (strC "hello"))) top-env) (numV 5))
(check-equal? (interp
               (appC (idC 'substring) (list (strC "hello") (numC 0) (numC 4)))
               top-env) (strV "hell"))
(check-exn (regexp (regexp-quote "DRMG: invalid use of substring"))
           (lambda () (interp
                       (appC (idC 'substring) (list (strC "hello") (numC 0) (numC 7)))
                       top-env)))
(check-exn (regexp (regexp-quote "DRMG: invalid use of 'strlen on '(\"2\")"))
           (lambda () (interp
                       (appC (idC 'strlen) (list (numC 2)))
                       top-env)))
(check-exn (regexp (regexp-quote "DRMG: \"1\" must evaluate to a boolean value"))
           (lambda () (interp (ifC (appC (idC '/) (list (numC 2) (numC 2)))
                                   (numC 2)
                                   (numC 1)) top-env)))
(check-exn (regexp (regexp-quote "DRMG: \"true\" must be a valid function"))
           (lambda () (interp (appC (idC 'true) (list (numC 2) (numC 2))) top-env)))
(check-exn (regexp (regexp-quote "DRMG: 'hi not found"))
           (lambda () (interp (appC (idC '-) (list (numC 3) (idC 'hi))) top-env)))
(check-exn (regexp (regexp-quote "DRMG: 'local is not a valid name"))
           (lambda () (interp (appC (lamC (list (idC 'local))
                                          (appC (idC '+) (list (numC 2) (idC 'local))))
                                    (list (numC 1))) top-env)))
(check-exn (regexp (regexp-quote "DRMG: '(\"2\") must have associated names"))
           (lambda () (interp (appC (lamC (list (idC 'x))
                                          (appC (idC '+) (list (numC 2) (idC 'x))))
                                    (list (numC 1) (numC 2))) top-env)))
(check-exn (regexp (regexp-quote "DRMG: '(y) must have associated values"))
           (lambda () (interp (appC (lamC (list (idC 'x) (idC 'y))
                                          (appC (idC '+) (list (idC 'x) (idC 'y))))
                                    (list (numC 1))) top-env)))
(check-exn (regexp (regexp-quote "DRMG: user-error in \"1\""))
           (lambda () (interp (appC (idC 'error) (list (numC 1))) top-env)))

;; '{{% a -> {a 1 2}} {% a b -> {+ a b}}}
(define tree (appC (lamC (list (idC 'a)) (appC (idC 'a) (list (numC 1) (numC 2))))
                   (list (lamC (list (idC 'a) (idC 'b)) (appC (idC '+) (list (idC 'a) (idC 'b)))))))
(check-equal? (interp tree top-env) (numV 3))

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
(check-equal? (interp recurs top-env) (numV 479001600))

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
           (lambda () (parse '{% 'if -> {+ x 4}})))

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

;; Assignment 5 program
;; Bill Splitter & Tip Calculator

(define example-program
  '{begin {println "Welcome to your payment helper!"}
          {println "Need to split a bill?
Don't want to do the math for calculating a tip?
Don't stress, we've got you covered."}
          {println "Enter the total bill amount as a number (e.g., 23 for $23.00)"}
          {local [bill = {read-num}]
            in
            {println "Enter the percentage you want to tip (e.g., 15 for 15%)"}
            {local [tip-percent = {read-num}]
              in
              {println "Enter the number of people splitting the bill"}
              {local [ppl = {read-num}]
                     [tip = {* bill {/ tip-percent 100}}]
                in
                {println {++ "The total amount of the tip is: $" tip}}
                {local [bill-w-tip = {+ bill tip}]
                  in
                  {println {++ "The total cost of the bill with the tip is: $" bill-w-tip}}
                  {local [cost-per-person = {/ bill-w-tip ppl}]
                    in
                    {println {++ "The cost per person amounts to: $" cost-per-person}}}}}}}})

(top-interp example-program)