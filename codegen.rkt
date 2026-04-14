
#lang nanopass

(require "plait.rkt"
         "simplify.rkt")

(provide (all-defined-out))

; I'm basically treating the simplified Plait prog
; as the ML Intermediate Representation since it is so similar.

;; I also made very little effort to format the outputted code better, but this
;; is not too hard to improve

;; TODO: Fixes needed
;DONE     ;;   - Symbol type doesn't exist in ML, might need runtime handling
;DONE     ;;   - capitalization rules: types must be lowercase, variants uppercase, fields lowercase
;DONE     ;;   - calling a type constructor should now be a record
;DONE     ;;        - predicate functions and field accessor functions
          ;;;  - hash table support.
          ;;;  - list support 
(define-pass CodeGen : IR (ir) -> * ()
  (definitions
    (define out '())
    (define (emit code)
      (set! out (cons code out)))

    (define (append+spaces l)
      (foldl (lambda (x acc) (string-append acc "'" x " "))
             "" l))

    (define vname->record (make-hash))

    (define (store-vname vname fields)
      (hash-set! vname->record vname fields))

    (define (use-record vname ids)
      (if (hash-has-key? vname->record vname)
          (let* ([fields (hash-ref vname->record vname)]
                 [assocs (for/list ([f fields] [id ids]) (list f id))]
                 [r (foldl (lambda (x acc)
                             (let ([f (symbol->string (first x))]
                                   [id (symbol->string (second x))])
                               (string-append acc " " f "=" id " ; ")))
                           "{" assocs)]
                 [record (if (equal? r "{") ""
                             (string-append (substring r 0
                                                       (- (string-length r) 1))
                                            "}"))])
            record)
          (error 'runtime "missing variant name")))

    (define (use-record-exprs vname exprs)
      (let ([fields (hash-ref vname->record vname)]
            [emit-key-expr (lambda (k e)
                             (emit (string-append (symbol->string k) " ="))
                             (Expr e)
                             (emit " ; "))])
        (emit "{")
        (map emit-key-expr fields exprs)
        (emit "}")))

    ;; TODO: This will break if there are weird types in the
    ;; field def
    ;; This emits a variant type, which is either a variant type with
    ;; no fields, or a variant type with a record field. 
    (define (emit-variant-def vname fname* typ*)
      (let* ([_ (store-vname vname fname*)]
             [assocs (for/list ([f fname*] [t typ*]) (list f t))]
             [r (foldl (lambda (x acc)
                         (let ([f (symbol->string (first x))]
                               [t (symbol->string (second x))])
                           (string-append acc " " f " : " t " ;")))
                       "{"
                       assocs)]
             [record (if (equal? r "{") ""
                         (string-append (substring r 0
                                                   (- (string-length r) 1))
                                        "}"))]
             [vname (symbol->string vname)])
        (if (equal? record "")
            (emit (string-append "| " vname))
            (emit (string-append "| " vname " of " record))))))
  
  (Program : Program (ir) -> * () 
           [(,elem* ...) (map ProgElem elem*)])
  (ProgElem : ProgElem (ir) -> * ()
            [,def     (Definition def)]
            [,expr    (Expr expr)])
  
  (Definition : Definition (ir) -> * ()
    ; Function definition 
    [(define (,x0 ,id/typ* ...) ,expr)
     (let* ([params (map Id/Type id/typ*)]
            [paramStr (foldr (lambda (x acc)
                               (string-append (symbol->string x) " " acc))
                             "" params)])
       (emit (string-append "let rec " (symbol->string x0) " " paramStr "="))
       (Expr expr))]
    ; Variable definition 
    [(define ,x ,expr)
     (emit (string-append "let " (symbol->string x) " ="))
     (Expr expr)]
    ; Type definition 
    [(define-type ,tyid/abs (,vvar* (,x1* ,: ,typ*) ...) ...)
     (let* ([id+args (TyId/Abs tyid/abs)]
            [id (if (list? id+args)
                    (symbol->string (first id+args))
                    (symbol->string id+args))]
            [args (if (list? id+args)
                      (map symbol->string (rest tyid/abs))
                      empty)])
       (emit (string-append "type " (append+spaces args) id " ="))
       (map emit-variant-def vvar* x1* typ*))])

  ; TODO: Lines will be all messed up for most Expr. Need a better way to emit
  ; code. 
  (Expr : Expr (ir) -> * ()
        ; Variable 
        [,x
         (emit (symbol->string x))]
        ; Constant
        ; Number -> float
        ; string surrounded w/ quotes 
        ; #t -> true
        ; #f -> false
        ; 'empty -> [] 
        [,c
         (cond
           [(number? c)
            (let ([strNum (number->string c)])
              (emit (if (string-contains? strNum ".")
                        strNum
                        (string-append strNum "."))))]
           [(boolean? c)
            (emit (if c
                      "true"
                      "false"))]
           [(string? c)
            (emit (string-append "\"" c "\""))]
           [(equal? 'empty c)
            (emit "[]")])]
           
        ; Symbol (now a char in ML) 
        [,sym
         (emit (string-append "'" (Symbol->String sym) "'"))]
        ; Lambda
        [,lam
         (Lambda lam)]
        ; ML Match 
        [(type-case ,tyid/abs ,e0
                    ((,id0 ,id* ...) ,e) ...)
         (let ([match-case (lambda (vname ids e)
                             (let ([record (use-record vname ids)])
                               (emit (string-append "| " (symbol->string vname)
                                                    " " record " -> "))
                               (Expr e)))])
         (emit "(match")
         (Expr e0)
         (emit "with")
         (map match-case id0 id* e)
         (emit ")"))]
        ; Accessor function
        [(accessor ,id0 ,id1 ,x)
         (emit (string-append "(match " (symbol->string id0) " with "
                              (symbol->string id1) " {" (symbol->string x) "} -> "
                              (symbol->string x) " | _ -> raise (Failure \"\"))"))]
        ; Predicate function
        [(predicate ,id0 ,id1)
         (emit (string-append "(match " (symbol->string id0) " with "
                              (symbol->string id1) " _ -> true | _ -> false)"))]
        ; if-then-else
        [(if ,e0 ,e1 ,e2)
         (emit "if")
         (Expr e0)
         (emit "then")
         (Expr e1)
         (emit "else")
         (Expr e2)]
        ; let
        [(let (,x ,e) ,body)
         (emit (string-append "let " (symbol->string x) " ="))
         (Expr e)
         (emit "in")
         (Expr body)]
        ; letrec
        [(letrec (,x ,e) ,body)
         (emit (string-append "let rec " (symbol->string x) " ="))
         (Expr e)
         (emit "in")
         (Expr body)]
        ; Primop function call
        [(,fun ,e* ...)
         (guard (primop? fun))
         (emit "(")
         (Expr (first e*))
         (cond
           [(equal? fun 'equal?)
            (emit " = ")]
           ;; TODO: This needs to be n-ary 
           [(equal? fun 'and)
            (emit " && ")]
           [(equal? fun '+)
            (emit " +. ")]
           [(equal? fun '-)
            (emit " -. ")]
           [(equal? fun '*)
            (emit " *. ")]
           [(equal? fun '/)
            (emit " /. ")]
           
           [else (emit "TODO_IMPLEMENT_THIS")])
         (Expr (second e*))
         (emit ")")]
        ; variable function call
        [(,fun ,e* ...)
         (guard (var? fun))
         (if (or (empty? e*) (hash-has-key? vname->record fun))
             (begin
               (emit (string-append "(" (symbol->string fun)))
               (use-record-exprs fun e*)
               (emit ")"))
             (begin 
               (emit (string-append "(" (symbol->string fun)))
               (map Expr e*)
               (emit ")")))]

        ; other function call
        [(,fun ,e* ...)
         (emit "(")
         (Expr fun)
         (map Expr e*)
         (emit ")")]
        ; Top-level type declarations can be ignored in codegen 
        [(type-dec ,fun ,e* ...) (emit "")]
        ; exception
        [(error ,sym ,e)
         (emit (string-append "raise (Failure " "\"" (Symbol->String sym)
                              "\")"))]
        ; test
        [(test ,e0 ,e1)
         (error 'implementme "")]
        ; test exception
        [(test/exn ,e0 ,e1)
         (error 'implementme "")])

  (Lambda : Lambda (ir) -> * ()
          [(lambda (,id/typ* ...) ,body)
           (let* ([args (map Id/Type id/typ*)]
                  [argsStr (foldr (lambda (x acc)
                                    (string-append (symbol->string x) " " acc))
                                  "" args)])
             (emit (string-append "(fun " argsStr "-> "))
             (Expr body)
             (emit ")"))])

  (Id/Type : Id/Type (ir) -> * ()
           [,id           id]
           [(,x ,: ,typ)  x])
  
  ;; Returns either the type id, or the list of the type id followed
  ;; by the type args 
  (TyId/Abs : TyId/Abs (ir) -> * ()
            [,tyvar tyvar]
            [(,tyvar ,tyid/abs* ...)
             `(,tyvar ,(TyId/Abs tyid/abs*) ...)])

  (Symbol->String : Symbol (ir) -> * ()
                  [(quote ,x) (symbol->string x)])

  (begin (Program ir)
         (reverse out)))

  
    
