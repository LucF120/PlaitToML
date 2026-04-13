
#lang nanopass

(require "simplify.rkt")

(provide (all-defined-out))

(define-pass CodeGen : Plait4 (ir) -> * ()
  (definitions
    (define out '())
    (define (emit code)
      (set! out (cons code out)))

    (define (append+spaces l)
      (foldl (lambda (x acc) (string-append acc "'" x " "))
             "" l))

    ;; TODO: This will break if there are weird types in the
    ;; field def
    (define (emit-variant-def vname fname* typ*)
      (let* ([assocs (for/list ([f fname*] [t typ*]) (list f t))]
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
            [paramStr (foldr (lambda (x acc) (string-append x " " acc))
                             "" params)])
       (emit "let rec " (symbol->string x0) " " paramStr "=")
       (Expr expr))]
    ; Variable definition 
    [(define ,x ,expr)
     (emit "let " (symbol->string x) " =")
     (Expr expr)]
    ; Type definition 
    [(define-type ,tyid/abs (,x0* (,x1* ,: ,typ*) ...) ...)
     (let* ([id+args (TyId/Abs tyid/abs)]
            [id (if (list? id+args)
                    (symbol->string (first id+args))
                    (symbol->string id+args))]
            [args (if (list? id+args)
                      (map symbol->string (rest tyid/abs))
                      empty)])
       (emit (string-append "type " (append+spaces args) id " ="))
       (map emit-variant-def x0* x1* typ*))])

  (Expr : Expr (ir) -> * ()
        ; Variable 
        [,x
         (error 'implementme "")]
        ; Constant 
        [,c
         (error 'implementme "")]
        ; Lambda 
        [,lam
         (Lambda lam)]
        ; Top-level type declarations can be ignored in codegen 
        [,id/typ '()]
        ; ML Match 
        [(type-case ,tyid/abs ,e0
                    ((,id0 ,id* ...) ,e) ...)
         (error 'implementme "")]
        ; if-then-else
        [(if ,e0 ,e1 ,e2)
         (error 'implementme "")]
        ; let
        [(let (,x ,e) ,body)
         (error 'implementme "")]
        ; letrec
        [(letrec (,x ,e) ,body)
         (error 'implementme "")]
        ; function call
        [(,fun ,e* ...)
         (error 'implementme "")]
        ; exception
        [(error ,sym ,e)
         (error 'implementme "")]
        ; test
        [(test ,e0 ,e1)
         (error 'implementme "")]
        ; test exception
        [(test/exn ,e0 ,e1)
         (error 'implementme "")])

  (Lambda : Lambda (ir) -> * ()
          [(lambda (,id/typ* ...) ,body)
           (error 'implementme "")])

  (Id/Type : Id/Type (ir) -> * ()
           [,id           id]
           [(,x ,: ,typ)  x])
  
  ;; Returns either the type id, or the list of the type id followed
  ;; by the type args 
  (TyId/Abs : TyId/Abs (ir) -> * ()
            [,id id]
            [(,x ,tyid/abs* ...)
             `(,x ,(TyId/Abs tyid/abs*) ...)])

  (begin (Program ir)
         (reverse out)))

  
    
