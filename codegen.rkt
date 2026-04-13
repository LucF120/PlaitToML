#lang nanopass

(require "simplify.rkt")

(define-pass CodeGen : Plait4 (ir) -> * ()
  (definitions)
  (Program : Program (ir) -> * () 
           [(,elem* ...) (map ProgElem elem*)])
  (ProgElem : ProgElem (ir) -> * ()
            [,def     (Definition def)]
            [,expr    (Expr expr)])
  
  (Definition : Definition (ir) -> * ()
    ; Function definition 
    [(define (,x0 ,id/typ* ...) ,expr)
     (error 'implementme "")]
    ; Variable definition 
    [(define ,x ,expr)
     (error 'implementme "")]
    ; Type definition 
    [(define-type ,tyid/abs (,x0 (,x1* ,: ,typ*) ...) ...)
     (error 'implementme "")])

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
        [,id/typ
         (error 'implementme "")]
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
           (error 'implementme "")]))

  
    
