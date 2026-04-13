#lang nanopass

; I mostly just included features of the Plait language that I use. Other
; features could be added in the future.

; Stuff not included for simplicity:
; - values form 
; - macros 
; - modules - no (require ...), or (module) 
; - trace function 
; - ... placeholder, for ex: (if #f ... 'ok)
; - vector and box
; - quasiquote and unquote
; - #%app
; - (case ...)    -> type-case is much more prevalent in Plait
; - when and unless
; - (local ...)
; - (shared ...)
; - (parameterize ...)
; - (type-case (Listof type) ...) form 
; - (time ...)
; - let/cc and call/cc 
; - lots of primops that are unimportant
; - tuple arguments (curried arguments and function arguments supported)
; - untyped, lazy, and fuel modes

; Limits of the parser resulted in the following forms not being included:
; - else case of a type-case
; - else case of a cond

(define-language Plait
  (terminals
   (constant (c))
   (typ-prim (typrim))
   (var (x id))
   (colon (:))
   #;(else (else))
   (arrow (->))
   (primop (primop)))
  (Program (prog)
           (elem* ...))
  (ProgElem (elem)
            def expr)
  (Definition (def)
    (define (x0 id/typ* ...) : typ expr)
    (define (x0 id/typ* ...) expr)
    (define x : typ expr)
    (define x expr)
    (define-type tyid/abs vdef* ...)
    (define-type-alias tyid/abs typ))
  (Id/Type (id/typ)
           id 
           (x : typ))
  (TyId/Abs (tyid/abs)
            id
            (x tyid/abs* ...))
  (Type (typ) 
        x typrim (quote x)
        (typrim typ)
        (typrim typ0 typ1)
        ( -> typ)
        (typ0 -> typ1))
  (Expr (e expr body)
        c x lam id/typ
        #;(type-case tyid/abs e0
                   tycase/variant* ...
                   (else e1))
        (type-case tyid/abs e0
                   tycase/variant* ...)
        (if e0 e1 e2)
        (cond (e0* e1*) ...)
        #;(cond (e0* e1*) ... (else e))
        (let* ((x* e*) ...) body)
        (let ((x* e*) ...) body)
        (letrec ((x* e*) ...) body)
        (fun e* ...)
        (quote e* ...)
        (begin e* ...)
        (set! id e)
        (try e0 lam)
        (error sym e)
        (test e0 e1)
        (test/exn e0 e1))
  (Lambda  (lam)
           (lambda (id/typ* ...) : typ body)
           (lambda (id/typ* ...) body)
           (λ (id/typ* ...) : typ body)
           (λ (id/typ* ...) body))
  (TyCase/Variant (tycase/variant)
                  ((id0 id* ...) e))
  (Symbol (sym)
          (quote x))
  (FunExpr (fun)
           primop e)
  (VariantDef (vdef)
              (x0 (x1* : typ*) ...)))

(define-parser parse-Plait Plait)

;;; Constants are #t, #f, numbers and strings.
(define (constant? c)
  (or (boolean? c) (number? c) (string? c) (equal? 'empty c)))

;;; Keywords cannot be variable names
(define (keyword? kw)
  (and (symbol? kw) (memq kw '(if let let* letrec lambda λ type-case
                                  define define-type define-type-alias
                                  if cond set! begin
                                  try test quote))))

(define primop-list '(+ - * / zero? equal? = empty empty? cons cons? 
                        first rest length append reverse member
                        map filter foldl foldr and or list
                        
                        make-hash hash hash-ref hash-set! hash-remove!
                        hash-set hash-remove hash-keys))

(define (primop? p)
  (and (symbol? p) (memq p primop-list)))

(define (typ-prim? t)
  (and (symbol? t) (memq t '(Number Boolean Symbol String Char
                                   Listof Hashof Optionof))))

(define (colon? c)
  (equal? c ':))

(define (else? e)
  (equal? e 'else))

(define (arrow? a)
  (equal? a '->))

;;; Variables are symbols that are not primops or keyword.
;;; Additionally, we don't allow periods in variable names so that
;;;   we can uniquify names using them. 
(define (var? v)
  (and (symbol? v)
       (not (string-contains? (symbol->string v) "."))
       (not (primop? v))
       (not (constant? v))
       (not (keyword? v))))



(define example-prog1
  '((define-type Exn
      (numE [n : Number])
      (addE [e1 : Exn] [e2 : Exn])
      (identE [id : Symbol])
      (appE [e1 : Exn] [e2 : Exn])
      (lamE [arg : Symbol] [body : Exn])
      (tryE [body : Exn] [handler : Exn])
      (raiseE))

    (define-type ExnValue
      (lamV [id : Symbol] [body : Exn])
      (numV [n : Number]))
    (subst : (Exn Symbol Exn -> Exn))
    (define (subst e1 x e2)
      (type-case Exn e1
        [(numE n) (numE n)]
        [(addE l r)
         (addE (subst l x e2) (subst r x e2))]
        [(identE id)
         (if (equal? id x) e2 (identE id))]
        [(appE l r)
         (appE (subst l x e2) (subst r x e2))]
        [(lamE arg body)
         (if (equal? x arg)
             (lamE arg body)
             (lamE arg (subst body x e2)))]
        [(tryE body handler)
         (tryE (subst body x e2)
               (subst handler x e2))]
        [(raiseE) (raiseE)]))


    (interp-exn : (Exn (-> 'a) (ExnValue -> 'a) -> 'a))
    (define (interp-exn e handlek k)
      (type-case Exn e
        [(numE n) (k (numV n))]
        [(addE e1 e2)
         (interp-exn e1 handlek
                     (λ (r1)
                       (interp-exn e2 handlek
                                   (λ (r2)
                                     (k (numV (+
                                               (numV-n r1)
                                               (numV-n r2))))))))]
        [(raiseE)
         ; drop the default continuation k
         (handlek)]
        [(tryE body handler)
         (interp-exn body
                     (λ () (interp-exn handler
                                       handlek
                                       k))
                     k)]
        [(lamE id body)
         (k (lamV id body))]
        [(appE e1 e2)
         (interp-exn e1
                     handlek
                     (λ (r1)
                       (interp-exn e2 handlek
                                   (λ (r2)
                                     ; r1 should be lamV x body
                                     ; interpret body with r2 substituted for x
                                     (error 'finish "")
                                     ))))
         ]))

    (test/exn (interp-exn (raiseE)
                          (λ () (error 'runtime "uncaught exception"))
                          (λ (x) 10))
              "runtime")

    (test (interp-exn (numE 10)
                      (λ () (error 'runtime "uncaught exception"))
                      (λ (x) "hello"))
          "hello")))

