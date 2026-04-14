#lang nanopass

(provide (all-defined-out))

; I mostly just included features of the Plait language that I use. Other
; features could be added in the future.

; Stuff not included for simplicity:
; - some definition and lambda forms with explicit type declarations
;      - for example, (define x : Number 10)
;                     (lambda (x) : Number (+ x 10))
; - got rid of cond, begin, set!, try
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
   (arrow (->))
   (primop (primop)))
  (Program (prog)
           (elem* ...))
  (ProgElem (elem)
            def expr)
  (Definition (def)
    (define (x0 id/typ* ...) expr)
    (define x expr)
    (define-type tyid/abs (x0 (x1* : typ*) ...) ...))
  (Id/Type (id/typ)
           id 
           (x : typ))
  (TyId/Abs (tyid/abs)
            id
            (x tyid/abs* ...))
  (Type (typ) 
        x typrim (quote x)
        (typrim typ* ...)
        ( -> typ)
        (typ0 -> typ1))
  (Expr (e expr body)
        c x sym lam
        (type-case tyid/abs e0
                   ((id0 id* ...) e) ...)
        (if e0 e1 e2)
        (let* ((x* e*) ...) body)
        (let ((x* e*) ...) body)
        (letrec ((x* e*) ...) body)
        (fun e* ...)
        (error sym e)
        (test e0 e1)
        (test/exn e0 e1))
  (Lambda  (lam)
           (lambda (id/typ* ...) body)
           (λ (id/typ* ...) body))
  (Symbol (sym)
          (quote x))
  (FunExpr (fun)
           primop e))

(define-parser parse-Plait Plait)

;;; Constants are #t, #f, numbers and strings.
(define (constant? c)
  (or (boolean? c) (number? c) (string? c) (equal? 'empty c)))

;;; Keywords cannot be variable names
(define (keyword? kw)
  (and (symbol? kw) (memq kw '(if let let* letrec lambda λ type-case
                                  define define-type define-type-alias
                                  if test test/exn quote))))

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
       (not (primop? v))
       (not (constant? v))
       (not (keyword? v))))
