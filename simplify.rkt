#lang nanopass

(require "plait.rkt")

(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Plait2: let becomes a beta redex, so we don't change the semantics of the
;; language by nesting lets

(define-language Plait2
  (extends Plait)
  (Expr (e expr body)
   (- (let ((x* e*) ...) body))))

(define-pass Plait->Plait2 : Plait (ir) -> Plait2 ()
  (Expr : Expr (ir) -> Expr ()
        [(let ((,x* ,[e*]) ...) ,[body])
         `((lambda (,x* ...) ,body) ,e* ...)]))
           
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Plait3: Turn let* into nested let
;;         Turn letrec into nested letrec

(define-language Plait3
  (extends Plait2)
  (Expr (e expr body)
        (- (let* ((x* e*) ...) body))
        (- (letrec ((x* e*) ...) body))
        (+ (let (x e) body))
        (+ (letrec (x e) body))))

(define-parser parse-Plait3 Plait3)

(define-pass Plait2->Plait3 : Plait2 (ir) -> Plait3 ()
  (Expr : Expr (ir) -> Expr ()
        [(let* ((,x* ,[e*]) ...) ,[body])
         (let ([assoc-list (for/list ([x x*] [e e*]) (list x e))])
           (foldr (λ (assoc acc)
                    `(let (,(first assoc) ,(second assoc)) ,acc))
                  body
                  assoc-list))]
        [(letrec ((,x* ,[e*]) ...) ,[body])
         (let ([assoc-list (for/list ([x x*] [e e*]) (list x e))])
           (foldr (λ (assoc acc)
                    `(letrec (,(first assoc) ,(second assoc)) ,acc))
                  body
                  assoc-list))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Plait4: Remove λ from language so there are less cases to handle

(define-language Plait4
  (extends Plait3)
  (Lambda (lam)
          (- (λ (id/typ* ...) body))))

(define-pass Plait3->Plait4 : Plait3 (ir) -> Plait4 ()
  (Lambda : Lambda (ir) -> Lambda ()
          [(λ (,id/typ* ...) ,[body])
           `(lambda (,id/typ* ...) ,body)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Plait5: Add keyword to type-dec so we can ignore it in codegen 
;; (subst : (Symbol Value Lam) -> Lam)
;; becomes: (type-dec subst : (Symbol Value Lam) -> Lam)

(define-language Plait5
  (extends Plait4)
  (Expr (e expr body)
        (+ (type-dec fun e* ...))))

(define-pass Plait4->Plait5 : Plait4 (ir) -> Plait5 ()
  (Expr : Expr (ir) -> Expr ()
        [(,fun ,[e*] ...)
         (cond
           [(or (empty? e*) (not (equal? (first e*) ':)))
            `(,fun ,e* ...)]
           [(equal? (first e*) ':)
            `(type-dec ,fun ,e* ...)])]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Plait6: Obeying ocaml capitalization rules
;;; - Types must be lowercased
;;; - variants must be uppercased
;;; - fields must be lowercased (TODO: I'm ignoring this case rn since
;;;                                    this is the style in Plait too)

;;; Also, renaming base types to be the same as Ocaml
;;; - Number -> float  (I'm using float everywhere instead of int) 
;;; - Boolean -> bool
;;; - Symbol -> char  (TODO: Could create runtime support for symbols potentially)
;;; - String -> string
;;; - Char -> char
;;; - Listof -> list
;;; - Hashof -> Hashtbl.t
;;; - Optionof -> option

;;; TODO: DThis pass is very likely to be buggy 

(define-language Plait6
  (extends Plait5)
  (terminals
   (+ (typevar (tyvar))
      (variantvar (vvar))))
  (Definition (def)
    (- (define-type tyid/abs (x0 (x1* : typ*) ...) ...))
    (+ (define-type tyid/abs (vvar (x1* : typ*) ...) ...)))
  (TyId/Abs (tyid/abs)
            (- id
               (x tyid/abs* ...))
            (+ tyvar
               (tyvar tyid/abs* ...))))

(define (typevar? tyvar)
  (and (var? tyvar)
       (not (char-upper-case? (string-ref (symbol->string tyvar) 0)))))

(define (variantvar? vvar)
  (and (var? vvar)
       (not (char-lower-case? (string-ref (symbol->string vvar) 0)))))

; Maps id symbols to field string
; Example: numV-n is stored as:   'numV-n  ->  'n 
(define accessor-funcs (make-hash))

; Maps id symbols to the name of the type
; Example: numV? is stored as: 'numV?  ->   'NumV
(define predicate-funcs (make-hash))

;;; Performs substitutions for renaming type names and variant names
;;; Also, updates the accessor-funcs and predicate-funcs hash tables,
;;; which are used in Plait6->Plait7 
(define-pass Subst : Plait6 (ir table) -> Plait6 ()
  (definitions    
    (define (do-subst id)
      (let* ([idstr (symbol->string id)])
        (cond
          ;; The var is in the table 
          [(hash-has-key? table id)
           (hash-ref table id)]

          ;; The variant of this accessor function is in the table 
          [(hash-has-key? table (string->symbol (first (string-split idstr "-"))))
           (hash-set! accessor-funcs id
                      (string->symbol (second (string-split idstr "-"))))
           id]
          
          ;; The variant of this predicate function is in the table 
          [(hash-has-key? table (string->symbol (first (string-split idstr "?"))))
           (hash-set! predicate-funcs id
                      (hash-ref table (string->symbol
                                       (first (string-split idstr"?")))))
           id]
          
          [else id]))))
          
  (Program : Program (ir) -> Program ()
           [(,[elem*] ...) `(,elem* ...)])
  (ProgElem : ProgElem (ir) -> ProgElem ()
            [,def (Definition def)])
  (Definition : Definition (ir) -> Definition ()
    [(define (,x0 ,[id/typ*] ...) ,[expr])
     `(define (,x0 ,id/typ* ...) ,expr)])
  (Expr : Expr (ir) -> Expr ()
        [,x `,(do-subst x)]
        [(,fun ,[e*] ...)
         (if (or (var? fun) (primop? fun))
             `(,(do-subst fun) ,e* ...)
             `(,fun ,e* ...))]
        [(type-case ,tyid/abs ,[e0]
                    ((,id0 ,id* ...) ,[e]) ...)
         (let ([id0 (map do-subst id0)])
           `(type-case ,tyid/abs ,e0
                       ((,id0 ,id* ...) ,e) ...))])
  (Type : Type (ir) -> Type ()
        [,x
         `,(do-subst x)]
        [,typrim
         `,(do-subst typrim)])
  (Id/Type : Id/Type (ir) -> Id/Type ()
           [,id2 `,(do-subst id2)]
           [(,x ,: ,[typ])
            `(,(do-subst x) ,: ,typ)])
  (Program ir))

(define-pass Plait5->Plait6 : Plait5 (ir) -> Plait6 ()
  (definitions
    (define to-subst
      (make-hash '((Number . float) (Boolean . bool) (Symbol . char)
                                    (String . string) (Char . char)
                                    (Listof . list) (Hashof . Hashtbl.t)
                                                 (Optionof . option))))

    (define (add-to-to-subst id res)
      (hash-set! to-subst id res)
      res)
    
    (define (fix-type-id id)
      (cond
        [(equal? id 'Number)   (add-to-to-subst id 'float)]
        [(equal? id 'Boolean)  (add-to-to-subst id 'bool)]
        [(equal? id 'Symbol)   (add-to-to-subst id 'char)]
        [(equal? id 'String)   (add-to-to-subst id 'string)]
        [(equal? id 'Char)     (add-to-to-subst id 'char)]
        [(equal? id 'Listof)   (add-to-to-subst id 'list)]
        [(equal? id 'Hashof)   (add-to-to-subst id 'Hashtbl.t)]
        [(equal? id 'Optionof) (add-to-to-subst id 'option)]
        [(char-upper-case?     (string-ref (symbol->string id) 0))
         (let* ([str (symbol->string id)]
                [first-l (string-ref str 0)]
                [rest-str (substring str 1)])
           (add-to-to-subst id
                            (string->symbol
                             (string-append (string (char-downcase first-l))
                                            rest-str))))]
        [else id])))

  (Program : Program (ir) -> Program ()
           [(,[elem*] ...) `(,elem* ...)])
  (ProgElem : ProgElem (ir) -> ProgElem ()
            [,def (Definition def)])
  
  (Definition : Definition (ir) -> Definition ()
    [(define-type ,[tyid/abs] (,[FixVariantName : x0* #t -> x0*]
                               (,x1* ,: ,typ*) ...) ...)
     `(define-type ,tyid/abs (,x0* (,x1* ,: ,typ*) ...) ...)])
  
  (TyId/Abs : TyId/Abs (ir) -> TyId/Abs () 
            [,id `,(fix-type-id id)]
            [(,id ,[TyId/Abs : -> tyid/abs*] ...)
             (let ([fixed-id (fix-type-id id)])
               `(,fixed-id ,tyid/abs* ...))])

  ;; Empty processor so that auto-cata doesn't use FixVariantName 
  (Expr : Expr (ir) -> Expr ())
  
  (FixVariantName : Expr (ir flag) -> Expr ()
                  [,x
                   (if (char-lower-case? (string-ref (symbol->string x) 0))
                       (let* ([str (symbol->string x)]
                              [first-l (string-ref str 0)]
                              [rest-str (substring str 1)]
                              [res 
                               (add-to-to-subst
                                x (string->symbol (string-append
                                                   (string (char-upcase first-l))
                                                   rest-str)))])
                         `,res)
                       `,x)]
                  [else (error 'bad "this shouldnt happen!")])
  (let* ([res (Program ir)])
    (Subst res to-subst)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; IR: Support Accessor/Predicate functions for types

;;; This is technically the first language that is not plait. All the previous
;;; languages could still execute plait programs.

(define-language IR
  (extends Plait6)
  (Expr (e expr body)
        ; Take in id, variant name, field name
        ; When code is generated, this becomes something like:
        ; (accessor 'id 'NumV 'n)  ->  (match id with NumV {n} -> n | _ -> raise (Failure ""))
        ; This is even more type safe than Plait's field access functions!
        (+ (accessor id0 id1 x)

           ;; Takes in an id and a variant name.
           ; When code is generated, this becomes something like:
           ; (predicate 'id 'NumV) -> (match id with NumV _ -> true | _ -> false)
           (predicate id0 id1))))

;; TODO: Add predicate functions
(define-pass Plait6->IR : Plait6 (ir) -> IR ()
  (Expr : Expr (ir) -> Expr ()
        [(,fun ,[e*] ...)
         (cond
           [(not (var? fun)) `(,fun ,e* ...)]
           ; Accessor funcs only take 1 argument, so it's safe to assume
           ; e* has 1 element.

           ;; This function is super ugly due to string->symbol conversion! 
           [(hash-has-key? accessor-funcs fun)
            (let* ([fieldName (hash-ref accessor-funcs fun)]
                   [variantName (first (string-split (symbol->string fun)
                                                     "-"))]
                   [vNameCapitalized (string->symbol (string-append (string (char-upcase (string-ref variantName 0)))
                                                                    (substring variantName 1)))])
              ; If e is a var, match against it 
              (if (var? (first e*))
                  `(accessor ,(first e*) ,vNameCapitalized ,(hash-ref accessor-funcs fun))
                  ; Otherwise, make a let, and then turn into var.field
                  (let ([fresh-sym (gensym)])
                    `(let (,fresh-sym ,(first e*))
                       (accessor ,fresh-sym ,vNameCapitalized ,(hash-ref accessor-funcs fun))))))]
           ;; Behaves like above case, but created predicate form instead of
           ;; accessor
           [(hash-has-key? predicate-funcs fun)
            (let ([variantName (hash-ref predicate-funcs fun)])
              (if (var? (first e*))
                  `(predicate ,(first e*) ,variantName)
                  (let ([fresh-sym (gensym)])
                    `(let (,fresh-sym ,(first e*))
                       (predicate ,fresh-sym ,variantName)))))]
           [else `(,fun ,e* ...)])]))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Pipeline

(define (simplify prog)
         ; Let to Lambda conversion 
  (let* ([->Plait2       (Plait->Plait2  prog)]
         ; Unroll let* and letrec 
         [->Plait3       (Plait2->Plait3 ->Plait2)]
         ; Change λ to lambda 
         [->Plait4       (Plait3->Plait4 ->Plait3)]
         ; Remove top-level type declaration
         [->Plait5       (Plait4->Plait5 ->Plait4)]
         ; Obey Ocaml naming capitalization conventions
         [->Plait6       (Plait5->Plait6 ->Plait5)]
         ; Handling for accessor/predicate functions on types
         [->IR       (Plait6->IR ->Plait6)])
    ->IR))
