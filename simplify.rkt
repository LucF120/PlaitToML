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
;;; Example program

(define test-prog1
  (parse-Plait '((letrec ((x (let ((y 10) (z 20)) (+ y z)))
                          (y (let* ((x 20) (y x)) (* x y))))
                   ((λ (z) (+ z 10)) (+ x y))))))
