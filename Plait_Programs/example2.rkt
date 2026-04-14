#lang plait

(define-type Lam
  (identE [id : Symbol])
  (lamE [arg : Symbol] [body : Lam])
  (appE [e1 : Lam] [e2 : Lam])
  (numE [n : Number])
  (addE [e1 : Lam] [e2 : Lam]))

(define-type Value
  (numV [n : Number])
  (lamV [arg : Symbol] [body : Lam]))

(valuetolam : (Value -> Lam))
(define (valuetolam l)
  (type-case Value l
             [(numV n) (numE n)]
             [(lamV arg body) (lamE arg body)]))

(subst : (Symbol Value Lam -> Lam))
(define (subst id v e)
  (type-case Lam e
             [(identE id2)
              (if (equal? id id2)
                  (valuetolam v)
                  (identE id2))]
             [(lamE arg body)
              (if (equal? arg id)
                  (lamE arg body)
                  (lamE arg (subst id v body)))]
             [(appE e1 e2)
              (appE (subst id v e1)
                    (subst id v e2))]
             [(numE n) (numE n)]
             [(addE e1 e2)
              (addE (subst id v e1)
                    (subst id v e2))]))

(interp : (Lam -> Value))
(define (interp l)
  (type-case Lam l
             [(identE id) (error 'unbound-id "")]
             [(lamE arg body)
              (lamV arg body)]
             [(appE e1 e2)
              (let* ([v1 (interp e1)]
                     [v2 (interp e2)])
                (type-case Value v1
                           [(lamV arg body)
                            (interp (subst arg v2 body))]
                           [(numV n) (error 'bad-app "")]))]
             [(numE n)
              (numV n)]
             [(addE e1 e2)
              (let* ([v1 (interp e1)]
                     [v2 (interp e2)])
                (if (and (numV? v1) (numV? v2))
                    (numV (+ (numV-n v1) (numV-n v2)))
                    (error 'bad-add "")))]))

(define prog1 (appE (lamE 'x (addE (identE 'x) (identE 'x)))
                    (appE (lamE 'y (identE 'y))
                          (addE (numE 10) (appE (lamE 'z (identE 'z))
                                                (numE 20))))))
