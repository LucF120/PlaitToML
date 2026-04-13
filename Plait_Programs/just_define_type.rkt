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
