#lang racket

(require "plait.rkt"
         "simplify.rkt")

(define (read-program)
  (command-line
   #:args (filepath)
   (parameterize ([read-accept-reader #t]
                  [read-accept-lang #t])
     (with-input-from-file filepath
       (lambda ()
         (let ([_ (read-line)])
           (port->list)))))))

(define (main)
  (let* ([prog           (read-program)]
         [->Plait        (parse-Plait     prog)]
         ; Let to Lambda conversion 
         [->Plait2       (Plait->Plait2  ->Plait)]
         ; Unroll let* and letrec 
         [->Plait3       (Plait2->Plait3 ->Plait2)]
         ; Change λ to lambda 
         [->Plait4       (Plait3->Plait4 ->Plait3)])
    (pretty-print ->Plait4)))

(main)
