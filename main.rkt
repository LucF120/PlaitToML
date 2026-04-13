#lang racket

(require "plait.rkt")

(define (main)
  (command-line
   #:args (filepath)
   (parameterize ([read-accept-reader #t]
                  [read-accept-lang #t])
     (with-input-from-file filepath
       (lambda ()
         (let ([_ (read-line)]
               [prog (port->list)])
           (pretty-print (parse-Plait prog))))))))

(main)
