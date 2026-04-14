#lang racket

(require "plait.rkt"
         "simplify.rkt"
         "codegen.rkt")

(define (read-program filepath)
  (parameterize ([read-accept-reader #t]
                 [read-accept-lang #t])
    (with-input-from-file filepath
      (lambda ()
        (let ([_ (read-line)])
          (port->list))))))

(define (main)
  (command-line
   #:args (filepath)
          ; Read from file
   (let* ([prog           (read-program filepath)]
          ; Parse the program 
          [->Plait        (parse-Plait    prog)]
          ; Simplify
          [->Plait5       (simplify       ->Plait)]
          ; CodeGen
          [->ML           (CodeGen        ->Plait5)])
     (display-lines-to-file ->ML (string-append filepath ".ml")
                            #:exists 'replace))))

; For debugging 
#;(define (main)
  (let ([filepath "Plait_Programs/example1.rkt"])
   (let* ([prog           (read-program filepath)]
          ; Parse the program 
          [->Plait        (parse-Plait     prog)]
          ; Let to Lambda conversion 
          [->Plait2       (Plait->Plait2  ->Plait)]
          ; Unroll let* and letrec 
          [->Plait3       (Plait2->Plait3 ->Plait2)]
          ; Change λ to lambda 
          [->Plait4       (Plait3->Plait4 ->Plait3)]
          ; CodeGen
          [->ML           (CodeGen        ->Plait4)])
     (display-lines-to-file ->ML (string-append filepath ".ml")))))

(main)
