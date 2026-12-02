#lang racket

(define key->freq (make-hash))

(for ([num (in-string (file->string "input.txt"))])
  (hash-update! key->freq num add1 0))

(define seq '(#\r #\v #\b #\g #\y #\o))

(define (dist x y)
  (- (index-of seq x) (index-of seq y)))

(define (solve [steps 0] [state #\r] [lst seq])
  (if (empty? lst)
      steps
      (let ([N (hash-ref key->freq (car lst) 0)])
        (cond
          [(zero? N) (solve steps state (cdr lst))]
          [(char=? state (car lst)) (solve (+ steps (* N 6)) state (cdr lst))]
          [else (solve (+ steps (dist state (car lst))) (car lst) lst)]))))

(solve)
