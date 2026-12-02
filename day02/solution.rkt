#lang racket

(define program (string-trim (file->string "input.txt")))

(define cycle '(#\r #\o #\y #\g #\b #\v))
(define N (length cycle))

(for/fold ([steps 0])
          ([x (in-string program)])
  (define spoint (remainder (add1 steps) N))
  (define-values (lhs rhs) (split-at cycle spoint))
  (+ steps
     (for/first ([ch (in-sequences rhs lhs)]
                 [i (in-naturals 1)]
                 #:when (char=? ch x))
       i)))
