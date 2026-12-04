#lang racket

(define lines (file->lines "input.txt"))

(define states '(#\r #\o #\y #\g #\b #\v))
(define N (length states))

(define table
  (for/list ([i (in-inclusive-range 1 8)])
    (define all (apply cartesian-product (build-list i (const states))))
    (for/list ([to-rep (in-list all)])
      (list->string (for/list ([ch (in-cycle to-rep)][j (in-range 8)]) ch)))))

(define to-check
  (for/list ([line (in-list lines)])
    (string-append line (make-string (- 8 (string-length line)) #\?))))

(define (check wild)
  (for/first ([pool (in-list table)]
              [i (in-naturals 1)]
              #:do
              [(define matched
                 (for/or ([precomp (in-list pool)])
                   (for/and ([lhs (in-string wild)]
                             [rhs (in-string precomp)])
                     (or (char=? lhs #\?) (char=? lhs rhs)))))]
              #:when matched)
    i))

(apply + (map check to-check))
