#lang racket

(define code (string-join (file->lines "input.txt") ""))
(define N (string-length code))

(for/first ([i (in-inclusive-range 1 N)]
            #:do
            [(define pad (modulo (- N) i))
             (define padded (string-append code (make-string pad #\?)))
             (define slices (sequence->list (in-slice i padded)))
             (define transposed (apply map list slices))]
            #:when (for/and ([lst (in-list transposed)])
                     (define filtered (filter (λ (ch) (not (char=? ch #\?))) lst))
                     (or (empty? filtered) (apply char=? filtered))))
  i)
