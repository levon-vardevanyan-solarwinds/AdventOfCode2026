#lang racket

(define nums (map string->number (file->lines "input.txt")))

(define num->freq (make-hash))

(for ([num (in-list nums)])
  (hash-update! num->freq num add1 0))

(define sorted (sort (hash->list num->freq) > #:key cdr))

(apply * (map car (take sorted 3)))
(apply * (map car (take-right sorted 3)))
