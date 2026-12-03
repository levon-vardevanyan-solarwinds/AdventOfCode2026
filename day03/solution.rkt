#lang racket

(define lines (file->lines "input.txt"))
(define N (string-length (first lines)))

(define trees (mutable-set))
(for ([i (in-naturals)]
      [line (in-list lines)])
  (for ([j (in-naturals)]
        [ch (in-string line)]
        #:when (char=? ch #\#))
    (set-add! trees (cons i j))))

(define (tree? x y)
  (set-member? trees (cons x y)))

;; part one
(for/sum ([i (in-range N)])
  (for*/sum ([j (in-range N)]
             [k (in-range (add1 j) N)]
             #:when (and (tree? i j) (tree? i k)))
    (define i* (+ i (- k j)))
    (if (and (tree? i* j) (tree? i* k))
        1 0)))

;; part two
(for*/sum ([i (in-range N)]
           [j (in-range N)]
           #:when (tree? i j))
  (for*/sum ([i* (in-range i N)]
             [j* (in-range (add1 j) N)]
             #:when (tree? i* j*))
    (define delta-i (- i* i))
    (define delta-j (- j* j))
    (if (and (tree? (+ i delta-j) (- j delta-i))
             (tree? (+ i* delta-j) (- j* delta-i)))
        1 0)))
