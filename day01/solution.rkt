#lang racket

(define nums (map string->number (file->lines "input.txt")))

(define num->freq (make-hash))

(for ([num (in-list nums)])
  (hash-update! num->freq num add1 0))

;; (define sorted (sort (hash->list num->freq) > #:key cdr))
;; 
;; (apply * (map car (take sorted 3)))
;; (apply * (map car (take-right sorted 3)))

(define top (mutable-set))
(define bot (mutable-set))
(define N 3)

(for ([p (in-hash-pairs num->freq)] [i (in-range N)])
  (set-add! top p)
  (set-add! bot p))

(define top-min (argmin cdr (set->list top)))
(define bot-max (argmax cdr (set->list bot)))

(for ([(num freq) (in-hash num->freq)]
      [i (in-naturals)] #:when (>= i N))
  (when (> freq (cdr top-min))
    (set-remove! top top-min)
    (set-add! top (cons num freq))
    (set! top-min (argmin cdr (set->list top))))
  
  (when (< freq (cdr bot-max))
    (set-remove! bot bot-max)
    (set-add! bot (cons num freq))
    (set! bot-max (argmax cdr (set->list bot)))))

(apply * (map car (set->list top)))
(apply * (map car (set->list bot)))
