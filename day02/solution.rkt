#lang racket

(define program (string->list (file->string "input.txt")))

(define cycle #(#\r #\o #\y #\g #\b #\v))
(define cycle-ptr 0)
(define steps 0)
(define (step)
  (set! steps (add1 steps))
  (define new-cycle-ptr (add1 cycle-ptr))
  (set! cycle-ptr
        (if (= new-cycle-ptr (vector-length cycle))
            0
            new-cycle-ptr)))

(for ([x (in-list program)])
  (let loop ()
    (step) 
    (unless (char=? (vector-ref cycle cycle-ptr) x)
      (loop))))

steps