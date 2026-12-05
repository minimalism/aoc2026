#lang racket

(apply *
  (map first
    (take
      (sort
        (group-by identity
          (map string->number
            (file->lines "input.txt")))
              < #:key length)
      3)))



;(for ([n (in-list (take lines 10))]) (displayln n))

; (define (clamp-to-zero n) (if (< n 0) 0 n))

; (clamp-to-zero -3)
