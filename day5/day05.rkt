#lang racket

(define (get-digit-at x index)
    ; index 0 is right-most position
    ; so for example: x = 63206 index = 3
    ; (expt 10 index) = 1000
    ; (quotient 63206 1000) = 63
    ; (modulo 63 10) = 3
  (modulo (quotient x (expt 10 index)) 10))

(define (set-digit-at x index from to)
    (define exp-from (* from (expt 10 index)))
    (define exp-to (* to (expt 10 index)))

    (+ (- x exp-from) exp-to)
)

(define (replace-digits x from to)
    (if (= x 0)
        (if (= from 0) to x)
        (for/fold
            ([accum x])
            ([index (in-range 0 (add1 (order-of-magnitude x)))])
            (if (= (get-digit-at x index) from)
                (set-digit-at accum index from to)
                accum)
            )
        )
    )

(define (append-digit x digit)
    (match x
        [0 digit]
        [_ (+ (* x 10) digit)])
)

(define (contains-digit x digit)
    (if (= x 0)
        (= digit 0)
        (for/or
            ([index (in-range 0 (add1 (order-of-magnitude x)))])
            (= (get-digit-at x index) digit)
        )
    )
)

; [*9] [0->3] [/3] [*5] [5] [oct] [1->9] [9] [bksp]
(define (b*9 x) (* x 9))
(define (b0->3 x) (replace-digits x 0 3))
(define (b/3 x) (quotient x 3))
(define (b*5 x) (* x 5))
(define (b5 x) (append-digit x 5))
(define (boct x) (string->number (number->string x 8)))
(define (b1->9 x) (replace-digits x 1 9))
(define (b9 x) (append-digit x 9))
(define (bbksp x) (quotient x 10))

(define buttons
    (list b*9 b0->3 b/3 b*5 b5 boct b1->9 b9 bbksp)
)

; cartesian product of values & buttons
(define (press-buttons values)
    (for*/set
        ([button (in-list buttons)]
         [x (in-set values)])
        (button x)
    ))

; exhaust tree breadth-first, storing each distinct visited number

(define distinct-numbers
    (let loop ([pressed (set)] [unpressed (set 0)])

        (define results
            (for/set
                ([x (in-set (press-buttons unpressed))]
                #:when (< x 10000))
                x)
        )

        (define new-unpressed (set-subtract results pressed))
        (define new-pressed (set-union pressed results))

        (if (set-empty? new-unpressed)
            new-pressed
            (loop new-pressed new-unpressed)
        )
    )
)

(apply + (set->list distinct-numbers))
