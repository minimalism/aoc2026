#lang typed/racket

(: to_complex (-> String Real (Listof Number)))
(define
  (to_complex line y)
  (for/list (
    [c (in-string line)]
    [x (in-naturals)]
    #:when (char=? c #\#))
  (make-rectangular x y)))

(: points (Listof Number))
(define
  points
  (append*
    (for/list : (Listof (Listof Number))
      ([line (in-list (file->lines "input.txt"))]
       [y (in-naturals)])
      (to_complex line y)
    )))

(: get-quartile (-> Number (Listof Number) (Listof Number)))
(define
  (get-quartile point rest)

  (: in-quartile (-> Number Boolean))
  (define
    (in-quartile a)
    (and
      (>= (real-part a) (real-part point))
      (> (imag-part a) (imag-part point))
    )
  )

  (filter in-quartile rest)
)

(: makes-square (-> Number Number (Listof Number) Boolean))
(define
  (makes-square point candidate points)

  (define distance (- candidate point))

  ; get x/y distance to point
  ;(printf "candidate for ~a: ~a has distance: ~a\n" point candidate distance)

  (define rotated
    (make-rectangular
      (imag-part distance)
      (* -1 (real-part distance))))

  (and
    (member (+ candidate rotated) points)
    (member (+ point rotated) points)
    #t)
)

(define
  squares
  (for*/list : (Listof Number)
    ([point (in-list points)]
     ; each point that is >x and >=y
     [candidate (in-list (get-quartile point points))]
     #:when (makes-square point candidate points)
     )
    1
  )
)

(println (apply + squares))
