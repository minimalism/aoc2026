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

;(println rectangles)
; (define (get_at list index)
;   ;(eprintf "returning index ~s of ~s\n" index list)
;   (for/first ([item (in-list list)]
;     [i (in-naturals)]
;     #:when (= i index))
;   item))
;
; ; do elements exist in haystack?
; (define (contains elements haystack)
;   ;(eprintf "does ~s contain ~s?\n" haystack elements)
;   (if (and elements haystack (subset? elements haystack))
;       1
;       0))
;
; (define (find_matches item tail table_tail)
;   ; get distance to each element in tail
;   (define matches (map
;
;     (lambda (a)
;       (define found (get_at table_tail (- (- a item) 1)))
;       ;(eprintf "get_at returned ~s\n" found)
;       (contains (list item a) found))
;
;     tail))
;
;   ;(eprintf "matches ~s\n" (apply + matches))
;   (apply + matches)
;
; )
;
; (define (scan_line line table_tail)
;   (let loop ([remaining line])
;     (match remaining
;       ['() '()]
;       [
;         (cons item tail) ; match on item/tail
;         (cons
;           (find_matches item tail table_tail)
;           (loop tail))
;         ;(printf "popped ~a, remaining ~a\n" item tail)
;         ;(to_distance item tail)
;         ;(loop tail)
;       ]
;     )
; ))
;
; (define (scan_table table)
;   (let loop ([remaining table])
;     (match remaining
;       ['() '()]
;       [
;         (cons line tail)
;         ;(printf "line ~a, remaining ~a\n" line (length tail))
;         ;(cons
;         ;  (list item tail)
;         ;  (loop tail))
;         (cons
;           (scan_line line tail)
;           (loop tail))
;       ]
;     )
; ))
;
; ;(println indices)
;
; (define scanned (scan_table indices))
;
; (define flat (append* scanned))
; (println (apply + flat))
