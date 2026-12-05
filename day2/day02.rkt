#lang racket

(define waypoints (for/list ([wp (in-string "roygbv")]) wp))

(define (numeric wp) (index-of waypoints wp))

(define chars (for/list
  ([c (in-string (file->string "input.txt"))])
  c))

(define numericwp (filter identity (map numeric chars)))

(define (distance from to)
  (printf "from=~a to=~a\n" from to)
  (if (< from to)
    (- to from)
    (distance from (+ to 6))))

(define sortedwp (sort numericwp
  (lambda (a b)
    (> (distance 0 a) (distance 0 b)))))

(for/fold
  (
    [total 0]
    [pos 0]
  )
  ([dest sortedwp])
    (printf "total=~a\n" total)
  (values
    (+ total (distance pos dest))
    dest
  )
)
