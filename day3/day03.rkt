#lang racket

(define lines (file->lines "input.txt"))

(define
  (to_indices line)
  (for/list (
    [c (in-string line)]
    [i (in-naturals)]
    #:when (char=? c #\#))
  i))

(define indices (map to_indices lines))

(define (get_at list index)
  ;(eprintf "returning index ~s of ~s\n" index list)
  (for/first ([item (in-list list)]
    [i (in-naturals)]
    #:when (= i index))
  item))

; do elements exist in haystack?
(define (contains elements haystack)
  ;(eprintf "does ~s contain ~s?\n" haystack elements)
  (if (and elements haystack (subset? elements haystack))
      1
      0))

(define (find_matches item tail table_tail)
  ; get distance to each element in tail
  (define matches (map

    (lambda (a)
      (define found (get_at table_tail (- (- a item) 1)))
      ;(eprintf "get_at returned ~s\n" found)
      (contains (list item a) found))

    tail))

  ;(eprintf "matches ~s\n" (apply + matches))
  (apply + matches)

)

(define (scan_line line table_tail)
  (let loop ([remaining line])
    (match remaining
      ['() '()]
      [
        (cons item tail) ; match on item/tail
        (cons
          (find_matches item tail table_tail)
          (loop tail))
        ;(printf "popped ~a, remaining ~a\n" item tail)
        ;(to_distance item tail)
        ;(loop tail)
      ]
    )
))

(define (scan_table table)
  (let loop ([remaining table])
    (match remaining
      ['() '()]
      [
        (cons line tail)
        ;(printf "line ~a, remaining ~a\n" line (length tail))
        ;(cons
        ;  (list item tail)
        ;  (loop tail))
        (cons
          (scan_line line tail)
          (loop tail))
      ]
    )
))

;(println indices)

(define scanned (scan_table indices))

(define flat (append* scanned))
(println (apply + flat))
