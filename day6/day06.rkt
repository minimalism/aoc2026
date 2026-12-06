#lang racket
(require racket/match)

; file format `id-a,b` defines the relationships `id <-> a` `id <-> b`
(define relationships
  (apply
    append
    (for*/list
      ([line (in-list (file->lines "input.txt"))])

      ; transform a string like "1-2,3" into (1 (2 3))
      (match-define
        ; match the line-id in the format "lhs-..."
        (list from-id-str
              ; the rest is the comma-separated ids, split them
              (app (λ (rest) (string-split rest ",")) to-id-list))
        (string-split line "-"))

      (define from-id (string->number from-id-str))
      ; transform a nested list like (1 (2 3)) into ((1 . 2) (1 . 3))
      (map (λ (to-id-str) (list from-id (string->number to-id-str))) to-id-list))
    )
  )

(printf "~a relationships\n" (length relationships))

(define vertices (remove-duplicates (apply append relationships)))

(printf "~a vertices\n" (length vertices))

(define (enumerate-neighbors vertex)
  (map
    (λ (r) (if (= (first r) vertex) (last r) (first r)))
    (filter
      (λ (r) (member vertex r))
      relationships)))

; corner vertex has 2 neighbors
(define corners
  (filter (λ (r) (= 2 (length (enumerate-neighbors r)))) vertices))

(printf "corners: ~a\n" corners)

; center light is the one furthest from the corners
(let loop
  ([visited (set)]
   [to-visit (list->set corners)])

  (define unvisited
    (set-subtract
      (list->set
        (apply append
               (set-map to-visit (λ (v) (enumerate-neighbors v)))))
      visited))

  (if (set-empty? unvisited)
      to-visit
      (loop (set-union visited to-visit) unvisited))
  )
