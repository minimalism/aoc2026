#lang racket

(define
    (intersect-char a b)
    (match* (a b)
        [(#\? _) b]
        [(_ #\?) a]
        [(a b) #:when (char=? a b) a]
        [(a b) #f]
    )
)

; produce a barcode string that intersects a and b
(define
  (intersect-instructions instr-a instr-b)

  (printf "  intersecting ~a*~a\n" instr-a instr-b)

  (let/ec return
    (for/list
        ([a (in-list instr-a)]
        [b (in-list instr-b)])
        ; todo -- fail on non-matching non-wilds
        (define c (intersect-char a b))
        (when (not c)
            ;(printf "   ~a*~a=:(! Bailing out.\n" a b)
            (return #f)
        )
        ;(printf "   ~a*~a=~a\n" a b c)
        c
    )
  )
)

(define
  (scan-barcode barcode n)

  ;(printf " scanning barcode ~a with ~a instructions\n" barcode n)

  ; every nth char must match or be wild
  (define chunks
    (for/list
      ([chunk (in-slice n barcode)])
      chunk))

  (let/ec return
    (for/fold
        ([instructions (make-list n #\?)])
        ([chunk (in-list chunks)])

        ; fill chunk if it's a partial
        (define filled-chunk (append chunk
            (drop instructions
                (min (length instructions) (length chunk)))))

        (define valid (intersect-instructions instructions filled-chunk))
        (printf " got ~a from intersecting ~a * ~a\n" valid instructions filled-chunk)
        (when (not valid) (return #f))
        valid
    )
  )
)

; merge barcodes into a list containing 1 string for part 2
(define barcodes (list (apply string-append (file->lines "input.txt"))))

(define instruction-lengths (for/list
  ([barcode (in-list barcodes)])

  (define upto (+ 1 (string-length barcode)))

  (printf "finding instructions for ~a\n" barcode)
  ; convert barcode to minimum instruction length
  (for/first
    ([instruction-count (in-range 1 upto)]
        #:do [(define valid (scan-barcode barcode instruction-count))]
        #:when valid
    )
    (printf "== ~a has instruction of length ~a: ~a\n\n" barcode instruction-count valid)
    instruction-count)
))

; (printf "~a" instruction-lengths)
(apply + instruction-lengths)
