#lang racket

(define barcodes (file->lines "input.txt"))

; produce a barcode string that intersects a and b
(define
  (intersect-instructions instr-a instr-b)

  (for/list
    ([a (in-list instr-a)]
     [b (in-list instr-b)])
    ; todo -- fail on non-matching non-wilds
    a))

(define
  (scan-barcode barcode n)

  (printf "scanning barcode ~a with ~a instructions\n" barcode n)

  ; every nth char must match or be wild
  (define chunks
    (for/list
      ([chunk (in-slice n barcode)])
      chunk))

  (for/fold
    ([instructions (make-list n #\?)])
    ([chunk (in-list chunks)])
    (intersect-instructions instructions chunk))
)

; convert barcode to minimum instruction length
(for/list
  ([barcode (in-list barcodes)])

  (for/first
    ([instruction-count (in-range 1 (string-length barcode))])
    (scan-barcode barcode instruction-count))
)
