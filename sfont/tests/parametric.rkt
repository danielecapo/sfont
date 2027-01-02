#lang racket/base

; AI-WRITTEN CODE
; Tests for the parametric module, run them with: raco test sfont/tests

(require rackunit
         racket/list
         "../main.rkt"
         "../geometry.rkt"
         "../utilities.rkt"
         "../parametric.rkt")

(define (types c) (map point-type (contour-points c)))

(test-case "cubic-bezier->path is the inverse of path->cubic-bezier"
  (define r (rect 0 0 100 200))
  (check-true (andmap line-segment? (path-segments (cubic-bezier->path r))))
  (check-true (path-closed? (cubic-bezier->path r)))
  (for ([b (list r (ellipse 0 0 100 200) (arc 0 0 100 (° 60)))])
    (check-equal? (path->cubic-bezier (cubic-bezier->path b)) b)))

(test-case "a font with parameters"
  (define make
    (font. (test [w 100])
           (alignments [base 0 -10 #:font-descender]
                       [cap 700 10 #:font-ascender])
           (variables [stem (rect 0 0 w 700)])
           (glyphs
            (glyph. 'I (metrics 50 50) [contours stem (translate. stem from (0 0) 200 0)])
            (glyph. 'O (metrics 50 50) [contours (ellipse 0 0 w 700)])
            (glyph. 'D (metrics 50 50) [contours (arc 0 0 w pi/2)]))))
  (define (contours f n)
    (append* (map layer-contours (hash-values (glyph-layers (get-glyph f n))))))
  (define f (make #:w 120))
  (check-equal? (map types (contours f 'I)) (make-list 2 '(line line line line)))
  (check-equal? (advance-width (glyph-advance (get-glyph f 'I))) 420)
  (check-equal? (advance-width (glyph-advance (get-glyph (make) 'I))) 400)
  (check-equal? (count (lambda (t) (eq? t 'curve)) (types (car (contours f 'O)))) 4)
  (check-equal? (types (car (contours f 'D))) '(move offcurve offcurve curve)))

(test-case "remove~ and join~"
  (define a (rect 0 0 100 100))
  (define b (rect 50 50 100 100))
  (define (area bs) (apply + (map bezier-area bs)))
  (check-= (area (join~ a b)) 17500 0.01)
  (check-= (area (remove~ b a)) 7500 0.01)
  ; the first path cuts through all the others
  (define cut (remove~ (rect -10 40 1000 20) a (rect 200 0 50 100) (rect 400 200 10 10)))
  (check-equal? (length cut) 5)
  (check-= (area cut) (+ 8000 4000 100) 0.01)
  (check-equal? (length (join~ a (rect 300 0 10 10))) 2))
