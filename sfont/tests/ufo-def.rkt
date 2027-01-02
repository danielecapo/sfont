#lang racket/base

; AI-WRITTEN CODE
; Tests for contours, paths of the bezier library and transformations of glyphs and fonts,
; run them with: raco test sfont/tests

(require rackunit
         racket/list
         racket/math
         racket/function
         racket/file
         (prefix-in b: bezier)
         "../main.rkt"
         "../geometry.rkt"
         "../export/type1.rkt"
         (prefix-in fm: "../math.rkt"))

(define (pt x y type) (point (vec x y) type #f #f #f))
(define (off x y) (pt x y 'offcurve))
(define (cnt . ps) (contour #f ps))

(define square (cnt (pt 0 0 'line) (pt 100 0 'line) (pt 100 200 'line) (pt 0 200 'line)))
(define cubic (cnt (pt 0 0 'curve) (pt 100 0 'line) (off 100 50) (off 50 100) (pt 0 100 'curve) (off -50 100) (off -50 0)))
(define quad (cnt (pt 0 0 'qcurve) (pt 100 0 'line) (off 200 0) (off 200 100) (pt 100 100 'qcurve) (off 0 100)))
(define all-off (cnt (off 0 0) (off 100 0) (off 100 100) (off 0 100)))
(define open (cnt (pt 0 0 'move) (pt 50 80 'line) (off 60 90) (off 80 90) (pt 100 0 'curve)))
(define single (cnt (pt 5 7 'move)))

(define (make-glyph name contours [components null])
  (glyph name (advance 600 0) null #f #f 
         (list (layer foreground null (list (anchor (vec 10.4 20.6) "top" #f #f)) contours components)) 
         (hash)))
(define f
  (font (hash 'unitsPerEm 1000) (hash) (hash 'a (hash 'b -20)) #f
        (list (make-glyph 'a (list square cubic))
              (make-glyph 'b (list quad))
              (make-glyph 'moved null (list (component 'a (trans-mat 1 0 0 1 30 40) #f)))
              (make-glyph 'mixed (list open) 
                          (list (component 'a (trans-mat 1/2 0 0 2 30 40) #f)
                                (component 'b (trans-mat 0 -1 1 0 10 20) #f)))
              (make-glyph 'nested null (list (component 'mixed (trans-mat 1 0.5 0 1 -7 3) #f))))
        (list (layer-info foreground #f (hash))) (hash) #f #f))

(define f-a (get-glyph f 'a))
(define (positions g)
  (append* (map-contours (lambda (c) (map-points point-pos c)) g)))

(define (check-near v1 v2 [msg ""])
  (check-true (and (= (length v1) (length v2))
                   (andmap (lambda (a b) (< (vec-length (vec- a b)) 0.01)) v1 v2))
              msg))

(test-case "contour->bezier keeps the type of the segments"
  (check-pred path? (contour->bezier square))
  (check-true (b:path? (contour->bezier square)) "the struct of the bezier library")
  (check-equal? (path-segments (contour->bezier cubic))
                (list (line-segment (vec 0 0) (vec 100 0))
                      (cubic-segment (vec 100 0) (vec 100 50) (vec 50 100) (vec 0 100))
                      (cubic-segment (vec 0 100) (vec -50 100) (vec -50 0) (vec 0 0))))
  (check-equal? (path-segments (contour->bezier quad))
                (list (line-segment (vec 0 0) (vec 100 0))
                      (quadratic-segment (vec 100 0) (vec 200 0) (vec 200 50))
                      (quadratic-segment (vec 200 50) (vec 200 100) (vec 100 100))
                      (quadratic-segment (vec 100 100) (vec 0 100) (vec 0 0))))
  (check-equal? (length (path-segments (contour->bezier all-off))) 4)
  (check-true (path-closed? (contour->bezier square)))
  (check-false (path-closed? (contour->bezier open)))
  (check-false (contour->bezier single))
  (check-false (contour->bezier (cnt))))

(test-case "contour -> bezier -> contour"
  (define (no-smooth c) (struct-copy contour c [points (map (lambda (p) (struct-copy point p [smooth #f])) (contour-points c))]))
  (for ([c (list square cubic open)])
    (check-equal? (no-smooth (bezier->contour (contour->bezier c))) c))
  ; implied points become explicit
  (define q (bezier->contour (contour->bezier quad)))
  (check-equal? (length (contour-points q)) 7)
  (check-equal? (contour->bezier q) (contour->bezier quad)))

(test-case "area, direction, bounding box, intersections"
  (check-equal? (glyph-signed-area (make-glyph 'x (list square)) 1) 20000)
  (check-equal? (glyph-signed-area f-a f 1) (glyph-signed-area f-a 1))
  (check-true (contour-counter-clockwise? square))
  (check-true (contour-clockwise? (clockwise-contour square)))
  (check-equal? (glyph-bounding-box (make-glyph 'x (list single square))) (cons (vec 0 0) (vec 100 200)))
  (check-false (glyph-bounding-box (make-glyph 'x null)))
  (for ([h '(0 50 200)])
    (check-equal? (intersections-at (make-glyph 'x (list square)) h) (list (vec 0 h) (vec 100 h))))
  (check-equal? (intersections-at (make-glyph 'x (list square)) 201) null))

(define transformations
  (list (cons "translate" (lambda (o) (translate o 30 -40.5)))
        (cons "scale" (lambda (o) (scale o 2)))
        (cons "scale x y" (lambda (o) (scale o 2 0.5)))
        (cons "rotate" (lambda (o) (rotate o 0.7)))
        (cons "skew-x" (lambda (o) (skew-x o 0.3)))
        (cons "skew-y" (lambda (o) (skew-y o 0.3)))
        (cons "reflect-x" reflect-x)
        (cons "reflect-y" reflect-y)
        (cons "transform" (lambda (o) (transform o (trans-mat 1 2 3 4 5 6))))
        (cons "from" (lambda (o) (rotate. o from (100 50) (/ pi 2))))
        (cons "projection" (lambda (o) (scale o 1 0)))))

(for ([t transformations])
  (define trans (cdr t))
  (test-case (format "~a of a font" (car t))
    (define tf (trans f))
    (for ([g (font-glyphs-list f)])
      (define name (glyph-name g))
      (define expected (map trans (positions (decompose-glyph f g))))
      (check-near (positions (decompose-glyph tf (get-glyph tf name))) expected
                  (format "font, glyph ~a" name))
      (check-near (positions (decompose-glyph f (trans g))) expected
                  (format "one glyph, ~a" name))
      (check-near (map-anchors anchor-pos (get-glyph tf name)) 
                  (map trans (map-anchors anchor-pos g))))))

(test-case "a transformed font"
  (define (matrix f n) (component-matrix (car (map-components identity (get-glyph f n)))))
  (check-equal? (matrix (translate f 10 10) 'moved) (trans-mat 1 0 0 1 30 40))
  (check-equal? (matrix (scale f 2) 'moved) (trans-mat 1 0 0 1 60 80))
  (check-equal? (advance-width (glyph-advance (get-glyph (scale f 2) 'a))) 1200)
  (check-equal? (font-kerning (rotate f 1)) (font-kerning f))
  ; written and read again
  (define dir (make-temporary-file "sfont-test~a" 'directory))
  (define r (rotate f 0.7))
  (write-ufo r (build-path dir "r.ufo"))
  (define r2 (read-ufo (build-path dir "r.ufo")))
  (for ([g (font-glyphs-list r)])
    (check-near (positions (decompose-glyph r2 (get-glyph r2 (glyph-name g)))) 
                (positions (decompose-glyph r g))))
  (delete-directory/files dir))

(test-case "other operations on a font"
  (define d (decompose-font f))
  (for ([g (font-glyphs-list d)])
    (check-equal? (map-components identity g) null)
    (check-near (positions g) (positions (decompose-glyph f (get-glyph f (glyph-name g))))))
  (check-equal? (font-bounding-box f) (font-bounding-box d))
  (define r (font-round (rotate f 0.7)))
  (for ([g (font-glyphs-list r)])
    (check-true (andmap (lambda (v) (and (integer? (vec-x v)) (integer? (vec-y v))))
                        (append (positions g) (map-anchors anchor-pos g)))))
  (for ([g (font-glyphs-list (clockwise-directions d))])
    (check-true (<= (glyph-signed-area g 1) 0)))
  (for ([g (font-glyphs-list (counter-clockwise-directions d))])
    (check-true (>= (glyph-signed-area g 1) 0)))
  (define s (set-sidebearings f-a 50 60))
  (check-within (get-sidebearings s) (cons 50 60) 0.001))

(test-case "a sum of scaled fonts is an interpolation, also for components"
  (define (matrix f) (map component-matrix (map-components identity (get-glyph f 'mixed))))
  (define i (fm:+ (fm:* f 1/2) (fm:* f 1/2)))
  (check-equal? (matrix i) (matrix f))
  (check-equal? (positions (get-glyph i 'b)) (positions (get-glyph f 'b))))

(test-case "type 1 export"
  (define s (type1->string (ufo->type1 f)))
  (check-regexp-match #rx"100 0 rlineto" s)
  (check-regexp-match #rx"rrcurveto closepath" s))
