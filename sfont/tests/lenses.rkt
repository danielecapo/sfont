#lang racket/base

; AI-WRITTEN CODE
; Tests for the lenses, run them with: raco test sfont/tests

(require rackunit
         "../main.rkt"
         "../geometry.rkt"
         "../lenses.rkt"
         "../navigator.rkt")

(define (pt x y) (point (vec x y) 'line #f #f #f))
(define cnt (contour 'c0 (list (pt 0 0) (pt 100 0) (pt 100 200))))
(define gl (guideline (vec 0 500) 0 "x" #f #f))
(define an (anchor (vec 10 20) "top" #f #f))
(define co (component 'b (trans-mat 1 0 0 1 30 40) #f))
(define im (image "a.png" (trans-mat 1 2 3 4 5 6) #f))
(define ly (layer foreground (list gl) (list an) (list cnt) (list co)))
(define li (layer-info foreground #f (hash)))
(define (make-glyph name unicodes)
  (glyph name (advance 600 0) unicodes #f im (list ly) (hash)))
; the unicode of a isn't the usual one
(define a (make-glyph 'a '(57344)))
(define f
  (font (hash 'ascender 750) (hash) (hash 'a (hash 'b -20)) #f
        (list a (make-glyph 'b '(98)))
        (list li) (hash) #f #f))

(define x-lens
  (lens-chain (glyph-lens 'a) (layer-lens) (contour-lens 0) (point-lens 2) point-pos-lens vec-x-lens))

; get what was set, setting what is there changes nothing, the last set wins
(define (check-laws l o v1 v2)
  (check-equal? (lens-view l (lens-set l o v1)) v1)
  (check-equal? (lens-set l o (lens-view l o)) o)
  (check-equal? (lens-set l (lens-set l o v1) v2) (lens-set l o v2)))

(test-case "every field of every structure"
  (define-syntax-rule (check-fields o s (lens-id acc v) ...)
    (begin
      (begin (check-equal? (lens-view lens-id o) (acc o))
             (check-equal? (acc (lens-set lens-id o v)) v)
             ; only that field changes
             (check-equal? (s (lens-set lens-id (lens-set lens-id o v) (acc o))) (s o))
             (check-not-equal? (s (lens-set lens-id o v)) (s o))) ...))
  ; fonts are opaque, compare their fields
  (define (font-fields f)
    (list (font-fontinfo f) (font-groups f) (font-kerning f) (font-features f) (font-glyphs f)
          (font-layers f) (font-lib f) (font-data f) (font-images f)))
  (check-fields f font-fields
                (font-fontinfo-lens font-fontinfo (hash 'z 1)) (font-groups-lens font-groups (hash 'g '(a)))
                (font-kerning-lens font-kerning (hash)) (font-features-lens font-features "x")
                (font-glyphs-lens font-glyphs (hash 'a a)) (font-layers-lens font-layers '())
                (font-lib-lens font-lib (hash 'z 1)) (font-data-lens font-data 1) (font-images-lens font-images 1))
  (check-fields li values
                (layer-info-name-lens layer-info-name 'z) (layer-info-color-lens layer-info-color '(1 0 0 1))
                (layer-info-lib-lens layer-info-lib (hash 'z 1)))
  (check-fields a values
                (glyph-name-lens glyph-name 'z) (glyph-advance-lens glyph-advance (advance 1 2))
                (glyph-unicodes-lens glyph-unicodes '(1)) (glyph-note-lens glyph-note "z")
                (glyph-image-lens glyph-image #f) (glyph-layers-lens glyph-layers (hash))
                (glyph-lib-lens glyph-lib (hash 'z 1)))
  (check-fields ly values
                (layer-name-lens layer-name 'z) (layer-guidelines-lens layer-guidelines '())
                (layer-anchors-lens layer-anchors '()) (layer-contours-lens layer-contours '())
                (layer-components-lens layer-components '()))
  (check-fields (advance 1 2) values (advance-width-lens advance-width 9) (advance-height-lens advance-height 9))
  (check-fields im values
                (image-filename-lens image-filename "z") (image-matrix-lens image-matrix (trans-mat 1 0 0 1 0 0))
                (image-color-lens image-color '(1 0 0 1)))
  (check-fields gl values
                (guideline-pos-lens guideline-pos (vec 9 9)) (guideline-angle-lens guideline-angle 9)
                (guideline-name-lens guideline-name "z") (guideline-color-lens guideline-color '(1 0 0 1))
                (guideline-identifier-lens guideline-identifier 'z))
  (check-fields an values
                (anchor-pos-lens anchor-pos (vec 9 9)) (anchor-name-lens anchor-name "z")
                (anchor-color-lens anchor-color '(1 0 0 1)) (anchor-identifier-lens anchor-identifier 'z))
  (check-fields cnt values (contour-identifier-lens contour-identifier 'z) (contour-points-lens contour-points '()))
  (check-fields co values
                (component-base-lens component-base 'z) (component-matrix-lens component-matrix (trans-mat 1 0 0 1 0 0))
                (component-identifier-lens component-identifier 'z))
  (check-fields (pt 0 0) values
                (point-pos-lens point-pos (vec 9 9)) (point-type-lens point-type 'curve)
                (point-smooth-lens point-smooth #t) (point-name-lens point-name "z")
                (point-identifier-lens point-identifier 'z))
  (check-fields (vec 1 2) values (vec-x-lens vec-x 9) (vec-y-lens vec-y 9))
  (check-fields (trans-mat 1 2 3 4 5 6) values
                (trans-mat-x-lens trans-mat-x 9) (trans-mat-xy-lens trans-mat-xy 9) (trans-mat-yx-lens trans-mat-yx 9)
                (trans-mat-y-lens trans-mat-y 9) (trans-mat-x-offset-lens trans-mat-x-offset 9)
                (trans-mat-y-offset-lens trans-mat-y-offset 9)))

(test-case "laws"
  (check-laws (lens-chain) 1 2 3)
  (check-laws (list-ref-lens 1) '(a b c) 'x 'y)
  (check-laws (dict-ref-lens 'a) (hash 'a 1 'b 2) 3 4)
  (check-laws (dict-ref-lens 'a) '((a . 1) (b . 2)) 3 4)
  (check-laws (layer-lens) a (layer foreground '() '() '() '()) ly)
  (check-laws (contour-lens 0) ly (contour #f '()) cnt)
  (check-laws (component-lens 0) ly (component 'z (trans-mat 1 0 0 1 0 0) #f) co)
  (check-laws (anchor-lens 0) ly (anchor (vec 1 1) "z" #f #f) an)
  (check-laws (guideline-lens 0) ly (guideline (vec 1 1) 9 #f #f #f) gl)
  (check-laws (point-lens 1) cnt (pt 7 8) (pt 9 10)))

(test-case "from the font to a coordinate, like the navigator"
  (define (point-of f) (fref f [glyph 'a] [layer foreground] [contours @ 0] [points @ 2] pos))
  (check-equal? (lens-view x-lens f) 100)
  (check-equal? (lens-view x-lens f) (vec-x (point-of f)))
  (define f1 (lens-set x-lens f 300))
  (check-equal? (point-of f1) (vec 300 200))
  (check-equal? (point-of (lens-update x-lens f add1)) (vec 101 200))
  (define f2 (fset (f [glyph 'a] [layer foreground] [contours @ 0] [points @ 2] pos x) 300))
  (check-equal? (glyph-layers (get-glyph f1 'a)) (glyph-layers (get-glyph f2 'a)))
  ; the original and the other glyph are the same
  (check-equal? (lens-view x-lens f) 100)
  (check-eq? (get-glyph f1 'b) (get-glyph f 'b)))

(test-case "glyphs and layers"
  ; changing a part of the glyph keeps its unicodes
  (check-equal? (glyph-unicodes (get-glyph (lens-set x-lens f 300) 'a)) '(57344))
  ; a glyph in the place of another
  (check-equal? (lens-view (glyph-lens 'b) (lens-set (glyph-lens 'b) f a)) (make-glyph 'b '(98)))
  ; new glyph and layer
  (check-false (lens-view (glyph-lens 'c) f))
  (check-equal? (glyph-unicodes (get-glyph (lens-set (glyph-lens 'c) f a) 'c)) '(99))
  (check-equal? (layer-name (get-layer (lens-set (layer-lens background) a ly) background)) background))

(test-case "unicodes in the navigator"
  (define (unicodes f) (glyph-unicodes (get-glyph f 'a)))
  (check-equal? (unicodes (fset (f [glyph 'a] advance width) 5)) '(57344))
  (check-equal? (unicodes (fset (f [glyph 'a] unicodes) '(1 2))) '(1 2))
  ; a glyph in the place of another
  (check-equal? (unicodes (fset (f [glyph 'a]) (get-glyph f 'b))) '(97)))

(test-case "kerning"
  (define k (lens-chain font-kerning-lens (dict-ref-lens 'a) (dict-ref-lens 'b)))
  (check-equal? (kerning-value (lens-update k f (lambda (v) (* v 2))) 'a 'b) -40))

(test-case "errors"
  (check-exn exn:fail? (lambda () (lens-set (contour-lens 1) ly cnt)))
  (check-exn exn:fail? (lambda () (lens-set x-lens f "a")))
  (check-exn exn:fail? (lambda () (lens-view x-lens (remove-glyph f 'a)))))
