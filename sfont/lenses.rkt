#lang racket/base

; AI-WRITTEN CODE
; Lenses to access and (functionally) 'change' the parts of a font, an alternative to navigator.rkt.
;
; A lens is a pair of procedures that focus on a part of an object:
; - the getter produces the part
; - the setter produces a NEW object with the part replaced
; Two lenses can be joined in a lens that goes deeper, so the path from the font to the
; coordinate of a point is a value: it can have a name, be passed to procedures and used again.

(require racket/contract/base
         racket/dict
         racket/list
         bezier
         "private/ufo/ufo-def.rkt"
         "utilities.rkt"
         (for-syntax racket/base
                     racket/syntax))

(provide
 (contract-out
  [struct lens ((getter (-> any/c any/c))
                (setter (-> any/c any/c any/c)))]
  [lens-view (-> lens? any/c any/c)]
  [lens-set (-> lens? any/c any/c any/c)]
  [lens-update (-> lens? any/c (-> any/c any/c) any/c)]
  [lens-chain (-> lens? ... lens?)]
  [list-ref-lens (-> natural-number/c lens?)]
  [dict-ref-lens (-> any/c lens?)]
  [glyph-lens (-> name/c lens?)]
  [layer-lens (->* () (name/c) lens?)]
  [contour-lens (-> natural-number/c lens?)]
  [component-lens (-> natural-number/c lens?)]
  [anchor-lens (-> natural-number/c lens?)]
  [guideline-lens (-> natural-number/c lens?)]
  [point-lens (-> natural-number/c lens?)]))

;;; Lens
;;; (lens (S -> A) (S A -> S))
(struct lens (getter setter))

; Lens S -> A
; produce the part of the object
(define (lens-view l o)
  ((lens-getter l) o))

; Lens S A -> S
; produce a new object where the part is v
(define (lens-set l o v)
  ((lens-setter l) o v))

; Lens S (A -> A) -> S
; produce a new object where the part is the result of applying proc to the old one
(define (lens-update l o proc)
  (lens-set l o (proc (lens-view l o))))

; Lens ... -> Lens
; join the lenses, from the outermost to the innermost
(define (lens-chain . ls)
  (foldr join-lenses (lens values (lambda (o v) v)) ls))

; Lens Lens -> Lens
(define (join-lenses outer inner)
  (lens (lambda (o) (lens-view inner (lens-view outer o)))
        (lambda (o v) (lens-set outer o (lens-set inner (lens-view outer o) v)))))


;;; Lenses for the fields of the structures
;;; (struct-lenses vec x y) defines and provides vec-x-lens and vec-y-lens

(define-syntax (struct-lenses stx)
  (syntax-case stx ()
    [(_ str field ...)
     (with-syntax ([(acc ...) (map (lambda (f) (format-id f "~a-~a" #'str f)) (syntax->list #'(field ...)))]
                   [(id ...) (map (lambda (f) (format-id f "~a-~a-lens" #'str f)) (syntax->list #'(field ...)))])
       #'(begin
           (provide id ...)
           (define id (lens (lambda (o) (acc o))
                            (lambda (o v) (struct-copy str o [field v])))) ...))]))

(struct-lenses font fontinfo groups kerning features glyphs layers lib data images)
(struct-lenses layer-info name color lib)
(struct-lenses glyph name advance unicodes note image layers lib)
(struct-lenses layer name guidelines anchors contours components)
(struct-lenses advance width height)
(struct-lenses image filename matrix color)
(struct-lenses guideline pos angle name color identifier)
(struct-lenses anchor pos name color identifier)
(struct-lenses contour identifier points)
(struct-lenses component base matrix identifier)
(struct-lenses point pos type smooth name identifier)
(struct-lenses vec x y)
(struct-lenses trans-mat x xy yx y x-offset y-offset)


;;; Lenses for the elements of lists and dictionaries

; Natural -> Lens
; the element of a list at the position i
(define (list-ref-lens i)
  (lens (lambda (l) (list-ref l i))
        (lambda (l v) (list-set l i v))))

; Any -> Lens
; the value of a key in a dictionary (fontinfo, groups, kerning, lib ...)
(define (dict-ref-lens k)
  (lens (lambda (d) (dict-ref d k))
        (lambda (d v) (dict-set d k v))))


;;; Lenses for the elements of the font structure

; Symbol -> Lens
; Font -> Glyph (or False, if the glyph isn't in the font)
; A glyph with another name is renamed, and it gets the unicodes of the new name
(define (glyph-lens name)
  (lens (lambda (f) (get-glyph f name))
        (lambda (f g)
          (insert-glyph f (if (eq? (glyph-name g) name)
                              g
                              (struct-copy glyph g [name name] [unicodes (unicode name)]))))))

; [Symbol] -> Lens
; Glyph -> Layer (or False, if the layer isn't in the glyph)
; A layer with another name is renamed
(define (layer-lens [name foreground])
  (lens (lambda (g) (get-layer g name))
        (lambda (g l) (set-layer g (struct-copy layer l [name name])))))

; Natural -> Lens
; Layer -> Contour, Component, Anchor or Guideline at the position i
(define (contour-lens i) (lens-chain layer-contours-lens (list-ref-lens i)))
(define (component-lens i) (lens-chain layer-components-lens (list-ref-lens i)))
(define (anchor-lens i) (lens-chain layer-anchors-lens (list-ref-lens i)))
(define (guideline-lens i) (lens-chain layer-guidelines-lens (list-ref-lens i)))

; Natural -> Lens
; Contour -> Point at the position i
(define (point-lens i) (lens-chain contour-points-lens (list-ref-lens i)))
