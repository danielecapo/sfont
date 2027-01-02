#lang racket/base

; AI-written: everything comes from the bezier library, except the procedures for beziers as
; lists of vec, that are still used by parametric, fontmath and the type1 export.
; When the two have a procedure with the same name, it is the one of the bezier library

(require bezier
         (except-in "private/geom/bezier.rkt"
                    bezier-intersection
                    bezier-subtract
                    bezier-union
                    clockwise
                    clockwise?
                    line-segment?
                    segment-intersect-hor
                    split-at-point)
         "private/geom/bezier-group.rkt")

(provide (all-from-out bezier
                       "private/geom/bezier.rkt"
                       "private/geom/bezier-group.rkt"))
