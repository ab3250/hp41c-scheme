
(module (s9fes rect)

(;export
  ;
  rect
  rect?
  rect-copy
  rect-x rect-y
  rect-wd rect-ht
  ;
  rect-x-end rect-y-end
  rect-x-min rect-y-min
  rect-x-max rect-y-max
  ;
  rect-bias! rect-scale!
  rect-bias rect-scale
  ;
  rect->list list->rect
  ;
  canvas->rect
  ;
  char-rect?
  char-canvas->rect)

(import scheme)
(import (chicken base))
(import (chicken type))
(import (chicken fixnum))
(import (s9fes char-canvas))

(include-relative "s9fes.char-canvas.types")

;char-rect is-a rect but char-canvas isn't-a canvas!

(: rect (integer integer integer integer -> rect))
(: rect? (* --> boolean))

(: rect-copy (rect -> rect))

(: rect-x (rect -> integer))
(: rect-y (rect -> integer))
(: rect-wd (rect -> integer))
(: rect-ht (rect -> integer))

(: rect-x-end (rect -> integer))
(: rect-y-end (rect -> integer))

(: rect-x-min (rect -> integer))
(: rect-y-min (rect -> integer))
(: rect-x-max (rect -> integer))
(: rect-y-max (rect -> integer))

(: rect-bias! (rect integer integer -> rect))
(: rect-scale! (rect real real -> rect))
(: rect-bias (rect integer integer -> rect))
(: rect-scale (rect real real -> rect))

(: rect->list (rect -> list))
(: list->rect (list -> rect))

(: canvas->rect (canvas -> rect))

(: char-rect? (* --> boolean))
(: char-canvas->rect (char-canvas -> rect))

;;

(define (rect x y w h) (*rect x y w h))
(define (rect? obj) (*rect? obj))

(define (rect-copy rt) (*rect (*rect-x rt) (*rect-y rt) (*rect-wd rt) (*rect-ht rt)))

(define (rect-x rt) (*rect-x rt))
(define (rect-y rt) (*rect-y rt))
(define (rect-wd rt) (*rect-wd rt))
(define (rect-ht rt) (*rect-ht rt))

(define (rect-x-end rt) (*rect-x-end rt))
(define (rect-y-end rt) (*rect-y-end rt))

(define (rect-x-min rt) (*rect-x-min rt))
(define (rect-y-min rt) (*rect-y-min rt))
(define (rect-x-max rt) (*rect-x-max rt))
(define (rect-y-max rt) (*rect-y-max rt))

(define (rect-bias! rt dx dy)
  (set! (vector-ref rt 0) (+ (vector-ref rt 0) dx))
  (set! (vector-ref rt 1) (+ (vector-ref rt 1) dy))
  rt )

(define (rect-scale! rt sx sy)
  (set! (vector-ref rt 2) (* (vector-ref rt 2) sx))
  (set! (vector-ref rt 3) (* (vector-ref rt 3) sy))
  rt )

(define (rect-bias rt dx dy) (rect-bias! (rect-copy rt) dx dy))
(define (rect-scale rt sx sy) (rect-scale! (rect-copy rt) sx sy))

(define (rect->list rt) (*rect->list rt))
(define (list->rect ls) (*list->rect ls))

(define (canvas->rect cv) (*canvas->rect cv))

(define (char-rect? obj) (*char-rect? obj))
(define (char-canvas->rect cv) (*char-canvas->rect cv))

) ;module (s9fes rect)
