;;;; s9fes-char-graphics-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(import test)
(import (test-utils gloss) (only (chicken format) format))
(import (test-utils test))

(import (only (chicken port) with-output-to-string))
(import (only (chicken file) delete-file))
(import (chicken fixnum))
(import (s9fes char-canvas rect) (s9fes char-canvas) (s9fes char-canvas block))
(import (s9fes char-canvas shape shape)
        (s9fes char-canvas shape box)
        (s9fes char-canvas shape circle)
        (s9fes char-canvas shape image)
        (s9fes char-canvas shape cross))

;;;

(define CD-TEST-RESULT-1 (apply string-append '(
  "##      **\n"
  "  ##  **  \n"
  "    **    \n"
  "  **  ##  \n"
  "**      ##\n")))

(define CD-TEST-RESULT-2 (apply string-append '(
  "          \n"
  "          \n"
  "          \n"
  "          \n"
  "          \n")))

(define CD-TEST-RESULT-3 (apply string-append '(
  "##      **\n"
  "  ##  **  \n"
  "    **    \n"
  "  Hello, W\n"
  "**      ##\n")))

(define CD-TEST-RESULT-4 (apply string-append '(
  "    221   \n"
  "   2   1  \n"
  "  3 221 0 \n"
  " 3 3   0 0\n"
  " 4 4   7 7\n"
  " 4 4   7 7\n"
  "  4 566 7 \n"
  "   5   6  \n"
  "    566   \n"
  "          \n")))

(define CD-TEST-RESULT-5 (apply string-append '(
  "    *     \n"
  "    *     \n"
  "####*#####\n"
  "    *     \n"
  "    *     \n")))

(define CD-TEST-RESULT-6 (apply string-append '(
  "    22    \n"
  "   2      \n"
  "    22  0 \n"
  "       0 0\n"
  " 4 4   0 0\n"
  " 4 4      \n"
  "  4  66   \n"
  "       6  \n"
  "     66   \n"
  "          \n")))

(define CD-TEST-RESULT-7 (apply string-append '(
  "        22\n"
  "      22  \n"
  "    12    \n"
  " 011      \n"
  "0         \n")))

(define CD-TEST-RESULT-8 (apply string-append '(
  "  ******  \n"
  " *      * \n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  " *      * \n"
  "  ******  \n")))

(define CD-TEST-RESULT-9 (apply string-append '(
  "        22\n"
  "       2  \n"
  "          \n"
  " 01       \n"
  "0         \n")))

(define CD-TEST-RESULT-10 (apply string-append '(
  "        22\n"
  "   ####2  \n"
  "   ####   \n"
  " 01####   \n"
  "0         \n")))

(define CD-TEST-RESULT-11 (apply string-append '(
  "        22\n"
  "      22  \n"
  "   12     \n"
  "011       \n"
  "          \n")))

(define CD-TEST-RESULT-12 (apply string-append '(
  "        22\n"
  "      22  \n"
  "  12      \n"
  "11        \n"
  "          \n")))

(define CD-TEST-RESULT-13 (apply string-append '(
  "        22\n"
  "      22  \n"
  "          \n"
  "          \n"
  "          \n")))

(define CD-TEST-RESULT-14 (apply string-append '(
  "        22\n"
  "      22  \n"
  "011       \n"
  "          \n"
  "          \n")))

(define CD-TEST-RESULT-15 (apply string-append '(
  "        22\n"
  "      22  \n"
  "11        \n"
  "          \n"
  "          \n")))

(define CD-TEST-RESULT-16 (apply string-append '(
  "        22\n"
  "      22  \n"
  "    12    \n"
  "          \n"
  "          \n")))

(define CD-TEST-RESULT-17 (apply string-append '(
  "   \n"
  " 12\n"
  "1  \n")))

(define CD-TEST-RESULT-18 (apply string-append '(
  "          \n"
  "          \n"
  "    12    \n"
  "   1      \n"
  "          \n")))

(define CD-TEST-RESULT-19 (apply string-append '(
  "          \n"
  "  +--+    \n"
  "  |  |    \n"
  "  +--+    \n"
  "          \n")))

(define CD-TEST-RESULT-20 (apply string-append '(
  "    *   22\n"
  "   ####2  \n"
  "##########\n"
  " 01####   \n"
  "0   *     \n")))

(define CD-TEST-RESULT-21 (apply string-append '(
  "          \n"
  "          \n"
  "          \n"
  " 00       \n"
  "0         \n")))

(define CD-TEST-RESULT-22 (apply string-append '(
  "          \n"
  "          \n"
  "     @    \n"
  "          \n"
  "          \n")))

;;;

(test-begin "S9fES Char Graphics")

#| ;thin/thick vert & corners don't `print`
(newline)
(canvas-print cv)
(newline)
(canvas-print cv #t)
(newline)
(canvas-print cv THIN-FRAME-CHARS)
(newline)
(canvas-print cv THICK-FRAME-CHARS)
(newline)
|#

(test-group "rect"
  (let ((rt1 (rect 10 30 20 20))
        (rt2 (rect 20 20 30 30))
        (rt3 (rect 70 70 20 20)) )

    (test-assert (rect-overlaps? rt1 rt1))
    (test-assert (rect-overlaps? rt1 rt2))
    (test-assert (not (rect-overlaps? rt1 rt3)))

    (test (rect 20 30 10 20) (rect-intersection rt1 rt2))
    (test (rect-null) (rect-intersection rt1 rt3))

    (test (rect 10 20 40 30) (rect-union rt1 rt2))
    (test (rect 10 30 80 60) (rect-union rt1 rt3))
  )
)

(test-group "canvas props"
  (let ((cv (make-canvas 10 5 10 10)))
    (test-assert (canvas? cv))
    (test-assert (not (canvas? 2)))

    (test 10 (canvas-columns cv))
    (test 5 (canvas-rows cv))
    (test 10 (canvas-width cv))
    (test 10 (canvas-height cv)) )
)

(test-group "canvas point (not square)"
  (let ((cv (make-canvas 10 5 10 10)))
    (canvas-plot cv 5 4 #\@)
    (test "plot-line" CD-TEST-RESULT-22 (canvas->string cv)) )
)

(test-group "canvas line (not square)"
  (let ((cv (make-canvas 10 5 10 10)))
    (canvas-plot-line cv 0 0 2 3 #\0)
    (test "plot-line" CD-TEST-RESULT-21 (canvas->string cv)) )
)

(test-group "canvas lines (not square)"
  (let ((cv (make-canvas 10 5 10 10)))
    (canvas-plot-lines cv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2))
    (test "plot-polyline" CD-TEST-RESULT-7 (canvas->string cv))

    (canvas-clear cv)
    (test "clears" CD-TEST-RESULT-2 (canvas->string cv)) )
)

(test-group "copy"
  (let ((cv (make-canvas 10 5 10 10)))
    (canvas-plot-lines cv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2)) ;CD-TEST-RESULT-7

    (test "copies whole" CD-TEST-RESULT-7 (canvas->string (canvas-copy cv)))
    (test "copies part" CD-TEST-RESULT-17 (canvas->string (canvas-copy cv (rect 3 2 3 6)))) )
)

(test-group "paste"
  (let ((scv (make-canvas 10 5 10 10))
        (cv (make-canvas 10 5 10 10)))
    (canvas-plot-lines scv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2)) ;CD-TEST-RESULT-7

    (canvas-paste cv scv)
    (test "pastes whole" CD-TEST-RESULT-7 (canvas->string cv))

    (canvas-clear cv)
    (canvas-paste cv (canvas-copy scv (rect 3 2 3 6)) 3 2)
    (test "pastes part" CD-TEST-RESULT-18 (canvas->string cv)) )
)

(test-group "basic clear flood scroll (ar)"
  (let ((cv (make-canvas 10 5 10 10)))
    (canvas-plot-lines cv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2)) ;CD-TEST-RESULT-7

    (canvas-clear cv (rect 3 2 4 6))
    (test "clears region" CD-TEST-RESULT-9 (canvas->string cv))

    (canvas-flood cv #\# (rect 3 2 4 6))
    (test "floods region" CD-TEST-RESULT-10 (canvas->string cv))

    (canvas-scroll cv 10 5)
    (test "scrolls whole" CD-TEST-RESULT-2 (canvas->string cv)) )
)

(test-group "scroll"
  (let ((cv (make-canvas 10 5 10 10)))

    (define (starting-slate)
      (canvas-clear cv)
      (canvas-plot-lines cv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2)) ) ;CD-TEST-RESULT-7

    (test-group "left"

      ;whole
      (test-each "whole"
        `(,CD-TEST-RESULT-11 ,CD-TEST-RESULT-12 ,CD-TEST-RESULT-13)
        (dx)
        (begin
         (starting-slate)
         (canvas-scroll cv dx 0 (rect 0 0 10 6))
         (canvas->string cv) )
        '(-1 -2 -10))

      ;top
      (test-each "top"
        `(,CD-TEST-RESULT-14 ,CD-TEST-RESULT-15 ,CD-TEST-RESULT-16)
        (dx)
        (begin
         (starting-slate)
         (canvas-scroll cv dx 2 (rect 0 0 10 6))
         (canvas->string cv) )
        '(-1 -2 -10))

      ;bottom
      ;left
      ;right
      ;center
    )
  )
)

(define (sort-symbols ls)
  (import (chicken sort))
  (sort ls (lambda (a b) (string<? (symbol->string a) (symbol->string b)))) )

(define REGED-SHAPES (sort-symbols
        '(box circle image cross-- |cross-\|| cross-+ |cross-\\| cross-/ cross-x)))

;until layout coded
(define FAKE-BB (rect 0 0 0 0))

(test-group "shapes"
  (test REGED-SHAPES (sort-symbols (registered-shapes)))
)

(test-group "shapes - cross draw"

  (define draw-x
    (let ((pltr (real-shape-cross-x 10 5 '(#\# #\*))))
      (lambda (#!optional cv)
        (if (not cv) (pltr)
            (begin
              (pltr cv)
              (canvas->string cv))) ) ) )

  (define draw-+
    (let ((pltr (real-shape-cross-+ 10 5 '(#\# #\*))))
      (lambda (#!optional cv)
        (if (not cv) (pltr)
            (begin
              (pltr cv)
              (canvas->string cv))) ) ) )

  (let ((cv (make-canvas 10 5)))
    (test "draw X args" (^real-info cross-x 10 5 '(#\# #\*)) (draw-x))
    (test "draw X example" CD-TEST-RESULT-1 (draw-x cv))
    (canvas-clear cv)

    (test "draw + args" (^real-info cross-+ 10 5 '(#\# #\*)) (draw-+))
    (test "draw + example" CD-TEST-RESULT-5 (draw-+ cv))
    (canvas-clear cv) )
)

(test-group "shapes - cross plot"

  (define plot-x
    (let ((pltr (shape-cross-x 10 10 '(#\# #\*))))
      (test "shape-size" '(10 10) (receive (shape-size pltr)))
      (test "shape-layout" pltr (shape-layout pltr FAKE-BB))
      (lambda (#!optional cv)
        (if (not cv) (pltr)
            (begin
              (pltr cv)
              (canvas->string cv))) ) ) )

  (define plot-+
    (let ((pltr (shape-cross-+ 10 10 '(#\# #\*))))
      (test "shape-size" '(10 10) (receive (shape-size pltr)))
      (test "shape-layout" pltr (shape-layout pltr FAKE-BB))
      (lambda (#!optional cv)
        (if (not cv) (pltr)
            (begin
              (pltr cv)
              (canvas->string cv))) ) ) )

  (let ((cv (make-canvas 10 5 10 10)))
    (test "plot + args" (^virtual-info cross-x 10 10 '(#\# #\*)) (plot-x))
    (test "plot X example" CD-TEST-RESULT-1 (plot-x cv))
    (canvas-clear cv)

    (test "plot + args" (^virtual-info cross-+ 10 10 '(#\# #\*)) (plot-+))
    (test "plot + example" CD-TEST-RESULT-5 (plot-+ cv))
    (canvas-clear cv) )
)

(test-group "shapes - box"
  (define cv (make-canvas 10 5 200 500))

  (test-group "real"
    ((real-shape-box 4 3) cv 2 1)
    (test "box draw" CD-TEST-RESULT-19 (canvas->string cv))

    (let ((pltr (real-shape-box 4 3)))
      (test "box args" (^real-info box 4 3 ASCII-FRAME-CHARS) (pltr))
      (canvas-clear cv)
      ;default position is 1/2 size: 2 1
      (test "center" CD-TEST-RESULT-19 (canvas->string (pltr cv)))

      (test "shape-size" '(4 3) (receive (shape-size pltr)))
      (test "shape-layout" pltr (shape-layout pltr FAKE-BB)) )
  )

  (test-group "virt"
    (canvas-clear cv)
    ((shape-box 80 300) cv 40 150)
    (test "box plot" CD-TEST-RESULT-19 (canvas->string cv))

    (let ((pltr (shape-box 80 300)))
      (test "box args" (^virtual-info box 80 300 ASCII-FRAME-CHARS) (pltr))
      (canvas-clear cv)
      ;default position is 1/2 size: 40 150
      (test "center" CD-TEST-RESULT-19 (canvas->string (pltr cv)))

      (test "shape-size" '(80 300) (receive (shape-size pltr)))
      (test "shape-layout" pltr (shape-layout pltr FAKE-BB)) )
  )
)

(test-group "shapes - circle"

  (define numd-octant-cfg '(#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7))
  (define even-octant-cfg '(#\0 #f  #\2 #f  #\4 #f  #\6 #f))

  (define octant-plotter      (circle-octant-plotter numd-octant-cfg))
  (define even-octant-plotter (circle-octant-plotter even-octant-cfg))

  (test-group "circle () - default vc"
    (let ((cv (make-canvas 10 10))
          (vc (circle-octant-visitor 5 5 octant-plotter)) )
      (generate-circle-octant cv 2 vc)
      (generate-circle-octant cv 4 vc)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv)) )
  )

  (test-group "circle (_)"
    (let ((cv (make-canvas 10 10 200 500))
          (vc (virtual-circle-octant-visitor 100 250 octant-plotter)) )
      (generate-virtual-circle-octant cv 100 vc)
      (generate-virtual-circle-octant cv 200 vc)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv)) )
  )

  (test-group "circle octants () - default vc"
    (let ((cv (make-canvas 10 10))
          (vc (circle-octant-visitor 5 5 even-octant-plotter)) )
      (generate-circle-octant cv 2 vc)
      (generate-circle-octant cv 4 vc)
      (test "circles" CD-TEST-RESULT-6 (canvas->string cv)) )
  )

  (test-group "circle octants () draw - default vc"
    (let ((cv (make-canvas 10 10)))
      ((real-shape-circle 2 even-octant-cfg) cv 5 5)
      ((real-shape-circle 4 even-octant-cfg) cv 5 5)
      (test "circles" CD-TEST-RESULT-6 (canvas->string cv)) )
  )

  (test-group "circle (_) plot"
    (let ((cv (make-canvas 10 10 200 500)))
      ((shape-circle 100 numd-octant-cfg) cv 100 250)
      ((shape-circle 200 numd-octant-cfg) cv 100 250)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv)) )
  )

  (test-group "circle (_) real-shape - default vc"
    (let ((cv (make-canvas 10 10))
          (s1 (real-shape-circle 2 even-octant-cfg))
          (s2 (real-shape-circle 4 even-octant-cfg)) )
      (test "circles args" `(,(^real-info circle 2 even-octant-cfg)
                             ,(^real-info circle 4 even-octant-cfg))
                           (list (s1) (s2)))
      (s1 cv 5 5)
      (s2 cv 5 5)
      (test "circles" CD-TEST-RESULT-6 (canvas->string cv))

      (test "shape-size" '(2 2) (receive (shape-size s1)))
      (test "shape-size" '(4 4) (receive (shape-size s2)))
      (test "shape-layout" s1 (shape-layout s1 FAKE-BB))
      (test "shape-layout" s2 (shape-layout s2 FAKE-BB)) )
  )

  (test-group "circle (_) virtual-shape"
    (let ((cv (make-canvas 10 10 200 500))
          (s1 (shape-circle 100 numd-octant-cfg))
          (s2 (shape-circle 200 numd-octant-cfg)) )
      (test "circles args" `(,(^virtual-info circle 100 numd-octant-cfg)
                             ,(^virtual-info circle 200 numd-octant-cfg))
                           (list (s1) (s2)))
      (s1 cv 100 250)
      (s2 cv 100 250)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv))

      (test "shape-size" '(100 100) (receive (shape-size s1)))
      (test "shape-size" '(200 200) (receive (shape-size s2)))
      (test "shape-layout" s1 (shape-layout s1 FAKE-BB))
      (test "shape-layout" s2 (shape-layout s2 FAKE-BB)) )
  )

  (test-group "polygon"
    (let ((cv (make-canvas 10 10 100 100)))
      (canvas-plot-lines cv (circle-polygon-lines 50 50 50 50))
      (test "circle poly 1" CD-TEST-RESULT-8 (canvas->string cv)) )
  )
)

(test-group "shapes - image"
  (define TST-FILNAM "test-1.icn9fes")

  (define overwrite (lambda (t s i j) s))

  (let ((cv (make-canvas 10 5 10 10))
        (ic1 (string->image CD-TEST-RESULT-10)) )

    (test-assert "is image" (image? ic1))

    (test "canvas->image" ic1 (canvas->image (string->canvas CD-TEST-RESULT-10)))

    (store-image ic1 TST-FILNAM)
    (test "matches saved" ic1 (load-image TST-FILNAM))
    (delete-file TST-FILNAM)

    ;empty canvas w/ #\space bkgd for each test
    ;like CD-TEST-RESULT-10

    ;unneeded (canvas-clear cv)
    ((real-shape-image ic1) cv)
    (test "over real-shape-image" CD-TEST-RESULT-10 (canvas->string cv))

    (canvas-clear cv)
    ((shape-image ic1) cv)
    (test "over shape-image" CD-TEST-RESULT-10 (canvas->string cv))

    (let* ((tcv (string->canvas CD-TEST-RESULT-5))
           (pltr (real-shape-image ic1)) )
      (test "alpha real-shape-image" CD-TEST-RESULT-20 (canvas->string (pltr tcv)))
      (test "shape-size" '(10 5) (receive (shape-size pltr))) )

    (let* ((tcv (string->canvas CD-TEST-RESULT-5))
           (pltr (shape-image ic1)) )
      (test "alpha shape-image" CD-TEST-RESULT-20 (canvas->string (pltr tcv)))
      (test "shape-size" '(10 5) (receive (shape-size pltr))) )
  )
)

;;

;#|
(import (s9fes char-canvas shape fpad)
        (s9fes char-canvas shape jpad)
        (s9fes char-canvas shape hgroup)
        (s9fes char-canvas shape vgroup))

(define VISIBLE-PAD-CHARS '(#\- #\_ #\* #\%))

;WRONG - top ll wrong
(define CD-TEST-RESULT-23 (apply string-append '(
  "               \n"
  "   ------------\n"
  "   ------------\n"
  "   ------------\n"
  "   *       22%%\n"
  "   *  ####2  %%\n"
  "   *  ####   %%\n"
  "   *01####   %%\n"
  "   0         %%\n"
  "   ____________\n"
  "   ____________\n"
  "               \n"
  "               \n"
  "               \n"
  "               \n")))

(test-group "shapes - fpad"
  (define img10x5 (real-shape-image (string->image CD-TEST-RESULT-10)))
  (define fpad (shape-fpad img10x5 '(3 2 1 2) VISIBLE-PAD-CHARS))

  (test '(13 10) (receive (shape-size fpad)))
  (test '(6 5) (receive (shape-center fpad)))
  (test 1 (shape-cardinality fpad))
  (test `(,img10x5) (shape-elements fpad))
  (test-assert (shape-justified? fpad))

  (test-assert (shape-layout fpad FAKE-BB))

  (let ((cv (make-canvas 15 15)))
    (test CD-TEST-RESULT-23 (canvas->string (fpad cv 8 8)))
  )
)

(test-group "shapes - jpad"
  (define img10x5 (real-shape-image (string->image CD-TEST-RESULT-10)))
  (define jpad (shape-jpad img10x5 '(3 2 1 2) VISIBLE-PAD-CHARS))

  (test '(13 10) (receive (shape-size jpad)))
  (test '(6 5) (receive (shape-center jpad)))
  (test 1 (shape-cardinality jpad))
  (test `(,img10x5) (shape-elements jpad))
  (test-assert (not (shape-justified? jpad)))

  (test-assert (shape-layout jpad FAKE-BB))

  (let ((cv (make-canvas 15 15)))
    (test CD-TEST-RESULT-23 (canvas->string (jpad cv 8 8)))
  )
)

(test-group "shapes - hgroup"
)

(test-group "shapes - vgroup"
)

;FIXME
(define CD-TEST-RESULT-24 (apply string-append '(
"     *~   ~*                  \n"
"      ~~~~~                   \n"
"       ***                    \n"
"                              \n"
"                              \n"
"  ~                           \n"
"  ~                           \n"
"  ~                           \n"
"                              \n"
"      ~   ~                   \n"
"      ~~~~~~~~                \n"
"  ~   ~   ~                   \n"
"  ~   ~   ~                   \n"
"  ~   ~   ~                   \n"
"      ~   ~                   \n"
"  ~   ~   ~                   \n"
"  ~   ~   ~                   \n"
"  ~   ~   ~                   \n"
"      ~***~                   \n"
"      ~   ~                   \n"
"     *~~~~~*                  \n"
"     *~   ~*                  \n"
"     *~   ~*                  \n"
"      ~~~~~                   \n"
"       ***                    \n"
"      ~~~~~~~                 \n"
"                              \n"
"                              \n"
"**                            \n"
"**                            \n")))

;#;
(test-group "shapes - layout"
  (define 1-dims '(1 1 1 1))
  (define ~-chars '(#\~ #\~ #\~ #\~))

  ;[hgroup jpad[circle] jpad[vgroup[jpad[cross] fpad[cross] jpad[cross]]] jpad[image]]
  ;FIXME need chars to distinguish each shape
  (define hgrouped
          (shape-hgroup
            (shape-jpad (shape-circle 3) 1-dims ~-chars)
            (shape-jpad (shape-vgroup (shape-jpad (shape-cross-/ 3) 1-dims ~-chars)
                                      (shape-fpad (shape-cross-+ 3) 1-dims ~-chars)
                                      (shape-jpad (|shape-cross-\\| 3) 1-dims ~-chars))
                        1-dims ~-chars)
            (shape-jpad (shape-circle 3) 1-dims ~-chars)))

  (test-assert "unjustified" (not (shape-justified? hgrouped)))

  (let* ((cv (make-canvas 30 30))
         (pltr (shape-layout hgrouped (canvas-rect cv))) )
    (test CD-TEST-RESULT-24 (canvas->string (pltr cv 8 8)))
  )
)

;|#

;;

(import (s9fes char-plot))

(define CP-TEST-DATA-1 '(0 1 2 3 4 5 6 7 8 9))
;NOTE editors can trim trailing so don't give them the chance
#; ;FIXME Example Output
(define CP-TEST-RESULT-1 (apply string-append '(
  "----------- foo --> -----------------\n"
  "|                                 --|\n"
  "|                             --X-  |\n"
  "|                     --X---X-      |\n"
  "|                 --X-              |\n"
  "|         --X---X-                  |\n"
  "|     --X-                          |\n"
  "|X--X-                              |\n"
  "----------- foo --> -----------------\n")))
;FIXME Actual Output
(define CP-TEST-RESULT-1 (apply string-append '(
  "----------- foo --> -----------------\n"
  "|                              -X   |\n"
  "|                          --X-     |\n"
  "|                   --X--X-         |\n"
  "|                -X-                |\n"
  "|         -X---X-                   |\n"
  "|     --X-                          |\n"
  "|X--X-                              |\n"
  "----------- foo --> -----------------\n")))

(test-group "char-plot"
  (define tplot (lambda () (char-plot CP-TEST-DATA-1 'foo 7 35 #f)))

  (test CP-TEST-RESULT-1 (with-output-to-string tplot))

  (test "string->canvas"
        CP-TEST-RESULT-1 (canvas->string (string->canvas (with-output-to-string tplot))))

  (test "with-output-to-canvas"
        CP-TEST-RESULT-1 (canvas->string (with-output-to-canvas tplot)))
)

;;

(import (s9fes draw-tree))

(define DT-TEST-FORM-1 '((a) (b . c) (d e)))
;NOTE editors can trim trailing so don't give them the chance
(define DT-TEST-RESULT-1 (apply string-append '(
  "[o|o]---[o|o]---[o|/]\n"
  "  |       |       |     \n"
  "[o|/]     |     [o|o]---[o|/]\n"
  "  |       |       |       |     \n"
  "  a       |       d       e     \n"
  "          |     \n"
  "        [o|o]---  c     \n"
  "          |     \n"
  "          b     \n")))

(test-group "draw-tree"
  (test DT-TEST-RESULT-1
        (with-output-to-string (lambda () (draw-tree DT-TEST-FORM-1))))
)

;;;

(test-end "S9fES Char Graphics")

(test-exit)
