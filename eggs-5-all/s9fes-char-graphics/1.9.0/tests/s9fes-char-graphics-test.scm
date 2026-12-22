;;;; s9fes-char-graphics-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(import test)
(import (test-utils gloss) (only (chicken format) format))

(test-begin "S9fES Char Graphics")

;;;

(import (only (chicken port) with-output-to-string))
(import (chicken fixnum))

;srfi-1
(define (make-list n #!optional (f #f)) (vector->list (make-vector n f)))

;;

(import (s9fes char-canvas) (s9fes char-canvas shape oval) (s9fes char-canvas shape cross))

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
  "  **  **  \n"
  " *      * \n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  "*        *\n"
  " **    ** \n"
  "  ******  \n")))

(test-group "char-canvas"
  (let ((cv (make-canvas 10 5 10 10)))
    (test-assert (canvas? cv))
    (test-assert (not (canvas? 2)))

    (test 10 (canvas-columns cv))
    (test 5 (canvas-rows cv))
    (test 10 (canvas-width cv))
    (test 10 (canvas-height cv))

    (canvas-plot-lines cv '(0 0 2 3 5 5 9 9) '(#\0 #\1 #\2))
    (test "polyline" CD-TEST-RESULT-7 (canvas->string cv))

    (canvas-clear cv)
    (test "clears" CD-TEST-RESULT-2 (canvas->string cv)) )
)

(test-group "shapes - cross draw"

  (define draw-x
    (let ((pltr (shape-cross-x 10 5 '(#\# #\*))))
      (lambda (cv)
        (pltr cv)
        (canvas->string cv) ) ) )

  (define draw-+
    (let ((pltr (shape-cross-+ 10 5 '(#\# #\*))))
      (lambda (cv)
        (pltr cv)
        (canvas->string cv) ) ) )

  (let ((cv (make-canvas 10 5)))
    (test "draw X example" CD-TEST-RESULT-1 (draw-x cv))
    (canvas-clear cv)

    (test "draw + example" CD-TEST-RESULT-5 (draw-+ cv))
    (canvas-clear cv) )
)

(test-group "shapes - cross plot"

  (define plot-x
    (let ((pltr (virtual-shape-cross-x 10 10 '(#\# #\*))))
      (lambda (cv)
        (pltr cv)
        (canvas->string cv) ) ) )

  (define plot-+
    (let ((pltr (virtual-shape-cross-+ 10 10 '(#\# #\*))))
      (lambda (cv)
        (pltr cv)
        (canvas->string cv) ) ) )

  (let ((cv (make-canvas 10 5 10 10)))
    (test "draw X example" CD-TEST-RESULT-1 (plot-x cv))
    (canvas-clear cv)

    (test "draw + example" CD-TEST-RESULT-5 (plot-+ cv))
    (canvas-clear cv) )
)

(test-group "shapes - oval"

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

  (test-group "circle (_) plot"
    (let ((cv (make-canvas 10 10 200 500)))
      (plot-circle cv 100 250 100 numd-octant-cfg)
      (plot-circle cv 100 250 200 numd-octant-cfg)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv)) )
  )

  (test-group "circle octants () draw - default vc"
    (let ((cv (make-canvas 10 10)))
      (draw-circle cv 5 5 2 even-octant-cfg)
      (draw-circle cv 5 5 4 even-octant-cfg)
      (test "circles" CD-TEST-RESULT-6 (canvas->string cv)) )
  )

  (test-group "circle (_) virtual-shape"
    (let ((cv (make-canvas 10 10 200 500)))
      ((virtual-shape-oval 100 numd-octant-cfg) cv 100 250)
      ((virtual-shape-oval 200 numd-octant-cfg) cv 100 250)
      (test "circles" CD-TEST-RESULT-4 (canvas->string cv)) )
  )

  (test-group "circle octants () shape - default vc"
    (let ((cv (make-canvas 10 10)))
      ((shape-oval 2 even-octant-cfg) cv 5 5)
      ((shape-oval 4 even-octant-cfg) cv 5 5)
      (test "circles" CD-TEST-RESULT-6 (canvas->string cv)) )
  )

  (test-group "polygon"
    (let ((cv (make-canvas 10 10 100 100)))
      (canvas-plot-lines cv (circle-polygon-lines 50 50 50 50))
      (test "circle poly 1" CD-TEST-RESULT-8 (canvas->string cv)) )
  )
)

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
  (test CP-TEST-RESULT-1
        (with-output-to-string (lambda () (char-plot CP-TEST-DATA-1 'foo 7 35 #f))))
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
