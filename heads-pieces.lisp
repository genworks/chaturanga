;;; heads-pieces.lisp -- in-house, not handed over: makes *cs-heads-symbols*, the flat board's
;;; "Heads" pieces, from the 3D pieces' own meshes.  The look is the user's pick of 2026-12-03
;;; from a sheet of twenty (tmp-shots/chess-pieces/flat-study, variant 3d): the head of each
;;; piece alone, in true side elevation, scaled up to the square (the king's crown and cross, the
;;; queen's coronet, the rook's battlements, the bishop's miter, the knight's head, the pawn's
;;; ball), lit by one soft light from the upper left.
;;;
;;; How: a piece is turned as hlr-pieces.lisp turns it and looked at from the side; its triangles
;;; are drawn into a depth-tested grid of 2.5 mm cells holding the light on the nearest surface;
;;; the grid above the line where the head begins is traced into closed paths: the head, its
;;; shadow side, its deep shadow, its highlight.  The symbol fills the head, lays the three tones
;;; over it blurred and clipped to it, and strokes the outline.  Coordinates are written in the
;;; square's own 0-100 box, one decimal.
;;;
;;; The light is worked out from normals made here (the faces that meet at a corner within 42
;;; degrees, averaged, and turned toward the eye): the piece file's own normals point into the
;;; piece, are not unit length, and on the knight and the rook do not light truly.
;;;
;;; Run in a Gendl room with yason (the engine room, SBCL), after the piece files are written:
;;;   (load "/projects/gw/chaturanga/heads-pieces.lisp")
;;;   (hdp-symbols-string)     ; => the text of *cs-heads-symbols*'s string
;;; then put that string in source/flat-board.lisp's (defparameter *cs-heads-symbols* ...).  Again
;;; only when a piece's shape or a ruling on the look changes.

(in-package :gdl-user)

(load (merge-pathnames "hlr-pieces.lisp" (or *load-truename* "/projects/gw/chaturanga/")))

(defparameter *hdp-head-from* '(("K" . 0.56) ("Q" . 0.57) ("R" . 0.55) ("B" . 0.55) ("N" . 0.46) ("P" . 0.52))
  "The share of the piece's height, from the bottom, where its head begins.")
(defparameter *hdp-head-size* '(("K" . 1.0) ("Q" . 0.97) ("R" . 0.9) ("B" . 0.92) ("N" . 0.97) ("P" . 0.72))
  "Each head's size against the largest that fits 84% of the square.")
(defparameter *hdp-foot* 92 "Where every head stands in the square's 0-100 box, so a smaller head reads as a smaller piece.")
(defparameter *hdp-light* '(-0.5 0.62 0.6)
  "Where the light comes from, in the picture's own frame: (right up toward-the-eye).")
(defparameter *hdp-ambient* 0.22)
(defparameter *hdp-t1* 0.52 "Light below this is the shadow side.")
(defparameter *hdp-t2* 0.34 "Light below this is deep shadow.")
(defparameter *hdp-th* 0.93 "Light above this is the highlight.")
(defparameter *hdp-eye* '(-1 0 0) "From the piece toward the eye: level, at -x (the knight faces left).")

(defun hdp-mesh (json kind)
  "KIND's triangles, each (p0 p1 p2 shade): points in mm, and the face's shade (1 unless the
piece file marks it darker, as it does the walls of the bishop's cut)."
  (let* ((k (gethash kind (gethash "kinds" json))) (out nil))
    (dolist (g (append (gethash "groups" k) (gethash "shaded" k)) (nreverse out))
      (let* ((piv (or (gethash "pivot" g) '(0 0 0)))
             (p (coerce (gethash "p" g) 'vector))
             (shade (or (gethash "shade" g) 1)))
        (flet ((pt (i) (list (+ (first piv) (aref p (* 3 i))) (+ (second piv) (aref p (+ 1 (* 3 i))))
                             (+ (third piv) (aref p (+ 2 (* 3 i)))))))
          (loop for (a b c) on (gethash "i" g) by #'cdddr
                do (push (list (pt a) (pt b) (pt c) shade) out)))))))

(defun hdp-turn (tris degrees)
  "TRIS turned about Z."
  (if (zerop degrees)
      tris
      (let* ((a (* degrees (/ pi 180))) (c (cos a)) (s (sin a)))
        (flet ((r (p) (list (- (* c (first p)) (* s (second p))) (+ (* s (first p)) (* c (second p))) (third p))))
          (mapcar (lambda (tr) (list (r (first tr)) (r (second tr)) (r (third tr)) (fourth tr))) tris)))))

(defun hdp-smooth (tris &optional (crease-degrees 42))
  "TRIS as (p0 p1 p2 n0 n1 n2 shade): at each corner a unit normal, the area-weighted mean of
the faces that meet there (within 0.5 mm) and lie within CREASE-DEGREES of the corner's own."
  (let* ((at (make-hash-table :test 'equal))
         (cosc (cos (* crease-degrees (/ pi 180))))
         (faces (mapcar (lambda (tr)
                          (let ((g (hlrp-cross (mapcar #'- (second tr) (first tr)) (mapcar #'- (third tr) (first tr)))))
                            (if (every #'zerop g) (list (list 0 0 1) (list 0 0 0)) (list (hlrp-unit g) g))))
                        tris)))
    (flet ((key (p) (list (round (first p) 0.5) (round (second p) 0.5) (round (third p) 0.5))))
      (loop for tr in tris for f in faces
            do (dolist (p (subseq tr 0 3)) (push f (gethash (key p) at))))
      (loop for tr in tris for f in faces
            collect (flet ((n (p)
                             (let ((sum (list 0 0 0)))
                               (dolist (g (gethash (key p) at))
                                 (when (> (hlrp-dot (first g) (first f)) cosc)
                                   (setf sum (mapcar #'+ sum (second g)))))
                               (if (every #'zerop sum) (first f) (hlrp-unit sum)))))
                      (list (first tr) (second tr) (third tr) (n (first tr)) (n (second tr)) (n (third tr)) (fourth tr)))))))

(defstruct hdp-img x0 y0 c nx ny cov inten)

(defun hdp-raster (tris &key (c 2.5d0))
  "TRIS (hdp-smooth) seen from *hdp-eye*, drawn into a grid of C mm cells: which cells the piece
covers, and the light (0 to 1) on the nearest surface in each."
  (let ((*hlrp-eye* *hdp-eye*))
    (multiple-value-bind (right up) (hlrp-basis)
      (let* ((d (hlrp-unit *hdp-eye*))
             (l (hlrp-unit (mapcar (lambda (r u e) (+ (* (first *hdp-light*) r) (* (second *hdp-light*) u) (* (third *hdp-light*) e)))
                                   right up d)))
             (proj (mapcar (lambda (tr)
                             (destructuring-bind (p0 p1 p2 n0 n1 n2 sh) tr
                               ;; the nearest surface of a closed solid faces the eye, so a normal
                               ;; that points away is turned round
                               (flet ((v (p n) (let ((n (if (minusp (hlrp-dot n d)) (mapcar #'- n) n)))
                                                 (list (hlrp-dot p right) (hlrp-dot p up) (hlrp-dot p d)
                                                       (* sh (+ *hdp-ambient* (* (- 1 *hdp-ambient*) (max 0 (hlrp-dot n l)))))))))
                                 (list (v p0 n0) (v p1 n1) (v p2 n2)))))
                           tris))
             (xs (loop for tr in proj append (mapcar #'first tr)))
             (ys (loop for tr in proj append (mapcar #'second tr)))
             (x0 (- (reduce #'min xs) c)) (y0 (- (reduce #'min ys) c))
             (nx (+ 3 (ceiling (- (reduce #'max xs) x0) c))) (ny (+ 3 (ceiling (- (reduce #'max ys) y0) c)))
             (cov (make-array (list nx ny) :element-type 'bit :initial-element 0))
             (dep (make-array (list nx ny) :element-type 'double-float :initial-element -1d30))
             (inten (make-array (list nx ny) :element-type 'double-float :initial-element 0d0)))
        (dolist (tr proj)
          (destructuring-bind ((ax ay az ai) (bx by bz bi) (cx cy cz ci)) tr
            (let ((den (- (* (- by cy) (- ax cx)) (* (- bx cx) (- ay cy)))))
              (unless (< (abs den) 1d-12)
                (loop for i from (max 0 (floor (- (min ax bx cx) x0) c)) to (min (1- nx) (ceiling (- (max ax bx cx) x0) c))
                      do (loop for j from (max 0 (floor (- (min ay by cy) y0) c)) to (min (1- ny) (ceiling (- (max ay by cy) y0) c))
                               do (let* ((px (+ x0 (* c (+ i 0.5)))) (py (+ y0 (* c (+ j 0.5))))
                                         (l1 (/ (+ (* (- by cy) (- px cx)) (* (- cx bx) (- py cy))) den))
                                         (l2 (/ (+ (* (- cy ay) (- px cx)) (* (- ax cx) (- py cy))) den))
                                         (l3 (- 1 l1 l2)))
                                    (when (and (>= l1 -1d-9) (>= l2 -1d-9) (>= l3 -1d-9))
                                      (let ((z (coerce (+ (* l1 az) (* l2 bz) (* l3 cz)) 'double-float)))
                                        (when (> z (aref dep i j))
                                          (setf (aref dep i j) z
                                                (aref cov i j) 1
                                                (aref inten i j) (coerce (+ (* l1 ai) (* l2 bi) (* l3 ci)) 'double-float))))))))))))
        (make-hdp-img :x0 x0 :y0 y0 :c c :nx nx :ny ny :cov cov :inten inten)))))

(defun hdp-area (pts)
  (abs (/ (loop for (a b) on (append pts (list (first pts))) while b
                sum (- (* (first a) (second b)) (* (first b) (second a))))
          2)))

(defun hdp-loops (img pred &key (tol 2.5d0) (min-area 150))
  "Closed loops, lists of (x y) in screen mm, round the cells where (PRED i j) holds: the cells'
boundary chained into loops, each simplified; a loop smaller than MIN-AREA mm2 is dropped."
  (let* ((nx (hdp-img-nx img)) (ny (hdp-img-ny img)) (x0 (hdp-img-x0 img)) (y0 (hdp-img-y0 img)) (c (hdp-img-c img))
         (next (make-hash-table :test 'equal)) (loops nil))
    (flet ((in (i j) (and (< -1 i nx) (< -1 j ny) (funcall pred i j)))
           (edge (a b) (push b (gethash a next))))
      (dotimes (i nx)
        (dotimes (j ny)
          (when (in i j)
            (unless (in i (1- j)) (edge (list i j) (list (1+ i) j)))
            (unless (in (1+ i) j) (edge (list (1+ i) j) (list (1+ i) (1+ j))))
            (unless (in i (1+ j)) (edge (list (1+ i) (1+ j)) (list i (1+ j))))
            (unless (in (1- i) j) (edge (list i (1+ j)) (list i j)))))))
    (loop for start = (block find (maphash (lambda (k v) (when v (return-from find k))) next) nil)
          while start
          do (let ((loop-pts nil) (at start))
               (loop (let ((nb (pop (gethash at next))))
                       (unless nb (return))
                       (push at loop-pts)
                       (setf at nb)
                       (when (equal at start) (return))))
               (let* ((pts (mapcar (lambda (q) (list (+ x0 (* c (first q))) (+ y0 (* c (second q))))) (nreverse loop-pts)))
                      (simple (when (> (length pts) 3)
                                (let* ((a (first pts))
                                       (far (loop with bi = 0 with bd = -1 for p in pts for i from 0
                                                  do (let ((dd (+ (expt (- (first p) (first a)) 2) (expt (- (second p) (second a)) 2))))
                                                       (when (> dd bd) (setf bd dd bi i)))
                                                  finally (return bi))))
                                  (append (hlrp-dp (subseq pts 0 (1+ far)) tol)
                                          (rest (hlrp-dp (append (subseq pts far) (list a)) tol)))))))
                 (when (and (> (length simple) 3) (> (hdp-area (butlast simple)) min-area))
                   (push (butlast simple) loops)))))
    (nreverse loops)))

(defun hdp-kind (json kind)
  "(values head shadow deep highlight) for KIND: path data in the square's 0-100 box, y down."
  (let* ((tris (hdp-smooth (hdp-turn (hdp-mesh json kind) (cdr (assoc kind *hlrp-turns* :test #'string=)))))
         (img (hdp-raster tris))
         (cov (hdp-img-cov img)) (inten (hdp-img-inten img))
         (nx (hdp-img-nx img)) (ny (hdp-img-ny img))
         (jmin (loop for j below ny when (loop for i below nx thereis (= 1 (aref cov i j))) return j))
         (jmax (loop for j from (1- ny) downto 0 when (loop for i below nx thereis (= 1 (aref cov i j))) return j))
         (jcut (+ jmin (floor (* (cdr (assoc kind *hdp-head-from* :test #'string=)) (- jmax jmin))))))
    (flet ((on (i j) (and (>= j jcut) (= 1 (aref cov i j)))))
      (let* ((out (hdp-loops img #'on :min-area 60))
             (s1 (hdp-loops img (lambda (i j) (and (on i j) (< (aref inten i j) *hdp-t1*)))))
             (s2 (hdp-loops img (lambda (i j) (and (on i j) (< (aref inten i j) *hdp-t2*)))))
             (hi (hdp-loops img (lambda (i j) (and (on i j) (> (aref inten i j) *hdp-th*)))))
             (xs (loop for lp in out append (mapcar #'first lp)))
             (ys (loop for lp in out append (mapcar #'second lp)))
             (bx0 (reduce #'min xs)) (bx1 (reduce #'max xs)) (by0 (reduce #'min ys)) (by1 (reduce #'max ys))
             (s (* (cdr (assoc kind *hdp-head-size* :test #'string=))
                   (min (/ 84 (- by1 by0)) (/ 84 (- bx1 bx0)))))
             (cx (/ (+ bx0 bx1) 2)))
        (flet ((d (loops)
                 (with-output-to-string (o)
                   (dolist (lp loops)
                     (format o "M~{~a~^L~}Z"
                             (mapcar (lambda (p) (format nil "~a ~a" (hlrp-fmt (+ 50 (* s (- (first p) cx))))
                                                         (hlrp-fmt (- *hdp-foot* (* s (- (second p) by0))))))
                                     lp))))))
          (values (d out) (d s1) (d s2) (d hi)))))))

(defun hdp-symbols-string (&key (json (yason:parse (uiop:read-file-string *hlrp-pieces*))))
  "The hidden SVG holding the six symbols, hd-K .. hd-P, colored by the CSS variables the page
sets on a piece (.chess-g): --hf the head, --h1 its shadow side, --h2 deep shadow, --hh the
highlight, --ho the outline."
  (with-output-to-string (o)
    (format o "<svg xmlns='http://www.w3.org/2000/svg' width='0' height='0' style='position:absolute;width:0;height:0;overflow:hidden' aria-hidden='true' focusable='false'><defs><filter id='hd-blur' x='-20%' y='-20%' width='140%' height='140%'><feGaussianBlur stdDeviation='2.4'/></filter>")
    (dolist (k '("K" "Q" "R" "B" "N" "P"))
      (multiple-value-bind (out s1 s2 hi) (hdp-kind json k)
        ;; styled inline, as the CAD symbols are: an inline style reaches a <use>'s copy, and
        ;; var() takes the piece's own values (.chess-g.w / .chess-g.b)
        (format o "<clipPath id='hd-c-~a'><path clip-rule='evenodd' d='~a'/></clipPath><symbol id='hd-~a' viewBox='0 0 100 100'><path fill-rule='evenodd' style='fill:var(--hf)' d='~a'/><g clip-path='url(#hd-c-~a)'><g filter='url(#hd-blur)'><path style='fill:var(--h1)' d='~a'/><path style='fill:var(--h2)' d='~a'/><path style='fill:var(--hh)' d='~a'/></g></g><path fill-rule='evenodd' style='fill:none;stroke:var(--ho);stroke-width:2.6;stroke-linejoin:round' d='~a'/></symbol>"
                k out k out k s1 s2 hi out)))
    (format o "</defs></svg>")))

(defun hdp-report (&key (json (yason:parse (uiop:read-file-string *hlrp-pieces*))))
  (loop for k in '("K" "Q" "R" "B" "N" "P")
        collect (multiple-value-bind (out s1 s2 hi) (hdp-kind json k)
                  (list k :head (length out) :shadow (length s1) :deep (length s2) :highlight (length hi)))))
