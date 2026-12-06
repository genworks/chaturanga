;;; hlr-pieces.lisp -- in-house, not handed over: makes *cs-hlr-symbols*, the flat board's
;;; pieces (public-27), from the 3D pieces' own meshes by Gendl's hidden-line remover
;;; (geom-base hidden-line.lisp, the engine of base-view :hidden-lines :remove).  The look is
;;; The user's ruling of 2026-11-29 ("C looks good", tmp-shots/chess-lab/hlr/README.md): the
;;; 12-degree tilt; per kind a height share of the square and a widening (never past 84% of
;;; it), centered on the square by its outline box; the king turned 90 degrees (the cross
;;; face-on), the bishop -90 (the cut a slash), the knight facing left; each drawing an
;;; outline (the silhouette, rasterized at 2.5 mm and simplified at 2.5 mm) and its visible
;;; lines.  Coordinates are written in the square's own 0-100 box, one decimal.
;;;
;;; Run in a Gendl room with yason (the engine room, SBCL), after the piece files are written:
;;;   (load "/projects/gw/chaturanga/hlr-pieces.lisp")
;;;   (hlrp-symbols-string)     ; => the text of *cs-hlr-symbols*'s string
;;; then put that string in chaturanga.lisp's (defparameter *cs-hlr-symbols* ...).  Again only
;;; when a piece's shape or a ruling on the look changes.  Made from the preview's hlr.lisp.

(in-package :gdl-user)

(defparameter *hlrp-pieces*
  (merge-pathnames "assets/pieces-fine.json"
                   (make-pathname :name nil :type nil :version nil
                                  :defaults (or *load-truename* *default-pathname-defaults*))))

(define-object hlrp-mesh (ifs-output-mixin base-object)
  :input-slots (polygons-for-ifs (crease-angle (* 30 (/ pi 180)))))

(defun hlrp-triangles (json kind)
  "Triangles (lists of three (x y z), mm, absolute) of KIND's groups and shaded faces."
  (let* ((k (gethash kind (gethash "kinds" json)))
         (out nil))
    (dolist (g (append (gethash "groups" k) (gethash "shaded" k)) (nreverse out))
      (let* ((piv (or (gethash "pivot" g) '(0 0 0)))
             (p (coerce (gethash "p" g) 'vector)))
        (flet ((pt (n) (list (+ (first piv) (aref p (* 3 n))) (+ (second piv) (aref p (+ 1 (* 3 n))))
                             (+ (third piv) (aref p (+ 2 (* 3 n)))))))
          (loop for (a b c) on (gethash "i" g) by #'cdddr do (push (list (pt a) (pt b) (pt c)) out)))))))

(defun hlrp-unit (v) (let ((l (sqrt (reduce #'+ (mapcar (lambda (x) (* x x)) v))))) (mapcar (lambda (x) (/ x l)) v)))
(defun hlrp-cross (a b) (list (- (* (second a) (third b)) (* (third a) (second b)))
                              (- (* (third a) (first b)) (* (first a) (third b)))
                              (- (* (first a) (second b)) (* (second a) (first b)))))
(defun hlrp-dot (a b) (+ (* (first a) (first b)) (* (second a) (second b)) (* (third a) (third b))))

(defparameter *hlrp-eye*
  (let ((r (/ pi 180))) (list (- (cos (* 12 r))) 0 (sin (* 12 r))))
  "From the piece toward the eye: the 12-degree tilt; the knight's muzzle points +y, so an eye at
-x sees it facing left, as a printed diagram has it.")

(defun hlrp-basis ()
  (let* ((d (hlrp-unit *hlrp-eye*)) (right (hlrp-unit (hlrp-cross '(0 0 1) d))) (up (hlrp-cross d right)))
    (values right up)))

(defun hlrp-2d (p right up) (list (hlrp-dot p right) (hlrp-dot p up)))

(defparameter *hlrp-turns* '(("K" . 90) ("Q" . 0) ("R" . 0) ("B" . -90) ("N" . 0) ("P" . 0)))
(defparameter *hlrp-heights* '(("K" . 0.88) ("Q" . 0.86) ("R" . 0.75) ("B" . 0.78) ("N" . 0.78) ("P" . 0.70)))
(defparameter *hlrp-widen* '(("K" . 1.6) ("Q" . 1.6) ("R" . 1.4) ("B" . 1.4) ("N" . 1.5) ("P" . 1.4)))
(defparameter *hlrp-max-width* 0.84)
(defparameter *hlrp-speck* 6 "mm: an isolated visible segment shorter than this is dropped.")
(defparameter *hlrp-cell* 2.5)
(defparameter *hlrp-tolerance* 2.5)

(defun hlrp-turned (tris degrees)
  (if (zerop degrees)
      tris
      (let* ((a (* degrees (/ pi 180))) (c (cos a)) (s (sin a)))
        (mapcar (lambda (tri) (mapcar (lambda (p) (list (- (* c (first p)) (* s (second p)))
                                                        (+ (* s (first p)) (* c (second p))) (third p)))
                                      tri))
                tris))))

(defun hlrp-segments (tris)
  "The visible edges of TRIS from the eye, (x0 y0 x1 y1) in screen mm, y up, specks dropped."
  (let* ((mesh (make-object 'hlrp-mesh
                            :polygons-for-ifs (mapcar (lambda (tri)
                                                        (mapcar (lambda (q) (make-point (float (first q) 1d0) (float (second q) 1d0)
                                                                                        (float (third q) 1d0)))
                                                                tri))
                                                      tris)))
         (u (hlrp-unit *hlrp-eye*))
         (pv (make-vector (float (first u) 1d0) (float (second u) 1d0) (float (third u) 1d0)))
         (res (geom-base::compute-hidden-lines (list mesh) pv (geom-base::view-transform pv) *nominal-y-vector*))
         (segs (multiple-value-bind (right up) (hlrp-basis)
                 (loop for entry in (getf res :clipped)
                       append (loop for (a b) in (second entry)
                                    collect (append (hlrp-2d (list (get-x a) (get-y a) (get-z a)) right up)
                                                    (hlrp-2d (list (get-x b) (get-y b) (get-z b)) right up)))))))
    (let ((deg (make-hash-table :test 'equal)))
      (flet ((key (x y) (list (round x 0.5) (round y 0.5))))
        (dolist (s segs) (incf (gethash (key (first s) (second s)) deg 0)) (incf (gethash (key (third s) (fourth s)) deg 0)))
        (remove-if (lambda (s)
                     (and (< (sqrt (+ (expt (- (third s) (first s)) 2) (expt (- (fourth s) (second s)) 2))) *hlrp-speck*)
                          (= 1 (gethash (key (first s) (second s)) deg))
                          (= 1 (gethash (key (third s) (fourth s)) deg))))
                   segs)))))

(defun hlrp-dp (pts tol)
  "Douglas-Peucker on the open polyline PTS (list of (x y))."
  (if (< (length pts) 3)
      pts
      (let* ((a (first pts)) (b (car (last pts)))
             (dx (- (first b) (first a))) (dy (- (second b) (second a)))
             (len (max 1d-9 (sqrt (+ (* dx dx) (* dy dy))))) (best -1) (bi 0))
        (loop for p in (rest (butlast pts)) for i from 1
              do (let ((d (/ (abs (- (* dy (- (first p) (first a))) (* dx (- (second p) (second a))))) len)))
                   (when (> d best) (setf best d bi i))))
        (if (> best tol)
            (append (butlast (hlrp-dp (subseq pts 0 (1+ bi)) tol)) (hlrp-dp (subseq pts bi) tol))
            (list a b)))))

(defun hlrp-outline (tris)
  "The silhouette of TRIS from the eye as closed loops of (x y), screen mm, y up: the projected
triangles rasterized at *hlrp-cell*, the cell boundary chained into loops, each simplified."
  (multiple-value-bind (right up) (hlrp-basis)
    (let* ((tri2 (mapcar (lambda (tri) (mapcar (lambda (p) (hlrp-2d p right up)) tri)) tris))
           (xs (loop for tr in tri2 append (mapcar #'first tr)))
           (ys (loop for tr in tri2 append (mapcar #'second tr)))
           (c *hlrp-cell*)
           (x0 (- (reduce #'min xs) c)) (y0 (- (reduce #'min ys) c))
           (nx (+ 3 (ceiling (- (reduce #'max xs) x0) c))) (ny (+ 3 (ceiling (- (reduce #'max ys) y0) c)))
           (g (make-array (list nx ny) :element-type 'bit :initial-element 0)))
      (dolist (tr tri2)
        (destructuring-bind ((ax ay) (bx by) (cx cy)) tr
          (let ((den (- (* (- by cy) (- ax cx)) (* (- bx cx) (- ay cy)))))
            (unless (< (abs den) 1d-12)
              (loop for i from (max 0 (floor (- (min ax bx cx) x0) c)) to (min (1- nx) (ceiling (- (max ax bx cx) x0) c))
                    do (loop for j from (max 0 (floor (- (min ay by cy) y0) c)) to (min (1- ny) (ceiling (- (max ay by cy) y0) c))
                             do (let* ((px (+ x0 (* c (+ i 0.5)))) (py (+ y0 (* c (+ j 0.5))))
                                       (l1 (/ (+ (* (- by cy) (- px cx)) (* (- cx bx) (- py cy))) den))
                                       (l2 (/ (+ (* (- cy ay) (- px cx)) (* (- ax cx) (- py cy))) den))
                                       (l3 (- 1 l1 l2)))
                                  (when (and (>= l1 -1d-9) (>= l2 -1d-9) (>= l3 -1d-9))
                                    (setf (aref g i j) 1)))))))))
      (let ((next (make-hash-table :test 'equal)) (loops nil))
        (flet ((in (i j) (and (< -1 i nx) (< -1 j ny) (= 1 (aref g i j))))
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
                                      (append (hlrp-dp (subseq pts 0 (1+ far)) *hlrp-tolerance*)
                                              (rest (hlrp-dp (append (subseq pts far) (list a)) *hlrp-tolerance*)))))))
                     (when (> (length simple) 3) (push (butlast simple) loops)))))
        (nreverse loops)))))

(defun hlrp-fmt (x)
  "One decimal, no trailing .0, no leading zero: the shortest text for a square-box coordinate."
  (let* ((r (/ (round (* 10 x)) 10)) (s (format nil "~,1f" r)))
    (when (and (> (length s) 2) (string= ".0" (subseq s (- (length s) 2)))) (setf s (subseq s 0 (- (length s) 2))))
    (cond ((and (> (length s) 1) (string= "0." (subseq s 0 2))) (subseq s 1))
          ((and (> (length s) 2) (string= "-0." (subseq s 0 3))) (concatenate 'string "-" (subseq s 2)))
          (t s))))

(defun hlrp-chains (segs)
  "SEGS joined into polylines (lists of (x y)) wherever two share an end (within 0.05 mm),
walking each chain from an end where one can, so a path carries each point once."
  (let ((at (make-hash-table :test 'equal)) (used (make-hash-table)) (chains nil))
    (flet ((key (x y) (list (round x 0.05) (round y 0.05))))
      (loop for s in segs for i from 0
            do (push i (gethash (key (first s) (second s)) at))
               (push i (gethash (key (third s) (fourth s)) at)))
      (labels ((other-end (i x y)
                 ;; the end of segment I away from (x y)
                 (let ((s (nth i segs)))
                   (if (equal (key (first s) (second s)) (key x y))
                       (list (third s) (fourth s))
                       (list (first s) (second s)))))
               (walk (x y)
                 (let ((pts (list (list x y))))
                   (loop (let ((i (find-if-not (lambda (j) (gethash j used)) (gethash (key x y) at))))
                           (unless i (return (nreverse pts)))
                           (setf (gethash i used) t)
                           (destructuring-bind (nx ny) (other-end i x y)
                             (push (list nx ny) pts)
                             (setf x nx y ny)))))))
        (let ((vsegs (coerce segs 'vector)))
          ;; ends first (a point of one segment only), then whatever is left (closed loops)
          (dolist (pass '(:ends :rest))
            (dotimes (i (length vsegs))
              (unless (gethash i used)
                (let ((s (aref vsegs i)))
                  (dolist (e (list (list (first s) (second s)) (list (third s) (fourth s))))
                    (when (and (not (gethash i used))
                               (or (eq pass :rest) (= 1 (length (gethash (key (first e) (second e)) at)))))
                      (let ((c (walk (first e) (second e))))
                        (when (> (length c) 1) (push c chains))))))))))))
    (nreverse chains)))

(defun hlrp-kind (json kind)
  "(values lines-d outline-d) for KIND: path data in the square's 0-100 box, y down."
  (let* ((tris (hlrp-turned (hlrp-triangles json kind) (cdr (assoc kind *hlrp-turns* :test #'string=))))
         (segs (hlrp-segments tris))
         (loops (hlrp-outline tris))
         (xs (loop for s in segs append (list (first s) (third s))))
         (ys (loop for s in segs append (list (second s) (fourth s))))
         (bx0 (reduce #'min xs)) (bx1 (reduce #'max xs)) (by0 (reduce #'min ys)) (by1 (reduce #'max ys))
         (s (/ (* 100 (cdr (assoc kind *hlrp-heights* :test #'string=))) (- by1 by0)))
         (wx (min (cdr (assoc kind *hlrp-widen* :test #'string=)) (/ (* 100 *hlrp-max-width*) (* (- bx1 bx0) s))))
         (cx (/ (+ bx0 bx1) 2)) (cy (/ (+ by0 by1) 2)))
    (flet ((x (v) (hlrp-fmt (+ 50 (* s wx (- v cx))))) (y (v) (hlrp-fmt (- 50 (* s (- v cy))))))
      (values
       (with-output-to-string (o)
         (dolist (chain (hlrp-chains segs))
           (format o "M~a ~a" (x (first (first chain))) (y (second (first chain))))
           (dolist (p (rest chain)) (format o "L~a ~a" (x (first p)) (y (second p))))))
       (with-output-to-string (o)
         (dolist (lp loops)
           (format o "M~{~a~^L~}Z" (mapcar (lambda (p) (format nil "~a ~a" (x (first p)) (y (second p)))) lp))))
       (list :segments (length segs) :loops (length loops) :widen wx)))))

(defun hlrp-symbols-string (&key (json (yason:parse (uiop:read-file-string *hlrp-pieces*))))
  "The hidden SVG holding the six symbols, hlr-K .. hlr-P: each the outline (class o) and the lines
(class l), colored and stroked by the CSS variables the page sets on a piece (.chess-g)."
  (with-output-to-string (o)
    (format o "<svg xmlns='http://www.w3.org/2000/svg' width='0' height='0' style='position:absolute;width:0;height:0;overflow:hidden' aria-hidden='true' focusable='false'><defs>")
    (dolist (k '("K" "Q" "R" "B" "N" "P"))
      (multiple-value-bind (lines outline) (hlrp-kind json k)
        ;; styled inline: a rule in the page's sheet does not reliably reach a <use>'s copy, an
        ;; inline style does, and var() takes the piece's own values (.chess-g.w / .chess-g.b)
        (format o "<symbol id='hlr-~a' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='~a'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='~a'/></symbol>"
                k outline lines)))
    (format o "</defs></svg>")))

(defun hlrp-report (&key (json (yason:parse (uiop:read-file-string *hlrp-pieces*))))
  (loop for k in '("K" "Q" "R" "B" "N" "P")
        collect (multiple-value-bind (lines outline info) (hlrp-kind json k)
                  (list* k :line-bytes (length lines) :outline-bytes (length outline) info))))
