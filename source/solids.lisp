;;; solids.lisp -- the 3D pieces as NURBS solids and their mesh generator (written as JSON for the page), the park table, the stool, the model.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

;;; ---------------- the 3D park set (millimetres, life size) ----------------

;;; The pieces are the Batten pieces session's final Staunton set (2026-11-26):
;;; batten-pieces.lisp (sha256 226e46a4170f6ab601eb0fd69c0bd965111dcb8420735ff572cc14d9e24b2176)
;;; and staunton.lisp (sha256 d04de2bb920b83c55bf8fab12f9c63215ef2429e5d3ecee6279c8047002fa770),
;;; pasted below without their in-package lines.  44,856 triangles for 32 pieces at :fine.
;;; Changed in-house since: bp-tube's two unused bindings are gone, so the lab's cold
;;; compile is quiet (public-12); and from public-18 the server draws no piece at all.  The
;;; x3d lens (and its writers, *bp-x3d-cache*) is gone: cs-piece-json writes each kind's
;;; meshes as JSON, two files (pieces-fine.json, pieces-coarse.json) served by the lab's
;;; files door, and the page's script builds every piece from them.

;;; batten-pieces.lisp -- chess pieces as Batten NURBS surfaces, for Chaturanga.
;;;
;;; Standalone (it does not touch the chess app's model): two sets, a
;;; CHATURANGA set after the original pieces (raja, mantri, ratha, gaja,
;;; ashva, padati) and a refined STAUNTON set.  Units mm, Z up, a piece
;;; standing on z = 0 at its square's center, as chess-3d-piece in
;;; chaturanga-public-6.lisp; every size scales with SQUARE-SIZE (600 at
;;; park size).  Each piece is a few b-spline-surfaces on the Batten kernel
;;; (rational: a 9-point quadratic ring in v, a cubic in u), meshed by
;;; Batten's tessellator and written to X3D as ONE IndexedFaceSet per piece.
;;; White faces +y (toward Black), Black faces -y, as the app's FWD.

;;; ------------------------------------------------------------ vectors

(defun bp-v (x y z) (make-vector (to-double-float x) (to-double-float y) (to-double-float z)))
(defun bp+ (&rest vs) (reduce (lambda (a b) (bp-v (+ (get-x a) (get-x b)) (+ (get-y a) (get-y b)) (+ (get-z a) (get-z b)))) vs))
(defun bp- (a b) (bp-v (- (get-x a) (get-x b)) (- (get-y a) (get-y b)) (- (get-z a) (get-z b))))
(defun bp* (k a) (bp-v (* k (get-x a)) (* k (get-y a)) (* k (get-z a))))
(defun bp-cross (a b)
  (bp-v (- (* (get-y a) (get-z b)) (* (get-z a) (get-y b)))
        (- (* (get-z a) (get-x b)) (* (get-x a) (get-z b)))
        (- (* (get-x a) (get-y b)) (* (get-y a) (get-x b)))))
(defun bp-unit (a)
  (let ((l (sqrt (+ (expt (get-x a) 2) (expt (get-y a) 2) (expt (get-z a) 2)))))
    (if (zerop l) a (bp* (/ l) a))))

(defparameter *bp-x* (bp-v 1 0 0))
(defparameter *bp-y* (bp-v 0 1 0))
(defparameter *bp-z* (bp-v 0 0 1))

;;; ------------------------------------------------------------ sections

;;; A section is the 9-point rational quadratic ring (the exact ellipse when
;;; K is 1) as a list of (point . weight).  K above 1 raises the four corner
;;; weights, squaring the section toward a rounded rectangle.

(defparameter *bp-w* (/ (sqrt 2d0) 2))
(defparameter *bp-ring* '((1 0) (1 1 :c) (0 1) (-1 1 :c) (-1 0) (-1 -1 :c) (0 -1) (1 -1 :c) (1 0)))
(defparameter *bp-ring-knots* '(0 0 0 1/4 1/4 1/2 1/2 3/4 3/4 1 1 1))

(defun bp-section (c ax ay a b &optional (k 1))
  "The 9-point rational quadratic ring about C in the plane of AX, AY, half-axes A, B,
as a list of (point . weight).  K squares it toward a rounded rectangle by raising
the corner weights (sqrt 2)/2 * K^3: moving the corner points out instead would
break tangency where the four arcs meet."
  (let ((wc (* *bp-w* (expt k 3))))
    (mapcar (lambda (e)
              (destructuring-bind (dx dy &optional corner) e
                (cons (bp+ c (bp* (* a dx) ax) (bp* (* b dy) ay))
                      (if corner wc 1))))
            *bp-ring*)))

(defun bp-expand (pts)
  "Control-polygon entries (a b) or (a b n), the latter repeated N times (2 tightens a
corner, 3 makes it sharp)."
  (loop for p in pts append (make-list (or (third p) 1) :initial-element (list (first p) (second p)))))

(defun bp-rev (profile &key (origin (bp-v 0 0 0)) (ax *bp-x*) (ay *bp-y*) (az *bp-z*) (k 1) (squash 1))
  "Sections of a surface of revolution: PROFILE is a control polygon of (r z) about
the axis AZ through ORIGIN.  SQUASH scales the AY half-axis (an oval), K squares it."
  (mapcar (lambda (rz)
            (bp-section (bp+ origin (bp* (second rz) az)) ax ay (first rz) (* squash (first rz)) k))
          (bp-expand profile)))

(defun bp-tube (spine &key (lateral *bp-x*) (k 1) dir)
  "Sections of a lofted tube along SPINE, a control polygon of (x y z a b [k]) lying
in a plane normal to LATERAL; A is the half-width along LATERAL, B the half-depth
across the spine.  A section with A = B = 0 closes the end."
  (let* ((spine (bp-expand-spine spine))
         (cs (mapcar (lambda (s) (bp-v (first s) (second s) (third s))) spine))
         (n (length cs)))
    (loop for i below n for s in spine
          collect (let* ((tg (or dir (bp-spine-tangent cs i)))
                         (b (bp-unit (bp-cross lateral tg))))
                    (bp-section (nth i cs) lateral b (fourth s) (fifth s) (or (sixth s) k))))))

(defun bp-spine-tangent (cs i)
  "Unit tangent at center I of CS, from the nearest centers on each side that differ
from it (repeated points sharpen a tube's ends)."
  (let* ((c (nth i cs))
         (prev (or (find-if (lambda (p) (> (3d-distance p c) 1d-6)) (reverse (subseq cs 0 i))) c))
         (next (or (find-if (lambda (p) (> (3d-distance p c) 1d-6)) (subseq cs (1+ i))) c)))
    (bp-unit (bp- next prev))))

(defun bp-expand-spine (spine)
  (loop for s in spine append (if (and (> (length s) 6) (integerp (seventh s)))
                                  (make-list (seventh s) :initial-element (subseq s 0 6))
                                  (list s))))

(defun bp-circle-pts (rc zc radius from to n &key (bulge 1.0))
  "N+1 control points (r z) around the circle of RADIUS about (RC ZC), FROM to TO
degrees (0 = outward, 90 = up).  BULGE above 1 compensates the cubic's pull inward."
  (loop for i from 0 to n
        collect (let ((a (* pi (/ (+ from (* i (/ (- to from) n))) 180))))
                  (list (+ rc (* bulge radius (cos a))) (+ zc (* bulge radius (sin a)))))))

;;; ------------------------------------------------------------ interpolation

;;; A patch is a list of sections (the u control polygon) or (:interp . sections):
;;; then the surface passes THROUGH every section, a cubic in u at chord-length
;;; parameters with averaged knots (Piegl & Tiller 9.2.1).  Each ring position's
;;; weight is the same in every section, so each row interpolates on its own.

(defun bp-basis (i p u knots)
  "N_{i,p}(u) by Cox-de Boor, the last knot span closed."
  (let ((n (1- (- (length knots) p 1))))
    (if (zerop p)
        (if (or (and (<= (aref knots i) u) (< u (aref knots (1+ i))))
                (and (= u (aref knots (1+ n))) (= i n)))
            1d0 0d0)
        (let ((a (- (aref knots (+ i p)) (aref knots i)))
              (b (- (aref knots (+ i p 1)) (aref knots (1+ i)))))
          (+ (if (zerop a) 0d0 (* (/ (- u (aref knots i)) a) (bp-basis i (1- p) u knots)))
             (if (zerop b) 0d0 (* (/ (- (aref knots (+ i p 1)) u) b) (bp-basis (1+ i) (1- p) u knots))))))))

(defun bp-solve (m rhs)
  "Solve the square system M x = RHS (Gaussian elimination, partial pivots)."
  (let* ((n (length rhs)) (a (make-array (list n (1+ n)))))
    (dotimes (i n) (dotimes (j n) (setf (aref a i j) (aref m i j))) (setf (aref a i n) (nth i rhs)))
    (dotimes (c n)
      (let ((piv (loop with best = c for r from c below n
                       when (> (abs (aref a r c)) (abs (aref a best c))) do (setq best r)
                       finally (return best))))
        (dotimes (j (1+ n)) (rotatef (aref a c j) (aref a piv j)))
        (loop for r from 0 below n unless (= r c)
              do (let ((f (/ (aref a r c) (aref a c c))))
                   (dotimes (j (1+ n)) (decf (aref a r j) (* f (aref a c j))))))))
    (loop for i below n collect (/ (aref a i n) (aref a i i)))))

(defun bp-interp-sections (sections &optional (p 3))
  "(values control-sections u-knots): sections whose cubic passes through SECTIONS."
  (let* ((n (length sections))
         (p (min p (1- n)))
         (centers (mapcar (lambda (sec)
                            (bp* (/ 1d0 (length sec)) (apply #'bp+ (mapcar #'car sec))))
                          sections))
         (chords (loop for (a b) on centers while b collect (max 1d-6 (3d-distance a b))))
         (total (reduce #'+ chords))
         (params (cons 0d0 (let ((acc 0d0)) (mapcar (lambda (c) (incf acc (/ c total))) chords))))
         (knots (coerce (append (make-list (1+ p) :initial-element 0d0)
                                (loop for j from 1 to (- n p 1)
                                      collect (/ (loop for i from j below (+ j p) sum (nth i params)) p))
                                (make-list (1+ p) :initial-element 1d0))
                        'vector))
         (m (make-array (list n n))))
    (setf (car (last params)) 1d0)
    (dotimes (r n)
      (dotimes (c n)
        (setf (aref m r c) (if (= r (1- n))           ; the end of a clamped curve is its last point
                               (if (= c (1- n)) 1d0 0d0)
                               (bp-basis c p (nth r params) knots)))))
    (let ((rows (loop for j below 9
                      collect (let ((pts (mapcar (lambda (sec) (car (nth j sec))) sections)))
                                (let ((xs (bp-solve m (mapcar #'get-x pts)))
                                      (ys (bp-solve m (mapcar #'get-y pts)))
                                      (zs (bp-solve m (mapcar #'get-z pts))))
                                  (mapcar #'bp-v xs ys zs))))))
      (values (loop for i below n
                    collect (loop for j below 9
                                  collect (cons (nth i (nth j rows)) (cdr (nth j (first sections))))))
              (coerce knots 'list)))))

;;; A patch may be wrapped as (:detail FACTOR patch): meshed at FACTOR times the
;;; piece's tolerance, so a small feature (a ball, an ear) keeps its silhouette.

;;; Or as (:trim HOLE patch): HOLE a closed polyline of (u v) in the patch's parameter
;;; space, clockwise, cut out of it by Batten's trimmed tessellation (N_TessTrimmedSrf).

(defun bp-fine (factor patch) (list :detail factor patch))
(defun bp-trim (hole patch) (list :trim hole patch))

(defun bp-patch-unwrap (patch &optional (factor 1) hole)
  "(values sections-or-interp factor hole) of a possibly wrapped PATCH."
  (case (first patch)
    (:detail (bp-patch-unwrap (third patch) (* factor (second patch)) hole))
    (:trim (bp-patch-unwrap (third patch) factor (second patch)))
    (t (values patch factor hole))))

(defun bp-patch-factor (patch) (nth-value 1 (bp-patch-unwrap patch)))
(defun bp-patch-sections (patch) (values (bp-patch-unwrap patch)))
(defun bp-patch-hole (patch) (nth-value 2 (bp-patch-unwrap patch)))

(defun bp-clamped-knots (n p)
  "The clamped uniform knot vector for N control points of degree P."
  (append (make-list (1+ p) :initial-element 0)
          (loop for j from 1 to (- n p 1) collect (/ j (- n p)))
          (make-list (1+ p) :initial-element 1)))

;;; ------------------------------------------------------------ surfaces

(define-object bp-surface (b-spline-surface)
  :documentation (:description "A Batten b-spline-surface meshed at its own chord tolerance
(surf's %mesh% asks the kernel with none, and ifs-array is a reserved word, so the
tolerance mesh has its own slot).")
  :input-slots ((mesh-tolerance nil)
                ("List of (u v), or nil. A closed clockwise polyline cut out of the surface."
                 hole nil))
  :computed-slots
  (("List (points triangles normals uvs): Batten's tessellation at MESH-TOLERANCE with the
surface's own normal at each vertex (N_TessTrimmedSrf with normals), less HOLE, and each
vertex's (u v) as Batten gives them (lengths along the surface, about mm at park size; kept
for the pieces' textures, public-18)."
    tolerance-mesh
    (multiple-value-bind (pts tris uv nrm)
        (surf::with-batten (bp-surface-mesh)
          (let ((tol (when (the mesh-tolerance) (to-double-float (the mesh-tolerance))))
                (hole (the hole)))
            (apply #'batten:tessellate-surface (surf::kernel-native-surface (the geometry-kernel) self)
                   :tolerance tol :normals t
                   (when hole
                     (list :trim-tolerance (when tol (* 0.25d0 tol))
                           :holes (list (loop for (a b) on (append hole (list (first hole))) while b
                                              collect (batten::%parameter-line
                                                       (to-double-float (first a)) (to-double-float (second a))
                                                       (to-double-float (first b)) (to-double-float (second b))))))))))
      (let ((n (array-dimension pts 0)))
        (list (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (make-vector (aref pts i 0) (aref pts i 1) (aref pts i 2)))))
              (loop for j below (array-dimension tris 0)
                    collect (list (aref tris j 0) (aref tris j 1) (aref tris j 2)))
              (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (make-vector (aref nrm i 0) (aref nrm i 1) (aref nrm i 2)))))
              (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (list (aref uv i 0) (aref uv i 1)))))))))))

(defun bp-weld (verts tris &optional normals uvs (eps 0.05d0))
  "VERTS (a vector of points) and TRIS (lists of three indexes) with coincident
vertices merged and the triangles that collapse dropped: (values points tris
normals uvs), the NORMALS of vertices at one place summed.  With UVS (a vector of (u v)),
vertices merge only where their (u v) agree too: the two at a revolved surface's seam
(v at its end and at its start) stay apart, so a texture does not smear across it, and
both get the normal summed over the place (public-18)."
  (let ((table (make-hash-table :test #'equal)) (places (make-hash-table :test #'equal))
        (map (make-array (length verts)))
        (out (make-array 0 :adjustable t :fill-pointer t))
        (out-uv (make-array 0 :adjustable t :fill-pointer t))
        (place-of (make-array 0 :adjustable t :fill-pointer t)))
    (dotimes (i (length verts))
      (let* ((p (svref verts i))
             (at (list (round (get-x p) eps) (round (get-y p) eps) (round (get-z p) eps)))
             (uv (and uvs (svref uvs i)))
             (key (if uv (list* (round (first uv) 0.01d0) (round (second uv) 0.01d0) at) at))
             (j (gethash key table)))
        (unless j
          (setf j (fill-pointer out) (gethash key table) j)
          (vector-push-extend p out)
          (vector-push-extend uv out-uv)
          (vector-push-extend at place-of))
        (setf (svref map i) j)
        (when normals
          (let ((s (or (gethash at places) (setf (gethash at places) (list 0d0 0d0 0d0))))
                (q (svref normals i)))
            (incf (first s) (get-x q)) (incf (second s) (get-y q)) (incf (third s) (get-z q))))))
    (values (coerce out 'simple-vector)
            (loop for tri in tris
                  for (a b c) = (mapcar (lambda (i) (svref map i)) tri)
                  ;; collapsed where two corners share a place, whatever their (u v): the
                  ;; slivers along a seam and at a pole have no area
                  unless (or (equal (aref place-of a) (aref place-of b)) (equal (aref place-of b) (aref place-of c))
                             (equal (aref place-of a) (aref place-of c)))
                    collect (list a b c))
            (when normals (map 'simple-vector (lambda (at) (apply #'bp-v (gethash at places))) place-of))
            (when uvs (coerce out-uv 'simple-vector)))))

(defun bp-plane-uvs (points normals)
  "(u v) for each of POINTS, a flat face's, in mm in its own plane: the two coordinates
left when the axis its first of NORMALS leans on most is dropped (public-18)."
  (let* ((n (and (plusp (length normals)) (svref normals 0)))
         (ax (if (null n) 2
                 (let ((x (abs (get-x n))) (y (abs (get-y n))) (z (abs (get-z n))))
                   (cond ((and (>= x y) (>= x z)) 0) ((>= y z) 1) (t 2))))))
    (map 'simple-vector (lambda (p) (ecase ax
                                      (0 (list (get-y p) (get-z p)))
                                      (1 (list (get-x p) (get-z p)))
                                      (2 (list (get-x p) (get-y p)))))
         points)))

(defun bp-fix-normals (points tris normals &key (max-angle 40))
  "Unit vertex normals for the mesh: the surface's own (NORMALS, Batten's), turned to
agree with the mesh's area-weighted face normals; where Batten's is degenerate (a
pole, a sharp wall) or more than MAX-ANGLE degrees off, the face normal itself."
  (let* ((n (length points))
         (faces (make-array n :initial-element nil))
         (limit (cos (* pi (/ max-angle 180)))))
    (dolist (tri tris)
      (destructuring-bind (a b c) tri
        (let ((fn (bp-cross (bp- (svref points b) (svref points a)) (bp- (svref points c) (svref points a)))))
          (dolist (v tri) (setf (svref faces v) (if (svref faces v) (bp+ (svref faces v) fn) fn))))))
    (let ((out (make-array n)))
      (dotimes (i n out)
        (let* ((fv (svref faces i))
               (flen (if fv (sqrt (+ (expt (get-x fv) 2) (expt (get-y fv) 2) (expt (get-z fv) 2))) 0d0))
               (f (if (> flen 1d-12) (bp* (/ flen) fv) *bp-z*))
               (s (and normals (svref normals i)))
               (len (if s (sqrt (+ (expt (get-x s) 2) (expt (get-y s) 2) (expt (get-z s) 2))) 0d0)))
          (setf (svref out i)
                (if (< len 1d-6)
                    f
                    (let* ((u (bp* (/ len) s))
                           (d (+ (* (get-x u) (get-x f)) (* (get-y u) (get-y f)) (* (get-z u) (get-z f))))
                           (u (if (minusp d) (bp* -1 u) u)))
                      (if (< (abs d) limit) f u)))))))))

;;; ------------------------------------------------------------ the piece

(defparameter *bp-fine-tolerances*
  '(staunton-pawn 6.75d0 staunton-rook 9d0 staunton-knight 7.5d0 staunton-bishop 8.25d0
    staunton-queen 9.25d0 staunton-king 7.75d0
    padati 6d0 ratha 9.75d0 ashva 11.5d0 gaja 14d0 mantri 7d0 raja 9.75d0)
  "Plist: piece type -> its :fine chord tolerance in mm at park size, the smallest that
keeps the piece within its triangle budget (bp-tune in bp-export.lisp writes the values).")

(defvar *bp-mesh-lock* (bt:make-recursive-lock "bp-mesh-cache"))
(defvar *bp-mesh-cache* (make-hash-table :test #'equal)
  "Meshes at the origin by (type scale heading tolerance); clrhash it after changing a
piece's patches.")

(defun bp-cache-mesh (key keep? mesh)
  "MESH, kept under KEY in *bp-mesh-cache* when KEEP? (called with *bp-mesh-lock* held)."
  (when keep? (setf (gethash key *bp-mesh-cache*) mesh))
  mesh)

(define-object bp-piece (base-object)
  :documentation (:description "Base of every piece.  PATCHES (each a list of sections in local
coordinates, facing +y, at park size) make the rigid body; PARTS are named groups of
patches that a later phase may move, each about its own PIVOT.  All are Batten
surfaces scaled by SQUARE-SIZE / 600 and turned by HEADING; each group's welded mesh
is one IndexedFaceSet, a part's inside a Transform at its pivot.")
  :input-slots
  ((square-size 600)
   (white? t)
   ("Keyword. :fine, or :coarse at twice the chord tolerance (about half the triangles)."
    detail :fine)
   ("Number. The :fine chord tolerance in mm at park size, tuned per piece type to keep
it within 1,500 triangles (*bp-fine-tolerances*, made by bp-tune)."
    fine-tolerance (or (getf *bp-fine-tolerances* (class-name (class-of self))) 5d0))
   ("Number. Chord tolerance of the mesh, mm."
    mesh-tolerance (* (the s) (the fine-tolerance) (ecase (the detail) (:fine 1) (:coarse 2))))
   ("1 or -1. +1 faces +y (White, toward Black), -1 faces -y." facing (if (the white?) 1 -1))
   ("Number. The turn about Z, radians, from facing +y; from FACING unless given."
    heading (if (eql (the facing) 1) 0d0 pi))
   (light-color :grey-light-very)
   (dark-color :grey-slate-dark)
   ("Number. The piece's height as a multiple of the standard's: every z from the board up."
    height-factor 1)
   ("Number. Its girth likewise: every x and y from its axis out." girth-factor 1))

  :computed-slots
  ((s (/ (the square-size) 600d0))
   ("Boolean. The standard shape: the two factors 1 and the piece's own parameters at their
defaults (OWN-STANDARD?).  Only a standard piece's mesh is kept in *bp-mesh-cache*; a shape
made for one viewer is meshed each time it is asked for."
    standard? (and (= (the height-factor) 1) (= (the girth-factor) 1) (the own-standard?)))
   (own-standard? t)
   (crease-angle 1.0)
   ("List of patches: the rigid body." patches nil)
   ("List of movable parts, each (name (x y z) patch ...): its name, its pivot in the
park-size frame, its patches." parts nil)
   ("List of (points triangles normals [shade]), flat faces of the body in the park-size
frame (the walls of a cut), meshed as given; each face has its own vertices, so its
edges stay sharp.  A face with a SHADE is drawn apart, in the piece's color times SHADE
(a cut reads dark from its own shadow, which X_ITE does not draw)." flat-faces nil)
   ("List of (points triangles normals shade uvs): the shaded flat faces in the piece's frame,
each vertex's (u v) in its face's plane (bp-plane-uvs)."
    local-shaded
    ;; one Shape per shade: faces of the same shade are merged
    (let ((by-shade nil))
      (loop for (v p n shade) in (the flat-faces)
            when shade
              do (let ((entry (or (assoc shade by-shade) (car (push (list shade nil nil nil 0 nil) by-shade)))))
                   (destructuring-bind (sh points tris normals base uvs) entry
                     (declare (ignore sh))
                     (let ((xv (map 'list (lambda (q) (the (xf q))) v))
                           (xn (map 'list (lambda (q) (the (xn q))) n)))
                       (setf (second entry) (append points xv)
                             (third entry) (append tris (mapcar (lambda (tri) (mapcar (lambda (i) (+ i base)) tri)) p))
                             (fourth entry) (append normals xn)
                             (fifth entry) (+ base (length v))
                             (sixth entry) (append uvs (coerce (bp-plane-uvs (coerce xv 'simple-vector) (coerce xn 'simple-vector)) 'list)))))))
      (loop for (shade points tris normals nil uvs) in (nreverse by-shade)
            collect (list (coerce points 'simple-vector) tris (coerce normals 'simple-vector) shade
                          (coerce uvs 'simple-vector)))))
   ("The same, in global coordinates."
    shaded-meshes (let ((c (the center)))
                    (loop for (v p n shade) in (the local-shaded)
                          collect (list (map 'simple-vector (lambda (q) (bp+ c q)) v) p n shade))))
   (color (if (the white?) (the light-color) (the dark-color)))
   (display-controls (list :color (the color)))

   (groups (cons (list* "body" '(0 0 0) (the patches)) (the parts)))
   (all-patches (loop for g in (the groups) append (cddr g)))
   (surface-group (loop for g in (the groups) for i from 0
                        append (make-list (length (cddr g)) :initial-element i)))
   (pivots (mapcar (lambda (g) (the (xf (apply #'bp-v (second g))))) (the groups)))

   ;; the surfaces stand at the origin (scaled and turned); only the mesh is moved to
   ;; CENTER, so a scene tessellates each kind once per color and size (*bp-mesh-cache*)
   (surface-specs
    (mapcar (lambda (patch)
              (multiple-value-bind (sections u-knots)
                  (let ((patch (bp-patch-sections patch)))
                    (if (eq (first patch) :interp) (bp-interp-sections (rest patch)) patch))
                (let ((p (min 3 (1- (length sections)))))
                  (list :u-degree p
                        :tolerance-factor (bp-patch-factor patch)
                        :hole (bp-patch-hole patch)
                        :u-knot-vector (or u-knots (bp-clamped-knots (length sections) p))
                        :control-points (loop for j below 9
                                              collect (mapcar (lambda (sec) (the (xf (car (nth j sec))))) sections))
                        :weights (loop for j below 9
                                       collect (mapcar (lambda (sec) (cdr (nth j sec))) sections))))))
            (the all-patches)))

   ("List of (points triangles normals uvs), one per group, the points relative to its
group's pivot, the normals each surface's own (bp-fix-normals), and each vertex's (u v):
Batten's on a surface, the face's own plane on a flat face (bp-plane-uvs)."
    local-meshes
    (let ((key (list (class-name (class-of self)) (the s) (the heading) (the mesh-tolerance))))
      (bt:with-recursive-lock-held (*bp-mesh-lock*)
        (or (and (the standard?) (gethash key *bp-mesh-cache*))
            (bp-cache-mesh key (the standard?)
                  (loop for g below (length (the groups))
                        for pivot in (the pivots)
                        collect (let ((points nil) (tris nil) (normals nil) (uvs nil) (base 0))
                                  (loop for surface in (list-elements (the surfaces))
                                        for sg in (the surface-group)
                                        when (= sg g)
                                          do (multiple-value-bind (v p n uv)
                                                 (apply #'bp-weld (the-object surface tolerance-mesh))
                                               (push (map 'simple-vector (lambda (q) (bp- q pivot)) v) points)
                                               (push (bp-fix-normals v p n) normals)
                                               (push uv uvs)
                                               (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                                               (incf base (length v))))
                                  ;; the body's flat faces (a cut's walls), each with its own normals
                                  (when (zerop g)
                                    (dolist (flat (remove-if #'fourth (the flat-faces)))
                                      (destructuring-bind (v p n &optional shade) flat
                                        (declare (ignore shade))
                                        (let ((xv (map 'simple-vector (lambda (q) (the (xf q))) v))
                                              (xn (map 'simple-vector (lambda (q) (the (xn q))) n)))
                                          (push xv points)
                                          (push xn normals)
                                          (push (bp-plane-uvs xv xn) uvs))
                                        (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                                        (incf base (length v)))))
                                  (list (apply #'concatenate 'simple-vector (nreverse points)) (nreverse tris)
                                        (apply #'concatenate 'simple-vector (nreverse normals))
                                        (apply #'concatenate 'simple-vector (nreverse uvs))))))))))

   ("(points triangles normals) of the whole piece at rest, points in global coordinates."
    mesh (let ((points nil) (tris nil) (normals nil) (base 0) (c (the center)))
           (loop for (v p n) in (the local-meshes) for pivot in (the pivots)
                 do (push (map 'simple-vector (lambda (q) (bp+ c pivot q)) v) points)
                    (push n normals)
                    (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                    (incf base (length v)))
           (list (apply #'concatenate 'simple-vector (nreverse points)) (nreverse tris)
                 (apply #'concatenate 'simple-vector (nreverse normals)))))

   (mesh-points (first (the mesh)))
   (mesh-triangles (second (the mesh)))
   (mesh-normals (third (the mesh)))
   (triangle-count (+ (length (the mesh-triangles))
                      (loop for (nil p) in (the local-shaded) sum (length p))))
   ("List of (name triangles pivot) per group, the pivot in mm relative to CENTER."
    part-summary (loop for g in (the groups) for (nil tris) in (the local-meshes) for pivot in (the pivots)
                       collect (list (first g) (length tris)
                                     (mapcar (lambda (x) (round x)) (list (get-x pivot) (get-y pivot) (get-z pivot))))))
   (surface-count (length (the all-patches))))

  :functions
  ((xf (p)
     "P from the park-size frame (facing +y) to the piece's, about its center: scaled
and turned by HEADING."
     (let* ((s (the s)) (g (* s (the girth-factor)))
            (cs (* g (cos (the heading)))) (sn (* g (sin (the heading)))))
       (bp-v (- (* cs (get-x p)) (* sn (get-y p)))
             (+ (* sn (get-x p)) (* cs (get-y p)))
             (* s (the height-factor) (get-z p)))))
   (xn (n)
     "The unit normal N from the park-size frame to the piece's: turned by HEADING, and
under the height and girth factors divided by them (a normal goes by the inverse
transpose), so a stretched face is still lit as it stands."
     (let* ((cs (cos (the heading))) (sn (sin (the heading)))
            (x (/ (get-x n) (the girth-factor))) (y (/ (get-y n) (the girth-factor))))
       (bp-unit (bp-v (- (* cs x) (* sn y)) (+ (* sn x) (* cs y))
                      (/ (get-z n) (the height-factor)))))))

  :hidden-objects
  ((surfaces :type 'bp-surface
             :sequence (:size (length (the all-patches)))
             :geometry-kernel surf:*batten-geometry-kernel*
             :mesh-tolerance (* (the mesh-tolerance)
                                (getf (nth (the-child index) (the surface-specs)) :tolerance-factor))
             :display-controls (the display-controls)
             :hole (getf (nth (the-child index) (the surface-specs)) :hole)
             :u-degree (getf (nth (the-child index) (the surface-specs)) :u-degree)
             :u-knot-vector (getf (nth (the-child index) (the surface-specs)) :u-knot-vector)
             :v-degree 2
             :v-knot-vector *bp-ring-knots*
             :control-points (getf (nth (the-child index) (the surface-specs)) :control-points)
             :weights (getf (nth (the-child index) (the surface-specs)) :weights))))

(defparameter *cs-shape-spec*
  '((:height "h" "Height" 85 120 5 100 "%")
    (:girth "g" "Girth" 85 120 5 100 "%")
    (:merlons "m" "Rook's battlements" 4 8 1 6 "")
    (:crown "q" "Queen's crown points" 5 12 1 8 "")
    (:cut "b" "Bishop's cut" 12 36 4 24 " mm")
    (:pawn-head "p" "Pawn's head" 80 125 5 100 "%")
    (:cross "k" "King's cross" 70 140 10 100 "%"))
  "The piece shapes a page may set for its own 3D view: (name letter label min max step standard
unit), whole numbers.  The letters make the shape's text, as h105g100m7q8b24p100k100.")

(defun cs-clean-shape (text)
  "The shape TEXT names, as a plist of *cs-shape-spec*'s names to whole numbers within their
ranges and on their steps, or nil for the standard shape.  TEXT is letter and number pairs in
any order with anything between them (h105,m7); what it does not name, or names out of range
or oddly, is standard."
  (let ((text (if (stringp text) text "")) (shape nil) (standard? t))
    (dolist (spec *cs-shape-spec*)
      (destructuring-bind (name letter label lo hi step default unit) spec
        (declare (ignore label unit))
        (let* ((at (position (char letter 0) text))
               (end (and at (position-if-not #'digit-char-p text :start (1+ at))))
               (digits (and at (subseq text (1+ at) (or end (length text)))))
               (n (if (and digits (<= 1 (length digits) 3)) (parse-integer digits) default))
               (n (if (<= lo n hi) (+ lo (* step (round (- n lo) step))) default)))
          (unless (= n default) (setq standard? nil))
          (setq shape (list* name n shape)))))
    (if standard? nil shape)))

(defun cs-shape-key (shape)
  "SHAPE's text, every parameter in *cs-shape-spec*'s order; the empty string for the standard."
  (if (null shape)
      ""
      (format nil "~{~a~}" (loop for (name letter nil nil nil nil default) in *cs-shape-spec*
                                 collect (format nil "~a~d" letter (getf shape name default))))))

(defun cs-shape-args (kind shape)
  "The inputs KIND's piece takes from SHAPE."
  (flet ((pc (name) (/ (getf shape name 100) 100)))
    (append (list :height-factor (pc :height) :girth-factor (pc :girth))
            (case kind
              (#\R (list :merlons (getf shape :merlons 6)))
              (#\Q (list :crown-balls (getf shape :crown 8)))
              (#\B (list :cut-width (getf shape :cut 24)))
              (#\P (list :head-factor (pc :pawn-head)))
              (#\K (list :cross-factor (pc :cross)))))))

(defun cs-piece-json (detail &optional shape)
  "With SHAPE (cs-clean-shape's plist), the six kinds in that shape and no furniture, made for
one page's own view (the app's my-pieces section) and not kept.  Otherwise:
The six Staunton kinds' meshes at DETAIL (:fine or :coarse), and (public-25) the table-top
table and stool as kinds T and S, as the JSON text the page's
script builds its 3D pieces from (public-18): the files pieces-fine.json and
pieces-coarse.json, which the lab's files door serves, so no page holds a piece on the
server.  Each kind faces +y (White's way; the page turns Black's half a turn) at park size:
its groups -- the body, then each movable part with its name and pivot -- each with points
p in whole mm relative to the group's pivot, unit normals n in hundredths (from the NURBS,
so a light mesh shades like the true surface), texture coordinates t, each vertex's (u v)
in whole units (Batten's lengths along the surface, about mm; split at a seam), and
triangles i; then its shaded flat faces
(a cut's walls), each drawn in SHADE times the piece's color.  colors gives White's and
Black's diffuse color.  The page gives every piece nodes of its own: X_ITE 16.2.0's pointer
sensors do not answer for a piece whose Group, IndexedFaceSet, or even only Coordinate and
Normal is a USE of another piece's (the chess rig, P4b)."
  (flet ((nums (out seq scale)
           (let ((first t))
             (map nil (lambda (p)
                        (dolist (x (list (get-x p) (get-y p) (get-z p)))
                          (format out "~:[,~;~]~d" first (round (* scale x)))
                          (setq first nil)))
                  seq)))
         (uvs (out seq)
           (let ((first t))
             (map nil (lambda (uv)
                        (format out "~:[,~;~]~d,~d" first (round (first uv)) (round (second uv)))
                        (setq first nil))
                  seq)))
         (rgb (c) (format nil "[~{~,3f~^,~}]" (subseq (coerce (lookup-color c) 'list) 0 3))))
    (with-output-to-string (out)
      (let ((p0 (make-object 'staunton-pawn)))
        (format out "{\"set\":\"staunton\",\"detail\":\"~(~a~)\",\"square\":600,\"colors\":{\"w\":~a,\"b\":~a},\"kinds\":{"
                detail (rgb (the-object p0 light-color)) (rgb (the-object p0 dark-color))))
      ;; public-25: then the table-top furniture, the table (T) and the stool (S), at a chord
      ;; tolerance scaled to their size (60 units fine: 6 mm at table-top)
      (loop for k in (if shape '(#\K #\Q #\R #\B #\N #\P) '(#\K #\Q #\R #\B #\N #\P #\T #\S)) for kfirst = t then nil
            do (let ((p (case k
                          (#\T (make-object 'park-table :detail detail :white? t :fine-tolerance 60))
                          (#\S (make-object 'park-stool :detail detail :white? t :fine-tolerance 60))
                          (t (apply #'make-object (bp-piece-type :staunton k) :detail detail :white? t
                                    (and shape (cs-shape-args k shape)))))))
                 (format out "~:[,~;~]\"~a\":{\"groups\":[" kfirst k)
                 (loop for g in (the-object p groups)
                       for (points tris normals tex) in (the-object p local-meshes)
                       for pivot in (the-object p pivots)
                       for gfirst = t then nil
                       do (format out "~:[,~;~]{\"name\":\"~a\",\"pivot\":[~d,~d,~d],\"p\":[" gfirst (first g)
                                  (round (get-x pivot)) (round (get-y pivot)) (round (get-z pivot)))
                          (nums out points 1)
                          (write-string "],\"n\":[" out)
                          (nums out normals 100)
                          (write-string "],\"t\":[" out)
                          (uvs out tex)
                          (format out "],\"i\":[~{~{~d~^,~}~^,~}]}" tris))
                 (write-string "],\"shaded\":[" out)
                 (loop for (points tris normals shade tex) in (the-object p local-shaded)
                       for sfirst = t then nil
                       do (format out "~:[,~;~]{\"shade\":~,3f,\"p\":[" sfirst shade)
                          (nums out points 1)
                          (write-string "],\"n\":[" out)
                          (nums out normals 100)
                          (write-string "],\"t\":[" out)
                          (uvs out tex)
                          (format out "],\"i\":[~{~{~d~^,~}~^,~}]}" tris))
                 (write-string "]}" out)))
      (write-string "}}" out))))

;;; The piece types are in staunton.lisp and chaturanga.lisp; bp-piece-type maps the
;;; app's kind characters to them.

(defun bp-piece-type (set kind)
  "The define-object for KIND (#\\K #\\Q #\\R #\\B #\\N #\\P) in SET (:staunton or :chaturanga)."
  (ecase set
    (:staunton (ecase kind (#\K 'staunton-king) (#\Q 'staunton-queen) (#\R 'staunton-rook)
                 (#\B 'staunton-bishop) (#\N 'staunton-knight) (#\P 'staunton-pawn)))
    (:chaturanga (ecase kind (#\K 'raja) (#\Q 'mantri) (#\R 'ratha)
                   (#\B 'gaja) (#\N 'ashva) (#\P 'padati)))))

;;; staunton.lisp -- the refined Staunton set, on bp-piece (batten-pieces.lisp).
;;; Profiles are cubic control polygons of (r z) in mm at park size (square 600);
;;; (r z 2) tightens a corner, (r z 3) makes it sharp.  Heights: pawn 600, rook 800,
;;; knight 900, bishop 1000, queen 1120, king 1250 (the app's park set: 0.6 to 1.25 m).

;;; ------------------------------------------------------------ shared profile parts

(defun bp-dome (zc radius from &key (n 5) (bulge 1.03))
  "Control points for the upper part of a ball about the axis at height ZC, from
FROM degrees to the pole, ending in a horizontal pair so the pole is smooth."
  (let* ((pts (bp-circle-pts 0 zc radius from 70 n :bulge bulge))
         (top (+ zc (* bulge radius))))
    (append pts (list (list (* 0.32 radius) top) (list 0 top)))))

(defun bp-ball (center radius &key (n 6))
  "Sections of a ball of RADIUS about CENTER (a point), a revolve with smooth poles."
  (let* ((b 1.03) (bottom (* -1 b radius)) (top (* b radius)))
    (bp-rev (append (list (list 0 bottom) (list (* 0.32 radius) bottom))
                    (bp-circle-pts 0 0 radius -70 70 n :bulge b)
                    (list (list (* 0.32 radius) top) (list 0 top)))
            :origin center)))

(defun bp-staunton-foot (r &key bottom?)
  "The Staunton foot: a rounded rim of radius R, a step and a bead, ending at (0.74 R,
0.45 R); with BOTTOM? a flat underside too (only a piece that leaves the board, the
knight in flight, could show it, and its arc peaks below a standing eye; on the
board it costs about 100 triangles for nothing)."
  (append (if bottom? (list '(0 0) (list (* 0.6 r) 0)) nil)
          (list (list r 0) (list (* 1.03 r) 5) (list (* 1.04 r) 24)
                (list (* 1.03 r) (* 0.2 r)) (list (* 0.96 r) (* 0.24 r))
                (list (* 0.85 r) (* 0.26 r)) (list (* 0.86 r) (* 0.31 r)) (list (* 0.89 r) (* 0.37 r))
                (list (* 0.84 r) (* 0.43 r)) (list (* 0.74 r) (* 0.45 r)))))

(defun bp-collar (z r-neck r-collar &key (h 30))
  "A turned collar (a flat ring with rounded edge) at height Z on a neck of R-NECK."
  (list (list r-neck z) (list (* 0.5 (+ r-neck r-collar)) (+ z 4)) (list r-collar (+ z 8))
        (list (* 1.02 r-collar) (+ z (* 0.5 h))) (list r-collar (+ z h -6))
        (list (* 0.5 (+ r-neck r-collar)) (+ z h -2)) (list r-neck (+ z h))))

(defun bp-block (x y z0 z1 a b &key (lateral *bp-x*) (k 1.3) (bottom? nil))
  "Sections of an upright rounded block centered on (X Y), from Z0 to Z1, half-sizes A
along LATERAL and B across it; closed on top, and below when BOTTOM?."
  (bp-tube (append (if bottom? (list (list x y z0 0 0 k)) nil)
                   (list (list x y z0 a b k 2) (list x y z1 a b k 2) (list x y z1 0 0 k)))
           :lateral lateral :dir *bp-z*))

;;; ------------------------------------------------------------ the pieces

(define-object staunton-rook (bp-piece)
  :input-slots
  (("Integer. How many merlons stand on the battlement; each is as wide as its share of the rim."
    merlons 6))
  :computed-slots
  ((own-standard? (= (the merlons) 6))
   (patches
    (cons (bp-rev (append (bp-staunton-foot 215)
                          '((140 110) (136 128) (150 150) (148 250) (140 450) (136 540))
                          (bp-collar 545 136 172 :h 32)
                          '((140 590) (160 615) (178 650) (184 700) (184 724 2) (172 728)
                            (142 728 2) (140 700) (140 684 2) (80 684) (0 684))))
          (loop for i below (the merlons)
                collect (let* ((th (* 2 pi (/ (+ i 0.5) (the merlons))))
                               (c (cos th)) (s (sin th)))
                          (bp-fine 0.6 (bp-block (* 162 c) (* 162 s) 724 805 (* 46 (/ 6 (the merlons))) 22
                                                 :lateral (bp-v (- s) c 0) :k 1.15))))))))

;;; The horse, shared by the Staunton knight and the ashva: a neck of horizontal
;;; slices, a head lofted down a spine from the poll to the muzzle, a mane, ears.

(defun bp-horse-neck (slices &key (k 1.1))
  "SLICES: (z back-y front-y half-width), interpolated, closed on top."
  (let ((last (car (last slices))))
    (cons :interp
          (bp-tube (append (mapcar (lambda (sl) (destructuring-bind (z yb yf a) sl
                                                  (list 0 (* 0.5 (+ yb yf)) z a (* 0.5 (- yf yb)) k)))
                                   slices)
                           (list (list 0 (* 0.5 (+ (second last) (third last))) (+ (first last) 20) 0 0 k)))
                   :lateral *bp-x* :dir *bp-z*))))

(defun bp-horse-head (&key (scale 1) (dy 0) (dz 0))
  "The head, from the poll (back, top) to the muzzle (front, low), interpolated."
  (flet ((s (y z a b) (list (+ dy (* scale y)) (+ dz (* scale z)) (* scale a) (* scale b))))
    (cons :interp
          (bp-tube (mapcar (lambda (e) (destructuring-bind (y z a b) (apply #'s e) (list 0 y z a b 1.08)))
                           '((-72 856 0 0) (-68 853 28 34) (-58 844 50 62) (-20 812 66 92) (40 772 66 96)
                             (110 718 58 74) (170 668 52 60) (210 636 48 50) (232 618 38 36)
                             (244 610 18 16) (248 607 0 0)))
                   :lateral *bp-x*))))

(defun bp-horse-mane (points &key (r 20))
  "A ridge through POINTS (z y) down the back of the neck."
  (let ((pts (mapcar (lambda (p) (list 0 (second p) (first p) r (* 1.1 r))) points)))
    ;; a plain control polygon: it hugs the points without the overshoot of a fit
    (bp-tube (append (list (list 0 (+ 10 (second (first pts))) (third (first pts)) 0 0))
                     pts
                     (list (let ((e (car (last pts)))) (list 0 (+ (second e) 14) (+ (third e) 4) 0 0))))
             :lateral *bp-x*)))

(defun bp-horse-ear (side &key (scale 1) (dy 0) (dz 0))
  "An ear on SIDE (1 or -1), pricked forward."
  (flet ((p (x y z a b) (list (* side x scale) (+ dy (* scale y)) (+ dz (* scale z)) (* scale a) (* scale b))))
    (bp-tube (list (p 32 -36 826 0 0) (p 32 -36 828 16 28) (p 35 -32 880 14 18) (p 37 -28 922 7 8) (p 38 -26 940 0 0))
             :lateral *bp-y*)))

;;; ------------------------------------------------------------ more pieces

(defun bp-ellipsoid (center rx ry rz &key (n 5))
  "Sections of an ellipsoid about CENTER with half-axes RX, RY, RZ (a revolve about x)."
  (let ((b 1.03))
    (bp-rev (append (list (list 0 (- (* b rx))) (list (* 0.32 ry) (- (* b rx))))
                    (mapcar (lambda (p) (list (* ry (first p)) (* rx (second p))))
                            (bp-circle-pts 0 0 1 -70 70 n :bulge b))
                    (list (list (* 0.32 ry) (* b rx)) (list 0 (* b rx))))
            :origin center :ax *bp-y* :ay *bp-z* :az *bp-x* :squash (/ rz ry))))

(define-object staunton-pawn (bp-piece)
  :input-slots
  (("Number. The head's radius as a multiple of the standard's 106; it stays seated on the collar."
    head-factor 1))
  :computed-slots
  ((own-standard? (= (the head-factor) 1))
   (patches
    (let ((r (* 106 (the head-factor))))
      (list (bp-rev (append (bp-staunton-foot 195)
                            '((120 100) (96 140) (86 230) (77 320) (72 362) (72 372)
                              (112 374) (146 380) (148 397) (122 407) (76 413) (70 426))
                            ;; the dome starts 62 degrees below its center: its foot stays where
                            ;; the standard head's is
                            (bp-dome (+ 534 (* (- r 106) (sin (* 62 (/ pi 180))))) r -62))))))))

;;; The mitre's cut, done as a woodturner's saw cut: the mitre is ONE revolved dome
;;; (so above and below the cut it is the same surface and the halves line up), a
;;; hole is trimmed out of it where the cut opens (Batten's trimmed tessellation),
;;; and three flat faces close the cut: the lower wall, the upper wall and the floor,
;;; each with its own normal, so its edges stay sharp.  The cut is the slab between
;;; two parallel planes rising toward +x, sawn in from the front (+y) to a floor plane
;;; a little behind the axis.

(defparameter *bp-mitre-profile*
  '((70 644) (84 656) (102 684) (112 730) (113 790) (100 856) (66 908) (32 936) (16 946) (0 950))
  "The mitre's dome, a control polygon of (r z).")

(defun bp-turn-z (p turn)
  "P turned TURN radians about Z."
  (let ((c (cos turn)) (s (sin turn)))
    (bp-v (- (* c (get-x p)) (* s (get-y p))) (+ (* s (get-x p)) (* c (get-y p))) (get-z p))))

(defparameter *bp-mitre-turn* (+ pi 0.61d0)
  "Which way the cut opens, as a turn about Z from +y (the enemy): toward the owner,
35 degrees to his right, so each player sees his own bishops' cuts.")

(defun bp-mitre-sections (&optional (turn *bp-mitre-turn*))
  ;; the ring turned so that v = 0 (its seam) is behind the cut and v = 1/2 at its mouth
  (bp-rev *bp-mitre-profile* :ax (bp-turn-z (bp-v 0 -1 0) turn) :ay (bp-turn-z *bp-x* turn)))

(defun bp-sections-surface (sections)
  "A bp-surface of SECTIONS as they stand, for evaluating points on it."
  (let ((p (min 3 (1- (length sections)))))
    (make-object 'bp-surface :geometry-kernel surf:*batten-geometry-kernel*
                             :u-degree p :u-knot-vector (bp-clamped-knots (length sections) p)
                             :v-degree 2 :v-knot-vector *bp-ring-knots*
                             :control-points (loop for j below 9 collect (mapcar (lambda (sec) (car (nth j sec))) sections))
                             :weights (loop for j below 9 collect (mapcar (lambda (sec) (cdr (nth j sec))) sections)))))

(defun bp-bisect (f lo hi &optional (n 44))
  "A root of F between LO and HI, where F changes sign."
  (let ((flo (funcall f lo)))
    (dotimes (i n (* 0.5 (+ lo hi)))
      (let* ((m (* 0.5 (+ lo hi))) (fm (funcall f m)))
        (if (eq (minusp fm) (minusp flo)) (setq lo m flo fm) (setq hi m))))))

(defun bp-mitre-cut (sections &key (turn *bp-mitre-turn*) (slope (/ pi 5.6)) (z 795) (width 24)
                                   (floor-y -25) (n 24) (shade 0.45))
  "The cut in the mitre SECTIONS: (values hole flat-faces).  HOLE is the clockwise (u v)
polyline the cut opens in the dome; FLAT-FACES the walls and the floor, as
(points triangles normals shade) in the piece's park-size frame.  In the cut's own
frame (the piece's turned by TURN, the cut opening toward +y) its planes are
z - tan(SLOPE) x = Z -/+ WIDTH/2 and its floor is the plane y = FLOOR-Y.  The faces
are drawn in the piece's color times SHADE, standing in for the cut's own shadow."
  (let* ((s (bp-sections-surface sections))
         (ta (tan slope))
         (c1 (- z (* 0.5 width))) (c2 (+ z (* 0.5 width))))
    (labels ((pt (u v) (the-object s (point u v)))
             (in-cut (p) (bp-turn-z p (- turn)))
             (level (p) (let ((q (in-cut p))) (- (get-z q) (* ta (get-x q)))))
             (u-at (c v) (bp-bisect (lambda (u) (- (level (pt u v)) c)) 0d0 1d0))
             (v-at (c lo hi) (bp-bisect (lambda (v) (- (get-y (in-cut (pt (u-at c v) v))) floor-y)) lo hi))
             (edge (c v0 v1) (loop for i from 0 to n
                                   collect (let ((v (+ v0 (* (- v1 v0) (/ i n))))) (list (u-at c v) v)))))
      (let* ((lower (edge c1 (v-at c1 0.02d0 0.25d0) (v-at c1 0.75d0 0.98d0)))
             (upper (edge c2 (v-at c2 0.02d0 0.25d0) (v-at c2 0.75d0 0.98d0)))
             (hole (append lower (reverse upper)))
             (lower-3d (mapcar (lambda (uv) (apply #'pt uv)) lower))
             (upper-3d (mapcar (lambda (uv) (apply #'pt uv)) upper))
             (up (bp-turn-z (bp-unit (bp-v (- ta) 0 1)) turn)))
        (flet ((wall (arc normal)
                 ;; the arc closed by its chord on the floor, a fan from the chord's middle
                 (let* ((mid (bp* 0.5 (bp+ (first arc) (car (last arc)))))
                        (points (coerce (cons mid arc) 'simple-vector)))
                   (list points
                         (loop for i from 1 below (length arc) collect (list 0 i (1+ i)))
                         (make-array (length points) :initial-element normal)))))
          (values hole
                  (list (append (wall lower-3d up) (list shade))
                        (append (wall upper-3d (bp* -1 up)) (list shade))
                        ;; the floor, between the two walls' chords
                        (list (vector (first lower-3d) (car (last lower-3d)) (car (last upper-3d)) (first upper-3d))
                              (list (list 0 1 2) (list 0 2 3))
                              (make-array 4 :initial-element (bp-turn-z *bp-y* turn))
                              shade))))))))

(define-object staunton-bishop (bp-piece)
  :input-slots
  (("Number. The width of the mitre's cut, mm at park size." cut-width 24))
  :computed-slots
  ((own-standard? (= (the cut-width) 24))
   (mitre (bp-mitre-sections))
   (cut (multiple-value-list (bp-mitre-cut (the mitre) :width (the cut-width))))
   (patches
    (list (bp-rev (append (bp-staunton-foot 215)
                          '((124 118) (96 190) (82 380) (76 560))
                          (bp-collar 565 76 128 :h 34)
                          (bp-collar 605 72 102 :h 26)
                          '((70 640) (68 648 2) (40 652) (0 652))))
          ;; the mitre, one dome with the cut trimmed out of it
          (bp-trim (first (the cut)) (the mitre))
          ;; the finial: a small neck and ball on the mitre's tip
          (bp-fine 0.4 (bp-rev (append '((0 940) (12 942) (13 950))
                                       (bp-dome 974 24 -55 :n 4))))))
   (flat-faces (second (the cut)))))

(define-object staunton-knight (bp-piece)
  :computed-slots
  ((patches
    (list (bp-rev (append (bp-staunton-foot 215)
                          '((140 110) (132 135) (142 165) (160 185) (160 200 2) (120 208) (0 208))))))
   (parts
    ;; the head and neck move as one, about the base of the neck (for rearing)
    (list (list "head" '(0 -10 205)
                 (bp-horse-neck '((190 -125 105 100) (280 -132 90 90) (380 -132 72 82) (480 -124 58 76)
                                  (580 -110 60 72) (680 -92 66 68) (770 -72 60 64) (830 -56 28 54)))
                 (bp-horse-head)
                 (bp-horse-mane '((215 -118) (290 -126) (420 -127) (560 -108) (690 -88) (790 -66)
                                  (845 -50)))
                 (bp-fine 0.75 (bp-horse-ear 1)) (bp-fine 0.75 (bp-horse-ear -1))
                 ;; the round cheeks and jaw, the eyes, the nostrils and a forelock
                 (bp-ellipsoid (bp-v 0 6 752) 64 74 70)
                 (bp-fine 0.6 (bp-ball (bp-v 57 42 795) 13 :n 3))
                 (bp-fine 0.6 (bp-ball (bp-v -57 42 795) 13 :n 3))
                 (bp-fine 0.5 (bp-ball (bp-v 30 232 632) 13 :n 3))
                 (bp-fine 0.5 (bp-ball (bp-v -30 232 632) 13 :n 3))
                 (bp-tube '((0 -36 862 0 0) (0 -30 860 18 10) (0 -4 842 16 9) (0 22 820 10 6)
                            (0 30 812 0 0))
                          :lateral *bp-x*))))))

(define-object staunton-queen (bp-piece)
  :input-slots
  (("Integer. How many balls stand on the crown's rim." crown-balls 8))
  :computed-slots
  ((own-standard? (= (the crown-balls) 8))
   (patches
    (cons (bp-rev (append (bp-staunton-foot 228)
                          '((130 128) (100 220) (86 450) (80 640))
                          (bp-collar 645 80 138 :h 36)
                          (bp-collar 690 82 116 :h 28)
                          '((84 730) (96 790) (130 860) (164 900 2) (152 912) (132 914) (110 930)
                            (80 972) (44 998) (24 1010) (20 1024))
                          (bp-dome 1066 40 -60 :n 4)))
          (loop for i below (the crown-balls)
                collect (let ((th (* 2 pi (/ (+ i 0.5) (the crown-balls)))))
                          (bp-fine 0.6 (bp-ball (bp-v (* 156 (cos th)) (* 156 (sin th)) 921) 22 :n 3))))))))

(define-object staunton-king (bp-piece)
  :input-slots
  (("Number. The cross's size as a multiple of the standard's, about its foot." cross-factor 1))
  :computed-slots
  ((own-standard? (= (the cross-factor) 1))
   (patches
    (list (bp-rev (append (bp-staunton-foot 238)
                          '((136 132) (106 230) (90 480) (84 690))
                          (bp-collar 695 84 146 :h 38)
                          (bp-collar 742 86 124 :h 30)
                          '((90 785) (108 850) (146 915) (160 945 2) (146 954) (122 956)
                            (100 976) (70 1010) (42 1030) (34 1040 2) (32 1062 2) (0 1062))))))
   (parts
    ;; the cross pattee, arms flaring to their ends, about its foot
    (flet ((arm (spine dir)
             ;; each section (x y z a b k [corner]) scaled about the cross's foot
             (bp-tube (mapcar (lambda (sec)
                                (destructuring-bind (x y z a b &rest more) sec
                                  (let ((f (the cross-factor)))
                                    (list* (* f x) (* f y) (+ 1062 (* f (- z 1062))) (* f a) (* f b) more))))
                              spine)
                      :lateral *bp-y* :dir dir)))
      (list (list "cross" '(0 0 1062)
                  (arm '((0 0 1168 20 15 1.15) (60 0 1168 20 21 1.15) (84 0 1168 20 31 1.15 2) (84 0 1168 0 0 1.15)) *bp-x*)
                  (arm '((0 0 1168 20 15 1.15) (-60 0 1168 20 21 1.15) (-84 0 1168 20 31 1.15 2) (-84 0 1168 0 0 1.15)) *bp-x*)
                  (arm '((0 0 1168 20 15 1.15) (0 0 1228 20 21 1.15) (0 0 1256 20 31 1.15 2) (0 0 1256 0 0 1.15)) *bp-z*)
                  (arm '((0 0 1168 20 15 1.15) (0 0 1110 20 20 1.15) (0 0 1056 20 28 1.15 2) (0 0 1056 0 0 1.15)) *bp-z*)))))))

;;; public-25: the table-top furniture -- a stone park chess table and two stools, turned like
;;; the pieces and sent with them (cs-piece-json's kinds T and S).  Units are the board's
;;; (park-size mm, a square 600).  At table-top size the world is scaled 1:10, so 7,580 units are
;;; the 0.758 m from the floor to the board's top (data-xr): the table stands from the floor to
;;; the board's underside (z -60), and the page sets a stool where the headset seat puts each
;;; player, 0.65 m (6,500 units) from the board's center.
(defparameter *cs-table-floor* -7580)

(define-object park-table (bp-piece)
  :computed-slots
  ;; a round top 0.86 m across with a rounded edge, flush with the board's underside; a turned
  ;; pedestal; a flared foot on the floor
  ((patches
    (let ((f *cs-table-floor*))
      (list (bp-rev (list (list 0 f) (list 2500 f) (list 2600 (+ f 60) 2)
                          (list 2580 (+ f 260)) (list 2200 (+ f 420)) (list 1300 (+ f 700))
                          (list 950 (+ f 1300)) (list 820 -5200) (list 780 -2600) (list 850 -1500)
                          (list 1200 -900) (list 2200 -660) (list 3600 -580) (list 4200 -560)
                          (list 4320 -470) (list 4340 -250) (list 4300 -110) (list 4150 -60 2) (list 0 -60))))))))

(define-object park-stool (bp-piece)
  :computed-slots
  ;; a stone drum stool, 0.34 m across and 0.45 m high, a waist and a rounded seat
  ((patches
    (let ((f *cs-table-floor*))
      (list (bp-rev (list (list 0 f) (list 1500 f) (list 1560 (+ f 70) 2)
                          (list 1450 (+ f 400)) (list 1150 (+ f 1600)) (list 1100 (+ f 2800))
                          (list 1350 (+ f 3700)) (list 1650 (+ f 4250)) (list 1700 (+ f 4380))
                          (list 1620 (+ f 4480)) (list 1400 (+ f 4500) 2) (list 0 (+ f 4500)))))))))

(define-object model (base-object)
  ;; The board and the lawn only.  The page's script builds the pieces itself, from
  ;; cs-piece-json's files (public-18): until then each 3D page held its pieces' X3D on the
  ;; server, about 11.7 MB a page; the scene is now the board's 15 KB, the same for every page.
  :input-slots
  ((square-size 600)
   (tile-thickness 60)
   (ground-size 10000))
  :functions
  ((square-point (i)
     (translate (the center)
                :right (* (- (cs-file i) 3.5) (the square-size))
                :rear (* (- (cs-rank i) 3.5) (the square-size)))))
  :objects
  ((ground :type 'box :width (the ground-size) :length (the ground-size) :height 20
           :center (translate (the center) :down (+ (the tile-thickness) 10))
           :display-controls (list :color :green-forest))
   (border :type 'box :width (+ (* 8 (the square-size)) 300) :length (+ (* 8 (the square-size)) 300)
           :height (- (the tile-thickness) 10)
           :center (translate (the center) :down (/ (+ (the tile-thickness) 10) 2))
           :display-controls (list :color :brown-dark))
   (tiles :type 'box :sequence (:size 64)
          :width (the square-size) :length (the square-size) :height (the tile-thickness)
          :center (translate (the (square-point (the-child index))) :down (/ (the tile-thickness) 2))
          :display-controls (list :color (if (oddp (+ (cs-file (the-child index)) (cs-rank (the-child index))))
                                             :wheat :sienna)))))

;;; ---------------- the pieces as closed solids, for 3D printing ----------------

;;; The display meshes (pieces-fine.json, pieces-coarse.json) are not solids, and need not be:
;;; a piece stands on the board, so its foot has no underside; a rook's merlons, the knight's
;;; neck and the king's cross arms are open where they sink into another surface; and the
;;; bishop's cut is a hole trimmed out of the mitre, closed by flat walls that do not share its
;;; edges.  None of that shows on the board, and a slicer refuses all of it.
;;;
;;; Here each patch is meshed alone (the bishop's mitre untrimmed), its openings capped (each
;;; is a flat ring: a foot's underside, a block's bottom, an arm's root), turned to face
;;; outward, and the patches are joined into one solid by Manifold (geom-base's united-mesh);
;;; the bishop's cut is then subtracted, as the slab bp-mitre-cut describes.  The result is
;;; rounded to whole microns, as the file holds it, and checked closed after the rounding (one
;;; shell, every edge in two triangles that agree, no triangle without area).  In mm at
;;; *cs-print-scale*: a king of 100 mm, tournament size.
;;;
;;; The standard set's solids are made in-house, once, into pieces-print.json (print-files.lisp
;;; writes it and checks it); the page writes a visitor's STL from that file.  A piece in a
;;; page's own shape (the Piece shapes sliders) is made here on the server when the page asks
;;; for it (cs-print-kind-json in doors.lisp), so the server's image must carry Manifold's
;;; library (libmanifoldc).

(defparameter *cs-print-scale* 0.08d0
  "Millimeters of print per millimeter of the park set: a king of 100 mm.")

(defparameter *cs-print-tolerance* 2d0
  "The chord tolerance of the print meshes, in mm at park size (0.16 mm printed).")

(defparameter *cs-print-kinds*
  '((#\K . "king") (#\Q . "queen") (#\R . "rook") (#\B . "bishop") (#\N . "knight") (#\P . "pawn"))
  "The kinds printed, each (kind-char . name); a kind's STL is chaturanga-<name>.stl.")

(defun cs-print-file-name (name) (format nil "chaturanga-~a.stl" name))

(defun cs-print-boundary-loops (tris)
  "The open boundary of TRIS (lists of three indexes) as loops of vertex indexes, each in the
direction its triangles run along it."
  (let ((count (make-hash-table :test #'equal)) (next (make-hash-table)) (loops nil))
    (dolist (tri tris)
      (loop for (a b) in (list (list (first tri) (second tri)) (list (second tri) (third tri))
                               (list (third tri) (first tri)))
            do (incf (gethash (if (< a b) (cons a b) (cons b a)) count 0))))
    (dolist (tri tris)
      (loop for (a b) in (list (list (first tri) (second tri)) (list (second tri) (third tri))
                               (list (third tri) (first tri)))
            when (= 1 (gethash (if (< a b) (cons a b) (cons b a)) count))
              do (setf (gethash a next) b)))
    (loop while (plusp (hash-table-count next))
          do (let* ((start (block first (maphash (lambda (k v) (declare (ignore v)) (return-from first k)) next)))
                    (loop-list (loop for v = start then (gethash v next)
                                     for guard from 0
                                     while (and v (or (zerop guard) (/= v start)) (< guard 100000))
                                     collect v)))
               (dolist (v loop-list) (remhash v next))
               (push loop-list loops)))
    loops))

(defun cs-print-cap (points tris)
  "POINTS (a vector) and TRIS with each open loop closed by a fan from its centroid, the fan
running against the loop so it agrees with the triangles beside it: (values points tris
caps flatness), FLATNESS the largest distance of a capped loop's point from its centroid's
plane (0 for a flat ring)."
  (let ((pts (make-array (length points) :adjustable t :fill-pointer t :initial-contents points))
        (out tris) (caps 0) (flatness 0d0))
    (dolist (lp (cs-print-boundary-loops tris))
      (when (>= (length lp) 3)
        (let* ((n (length lp))
               (c (bp* (/ 1d0 n) (apply #'bp+ (mapcar (lambda (i) (aref pts i)) lp))))
               (ci (fill-pointer pts))
               ;; the loop's plane, by Newell's method
               (normal (let ((x 0d0) (y 0d0) (z 0d0))
                         (loop for (i j) on (append lp (list (first lp))) while j
                               do (let ((p (aref pts i)) (q (aref pts j)))
                                    (incf x (* (- (get-y p) (get-y q)) (+ (get-z p) (get-z q))))
                                    (incf y (* (- (get-z p) (get-z q)) (+ (get-x p) (get-x q))))
                                    (incf z (* (- (get-x p) (get-x q)) (+ (get-y p) (get-y q))))))
                         (bp-v x y z))))
          (unless (zerop (length-vector normal))
            (let ((u (bp-unit normal)))
              (dolist (i lp)
                (setf flatness (max flatness (abs (dot-vectors u (bp- (aref pts i) c))))))))
          (vector-push-extend c pts)
          (loop for (a b) on (append lp (list (first lp))) while b
                do (push (list b a ci) out))
          (incf caps))))
    (values (coerce pts 'simple-vector) out caps flatness)))

(defun cs-print-outward (points tris)
  "TRIS turned to face outward: all of them reversed when they enclose a negative volume."
  (if (minusp (geom-base::mesh-data-volume points tris))
      (mapcar (lambda (tri) (list (first tri) (third tri) (second tri))) tris)
      tris))

(defun cs-print-scaled (points)
  (map 'simple-vector (lambda (p) (bp* *cs-print-scale* p)) points))

(defun cs-print-patch-solid (spec tolerance)
  "The patch SPEC (one of a piece's surface-specs) meshed untrimmed at TOLERANCE, welded,
capped and turned outward, as a geom-base mesh-solid in print mm; second value a plist of
what was done to it."
  (let ((surface (make-object 'bp-surface :geometry-kernel surf:*batten-geometry-kernel*
                                          :mesh-tolerance (* tolerance (getf spec :tolerance-factor))
                                          :hole nil
                                          :u-degree (getf spec :u-degree)
                                          :u-knot-vector (getf spec :u-knot-vector)
                                          :v-degree 2 :v-knot-vector *bp-ring-knots*
                                          :control-points (getf spec :control-points)
                                          :weights (getf spec :weights))))
    (multiple-value-bind (v p) (bp-weld (first (the-object surface tolerance-mesh))
                                        (second (the-object surface tolerance-mesh)))
      (multiple-value-bind (v p caps flatness) (cs-print-cap v p)
        (let* ((sv (cs-print-scaled v))
               (tris (cs-print-outward sv p)))
          (values (make-object 'geom-base::mesh-solid :vertices sv :triangles (coerce tris 'vector))
                  (list :triangles (length tris) :caps caps :flatness (float flatness 1.0))))))))

(defun cs-print-mitre-slab (&key (turn *bp-mitre-turn*) (slope (/ pi 5.6)) (z 795) (width 24)
                                 (floor-y -25) (reach 160) (girth-factor 1) (height-factor 1))
  "The bishop's cut as a solid, in print mm: in the cut's frame (bp-mitre-cut's) the slab
between the planes z - tan(SLOPE) x = Z -/+ WIDTH/2, in front of the floor y = FLOOR-Y, out to
REACH beyond the mitre; turned by TURN into the piece's frame, then stretched as a piece of that
shape is (x and y by GIRTH-FACTOR, z by HEIGHT-FACTOR, as bp-piece's xf), so the cut stays where
the piece's own cut is.  Stretching keeps a convex slab convex."
  (let* ((ta (tan slope)) (c1 (- z (* 0.5 width))) (c2 (+ z (* 0.5 width)))
         (corner (lambda (xi yi ci)
                   (let ((x (if (zerop xi) (- reach) reach))
                         (y (if (zerop yi) floor-y reach))
                         (c (if (zerop ci) c1 c2)))
                     (let ((p (bp-turn-z (bp-v x y (+ c (* ta x))) turn)))
                       (bp* *cs-print-scale*
                            (bp-v (* girth-factor (get-x p)) (* girth-factor (get-y p))
                                  (* height-factor (get-z p))))))))
         (points (coerce (loop for i below 8 collect (funcall corner (ldb (byte 1 2) i) (ldb (byte 1 1) i) (ldb (byte 1 0) i)))
                         'simple-vector))
         (centroid (bp* 0.125d0 (apply #'bp+ (coerce points 'list))))
         ;; the six faces as quads of corner numbers (4 x + 2 y + c), split in two; each
         ;; triangle turned to face away from the centroid (the slab is convex)
         (quads '((0 1 3 2) (4 6 7 5) (0 4 5 1) (2 3 7 6) (0 2 6 4) (1 5 7 3)))
         (tris (loop for (a b c d) in quads
                     append (loop for tri in (list (list a b c) (list a c d))
                                  collect (destructuring-bind (i j k) tri
                                            (let* ((p (svref points i)) (q (svref points j)) (r (svref points k))
                                                   (n (bp-cross (bp- q p) (bp- r p))))
                                              (if (minusp (dot-vectors n (bp- p centroid))) (list i k j) tri)))))))
    (make-object 'geom-base::mesh-solid :vertices points :triangles (coerce tris 'vector))))

(defun cs-print-rounded (solid)
  "SOLID (a mesh-solid in mm) as the file holds it: each coordinate a whole micron, vertices
that round to the same point made one, triangles that lose their area to that left out.
Values: the vertices (a list of integer triples, microns), the triangles (a list of index
triples), the vertices merged and the triangles left out."
  (let ((seen (make-hash-table :test #'equal))
        (vs (the-object solid geom-base::vertices))
        (points nil) (n 0) (merged 0) (dropped 0) (tris nil))
    (let ((new (map 'vector
                    (lambda (p)
                      (let ((key (list (round (* 1000 (get-x p))) (round (* 1000 (get-y p)))
                                       (round (* 1000 (get-z p))))))
                        (or (let ((old (gethash key seen))) (when old (incf merged)) old)
                            (prog1 (setf (gethash key seen) n) (push key points) (incf n)))))
                    vs)))
      (map nil (lambda (tri)
                 (let ((a (aref new (first tri))) (b (aref new (second tri))) (c (aref new (third tri))))
                   (if (or (= a b) (= b c) (= a c)) (incf dropped) (push (list a b c) tris))))
           (the-object solid geom-base::triangles)))
    (values (nreverse points) (nreverse tris) merged dropped)))

(defun cs-print-mesh (points tris)
  "The mesh-solid, in mm, of POINTS (integer triples, microns) and TRIS."
  (make-object 'geom-base::mesh-solid
               :vertices (map 'simple-vector (lambda (p) (bp* 0.001d0 (apply #'bp-v p))) points)
               :triangles (coerce tris 'vector)))

(defun cs-print-solid (kind &key (tolerance *cs-print-tolerance*) shape)
  "The piece KIND (a kind character) as one closed solid in print mm, rounded to microns, in
SHAPE (cs-clean-shape's plist; nil is the standard piece, the one the print file holds).
Values: a geom-base mesh-solid; its vertices (integer triples, microns); its triangles; and a
plist: each patch's report, what the rounding merged and left out, and the result's check."
  (let* ((piece (apply #'make-object (bp-piece-type :staunton kind) :square-size 600 :white? t
                       (and shape (cs-shape-args kind shape))))
         (reports nil)
         (solids (loop for spec in (the-object piece surface-specs)
                       collect (multiple-value-bind (solid report) (cs-print-patch-solid spec tolerance)
                                 (push report reports)
                                 solid)))
         (united (make-object 'geom-base::united-mesh :mesh (first solids) :other-mesh (rest solids)))
         (cut (if (char= kind #\B)
                  (make-object 'geom-base::subtracted-mesh
                               :mesh united
                               :other-mesh (cs-print-mitre-slab :width (the-object piece cut-width)
                                                                :girth-factor (the-object piece girth-factor)
                                                                :height-factor (the-object piece height-factor)))
                  united)))
    (multiple-value-bind (points tris merged dropped) (cs-print-rounded cut)
      (let ((result (cs-print-mesh points tris)))
        (values result points tris
                (list :patches (nreverse reports) :merged merged :dropped dropped
                      :check (the-object result geom-base::check)))))))

(defun cs-print-closed? (check)
  "True for a check (mesh-solid's) of one closed shell with no triangle without area."
  (and (geom-base::mesh-check-closed? check)
       (eql 1 (getf check :shells))
       (eql 0 (getf check :degenerate))))

(defun cs-print-made ()
  "Each of *cs-print-kinds* made: a list of (kind name solid points triangles report).  A kind
that is not closed is an error."
  (loop for (kind . name) in *cs-print-kinds*
        collect (multiple-value-bind (solid points tris report) (cs-print-solid kind)
                  (unless (cs-print-closed? (getf report :check))
                    (error "The ~a is not closed: ~s" name (getf report :check)))
                  (list kind name solid points tris report))))

(defun cs-print-json (made)
  "The text of *cs-print-file* for MADE (cs-print-made's): each kind its height in mm, its
vertices in microns (x y z ...) and its triangles (a b c ...)."
  (with-output-to-string (o)
    (format o "{\"units\":\"micron\",\"kinds\":{")
    (loop for (kind nil nil points tris report) in made
          for first = t then nil
          do (format o "~:[,~;~]\"~a\":{\"h\":~,2f,\"p\":[~{~{~d,~d,~d~}~^,~}],\"i\":[~{~{~d,~d,~d~}~^,~}]}"
                     first kind (third (getf (getf report :check) :size)) points tris))
    (format o "}}")))
