;;; print-files.lisp -- in-house: the pieces as closed solids for 3D printing.
;;;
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
;;; One file, pieces-print.json (*cs-print-file*), beside the piece meshes: the six solids as
;;; vertices and triangles, from which the page writes the STL a visitor asks for.  After
;;; load.lisp, and after any change to a piece's patches:
;;;
;;;   (load "/projects/gw/chaturanga/print-files.lisp")
;;;   (chaturanga::cs-write-print-files)
;;;
;;; which also writes each solid as a binary STL under a second folder, for checking in a
;;; slicer; those are not deployed.  Needs the Manifold library (the Gendl images carry it).
;;; Not part of the deployed file: it writes to the host's disk, and the page only fetches
;;; what it wrote.

(in-package :chaturanga)

(defvar *cs-assets-dir*
  (merge-pathnames "assets/" (make-pathname :name nil :type nil :version nil
                                             :defaults (or *load-truename* *default-pathname-defaults*)))
  "The repository's assets/ folder: the 3D board's textures, the pieces' meshes and texture
atlases and the print solids, the files the page fetches.  The in-house tools write here.")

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
                                 (floor-y -25) (reach 160))
  "The bishop's cut as a solid, in print mm: in the cut's frame (bp-mitre-cut's) the slab
between the planes z - tan(SLOPE) x = Z -/+ WIDTH/2, in front of the floor y = FLOOR-Y, out to
REACH beyond the mitre; turned by TURN into the piece's frame."
  (let* ((ta (tan slope)) (c1 (- z (* 0.5 width))) (c2 (+ z (* 0.5 width)))
         (corner (lambda (xi yi ci)
                   (let ((x (if (zerop xi) (- reach) reach))
                         (y (if (zerop yi) floor-y reach))
                         (c (if (zerop ci) c1 c2)))
                     (bp* *cs-print-scale* (bp-turn-z (bp-v x y (+ c (* ta x))) turn)))))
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

(defun cs-print-solid (kind &key (tolerance *cs-print-tolerance*))
  "The piece KIND (a kind character) as one closed solid in print mm, rounded to microns.
Values: a geom-base mesh-solid; its vertices (integer triples, microns); its triangles; and a
plist: each patch's report, what the rounding merged and left out, and the result's check."
  (let* ((piece (make-object (bp-piece-type :staunton kind) :square-size 600 :white? t))
         (reports nil)
         (solids (loop for spec in (the-object piece surface-specs)
                       collect (multiple-value-bind (solid report) (cs-print-patch-solid spec tolerance)
                                 (push report reports)
                                 solid)))
         (united (make-object 'geom-base::united-mesh :mesh (first solids) :other-mesh (rest solids)))
         (cut (if (char= kind #\B)
                  (make-object 'geom-base::subtracted-mesh :mesh united :other-mesh (cs-print-mitre-slab))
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

(defun cs-check-print-file (&optional (dir *cs-assets-dir*))
  "T when *cs-print-file* under DIR is what cs-write-print-files writes now (a deploy must not
carry solids older than its pieces)."
  (let ((path (merge-pathnames *cs-print-file* dir)))
    (and (probe-file path)
         (string= (cs-print-json (cs-print-made))
                  (with-open-file (i path :external-format :utf-8)
                    (let ((s (make-string (file-length i))))
                      (subseq s 0 (read-sequence s i)))))
         t)))

(defun cs-write-print-files (&optional (dir *cs-assets-dir*)
                                       (stl-dir "/projects/tmp-shots/chess-lab/print-stl/"))
  "Write *cs-print-file* under DIR (cs-print-json), and each solid as chaturanga-<name>.stl
under STL-DIR when one is given.  A kind that is not closed is an error and nothing is
written.  A list: the file and its length, then each (name triangles vertices height-mm
volume-mm3 merged dropped)."
  (let* ((made (cs-print-made))
         (text (cs-print-json made)))
    (with-open-file (o (merge-pathnames *cs-print-file* dir) :direction :output
                                                             :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    (when stl-dir
      (ensure-directories-exist stl-dir)
      (loop for (nil name solid) in made
            do (geom-base::write-mesh-stl (list solid) (merge-pathnames (cs-print-file-name name) stl-dir))))
    (cons (list *cs-print-file* (length text))
          (loop for (nil name nil points tris report) in made
                collect (let ((check (getf report :check)))
                          (list name (length tris) (length points)
                                (/ (round (third (getf check :size)) 0.1) 10.0)
                                (round (getf check :volume))
                                (getf report :merged) (getf report :dropped)))))))
