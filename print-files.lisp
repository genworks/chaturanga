;;; print-files.lisp -- in-house: the print solids' file, pieces-print.json.
;;;
;;; The pieces as closed solids for 3D printing are made in solids.lisp (cs-print-solid; how,
;;; and why the display meshes would not do, is said there).  This file writes the standard
;;; set's six into one file, pieces-print.json (*cs-print-file*), beside the piece meshes: the
;;; six solids as vertices and triangles, from which the page writes the STL a visitor asks
;;; for.  After load.lisp, and after any change to a piece's patches:
;;;
;;;   (load "<this directory>/print-files.lisp")
;;;   (chaturanga::cs-write-print-files)
;;;
;;; which also writes each solid as a binary STL under a second folder, for checking in a
;;; slicer; those are not deployed.  Needs the Manifold library (the Gendl images carry it).
;;; Not part of the deployed file: it writes to the host's disk, and the page only fetches
;;; what it wrote.  A piece in a page's own shape is not in the file: the server makes it when
;;; the page asks (cs-print-kind-json in doors.lisp).

(in-package :chaturanga)

(defvar *cs-assets-dir*
  (merge-pathnames "assets/" (make-pathname :name nil :type nil :version nil
                                             :defaults (or *load-truename* *default-pathname-defaults*)))
  "The repository's assets/ folder: the 3D board's textures, the pieces' meshes and texture
atlases and the print solids, the files the page fetches.  The in-house tools write here.")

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
