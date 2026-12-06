;;; piece-files.lisp -- in-house: write the 3D pieces' mesh files (public-18).
;;;
;;; The page's script builds every 3D piece from two JSON files, the fine and the coarse
;;; meshes of the six Staunton kinds, which cs-piece-json (in chaturanga.lisp) writes.  They
;;; travel with the skies and textures: the lab's files door serves them at a deployment,
;;; /chaturanga-files/ in-house.  After load.lisp, and after any change to a piece's patches,
;;; tolerances or colors:
;;;
;;;   (load "/projects/gw/chaturanga/piece-files.lisp")
;;;   (chaturanga::cs-write-piece-files)
;;;
;;; then commit what changed in assets/, which the Games Room build serves at /chaturanga-files/.
;;; Not part of the system: it writes to the checkout.

(in-package :chaturanga)

(defvar *cs-assets-dir*
  (merge-pathnames "assets/" (make-pathname :name nil :type nil :version nil
                                             :defaults (or *load-truename* *default-pathname-defaults*)))
  "The repository's assets/ folder: the 3D board's textures, the pieces' meshes and texture
atlases and the print solids, the files the page fetches.  The in-house tools write here.")

(defun cs-write-piece-files (&optional (dir *cs-assets-dir*))
  "Write (cs-piece-json DETAIL) to each of *cs-piece-files* under DIR; a list of (name characters)."
  (loop for (detail . name) in *cs-piece-files*
        collect (let ((text (cs-piece-json detail)))
                  (with-open-file (o (merge-pathnames name dir) :direction :output
                                     :if-exists :supersede :external-format :utf-8)
                    (write-string text o))
                  (list name (length text)))))

(defun cs-check-piece-files (&optional (dir *cs-assets-dir*))
  "T when each of *cs-piece-files* under DIR is what cs-piece-json writes now; else the names
that differ or are missing (a build must not carry meshes older than its pieces)."
  (let ((bad (loop for (detail . name) in *cs-piece-files*
                   for path = (merge-pathnames name dir)
                   unless (and (probe-file path)
                               (string= (cs-piece-json detail)
                                        (with-open-file (i path :external-format :utf-8)
                                          (let ((s (make-string (file-length i))))
                                            (subseq s 0 (read-sequence s i))))))
                     collect name)))
    (or (null bad) bad)))
