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
;;; then deploy with the folder (pl-deploy --files /projects/tmp-shots/chess-lab/sky-atlas-25 from
;;; public-25; sky-atlas-24 for 24, sky-atlas-21 for 21 to 23, sky-atlas-19 for 19 to 20, sky-atlas before them).
;;; Not part of the deployed file: it writes to the host's disk.

(in-package :chaturanga)

(defun cs-write-piece-files (&optional (dir "/projects/tmp-shots/chess-lab/sky-atlas-25/"))
  "Write (cs-piece-json DETAIL) to each of *cs-piece-files* under DIR; a list of (name characters)."
  (loop for (detail . name) in *cs-piece-files*
        collect (let ((text (cs-piece-json detail)))
                  (with-open-file (o (merge-pathnames name dir) :direction :output
                                     :if-exists :supersede :external-format :utf-8)
                    (write-string text o))
                  (list name (length text)))))

(defun cs-check-piece-files (&optional (dir "/projects/tmp-shots/chess-lab/sky-atlas-25/"))
  "T when each of *cs-piece-files* under DIR is what cs-piece-json writes now; else the names
that differ or are missing (a deploy must not carry meshes older than its file)."
  (let ((bad (loop for (detail . name) in *cs-piece-files*
                   for path = (merge-pathnames name dir)
                   unless (and (probe-file path)
                               (string= (cs-piece-json detail)
                                        (with-open-file (i path :external-format :utf-8)
                                          (let ((s (make-string (file-length i))))
                                            (subseq s 0 (read-sequence s i))))))
                     collect name)))
    (or (null bad) bad)))
