;;; load.lisp -- load Chaturanga in-house, outside the Prompt Lab.
;;;
;;; The code is the cl-lite codebase in source/ (file-ordering.sexp gives the order; the
;;; .asd beside this file is generated from the .sexp files).  Here it is compiled and
;;; loaded with cl-lite, which leaves the systems under it alone (an ASDF load of
;;; :chaturanga would also check :prompt-lab, and reloading the lab in a running room
;;; resets its settings), and published at /chaturanga:
;;;
;;;   (load "/projects/gw/chaturanga/load.lisp")
;;;
;;; in a Gendl room that has the prompt-lab system loaded (the app is a
;;; prompt-lab:web-app), with a sky-textures checkout beside this one (the skies' sets
;;; and files; SKY_TEXTURES_DIR names another place).  Load again after every edit; cl-lite recompiles what changed.
;;; The single file the Prompt Lab deploys is built from the same files by
;;; build/handover.lisp.

(in-package :gdl-user)

;; The sky-textures library first (a checkout beside this one; SKY_TEXTURES_DIR names another),
;; with its skies/ directory set, since cl-lite does not register it with ASDF.
(let* ((here (directory-namestring (or *load-truename* "/projects/gw/chaturanga/")))
       (skies (truename (uiop:ensure-directory-pathname
                         (or (uiop:getenv "SKY_TEXTURES_DIR")
                             (merge-pathnames "../sky-textures/" (uiop:ensure-directory-pathname here)))))))
  (gdl:cl-lite skies)
  (setf (symbol-value (find-symbol "*SKY-DIRECTORY*" :sky-textures)) (merge-pathnames "skies/" skies))
  (gdl:cl-lite here))

(gwl:publish-gwl-app "/chaturanga" (intern "APP" :chaturanga))

;; The 3D board's files, in-house: the app's cs-sky-url falls back to /chaturanga-files/ when it
;; is not compiled in a lab session or deployment, and that prefix serves assets/ beside this
;; file (the textures, the pieces' meshes and atlases, the print solids); the Games Room build
;; serves the same folder there.
;; the server keeps an exact entry for each file it has served from a directory, which outlives a
;; change of folder (public-25: the old sky-atlas-24 pieces-fine.json went on being served after
;; the move to sky-atlas-25): drop those first, so every file comes from the folder named below
(let ((exact (ignore-errors (net.aserve::locator-info (first (net.aserve::wserver-locators net.aserve:*wserver*))))))
  (when (hash-table-p exact)
    (let ((stale nil))
      (maphash (lambda (k v) (declare (ignore v))
                 (when (and (stringp k) (eql 0 (search "/chaturanga-files/" k))) (push k stale)))
               exact)
      (dolist (k stale) (remhash k exact)))))
(net.aserve:publish-directory :prefix "/chaturanga-files/"
                              :destination (namestring
                                            (merge-pathnames "assets/"
                                                             (make-pathname :name nil :type nil :version nil
                                                                            :defaults (or *load-truename* "/projects/gw/chaturanga/")))))
;; the skies and their thumbnails from the sky-textures library, as exact entries ahead of the folder
(uiop:symbol-call :sky-textures :publish-skies "/chaturanga-files/")
