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
;;; prompt-lab:web-app).  Load again after every edit; cl-lite recompiles what changed.
;;; The single file the Prompt Lab deploys is built from the same files by
;;; build/handover.lisp.

(in-package :gdl-user)

(let ((here (directory-namestring (or *load-truename* "/projects/gw/chaturanga/"))))
  (gdl:cl-lite here))

(gwl:publish-gwl-app "/chaturanga" (intern "APP" :chaturanga))

;; The skies, in-house: the app's cs-sky-url falls back to this folder when it is not
;; compiled in a lab session or deployment (where the lab's files door serves them).  The
;; folder is also what a deploy sends: pl-deploy --files /projects/tmp-shots/chess-lab/sky-atlas
;; (one <set>-sky.jpg a set: a deployment carries at most 10 files and 8 MB)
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
                              :destination "/projects/tmp-shots/chess-lab/sky-atlas-25/")
