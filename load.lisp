;;; load.lisp -- load Chaturanga in-house, outside the Prompt Lab.
;;;
;;; chaturanga.lisp is ONE deployable model file, exactly what the lab's editor
;;; holds: no header and no in-package line (the lab supplies both at a Deploy).
;;; Here it is compiled in a package of its own and published at /chaturanga:
;;;
;;;   (load "/projects/gw/chaturanga/load.lisp")
;;;
;;; in a Gendl room that has the prompt-lab system loaded (the model's page
;;; object is a prompt-lab:web-app).  Reload after every edit of the file.

(in-package :gdl-user)

(unless (find-package :chaturanga)
  (eval '(gwl:define-package :chaturanga)))

(let* ((here (directory-namestring (or *load-truename* "/projects/gw/chaturanga/")))
       (source (merge-pathnames "chaturanga.lisp" here))
       (*package* (find-package :chaturanga)))
  (load (compile-file source :output-file "/tmp/chaturanga-in-house.fasl")))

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
