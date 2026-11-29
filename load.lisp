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
(net.aserve:publish-directory :prefix "/chaturanga-files/"
                              :destination "/projects/tmp-shots/chess-lab/sky-atlas-24/")
