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
