;;; cold-ccl.lisp -- admit.lisp's checks in a throwaway container of genworks/gendl:devo-ccl,
;;; the image the hangar's rootfs (make-rootfs) builds the lab's VM from: CCL, fresh, never
;;; loaded chess.  It has Batten and GWL but no prompt-lab, so prompt-lab:web-app is read as
;;; base-ajax-sheet in a temporary copy (two known stand-in warnings: param-field and
;;; view-control).  The files to check are in the environment, space-separated, as FILES.
;;;
;;;   docker run --rm -v /home/dcooper8/projects:/projects:ro \
;;;     -e FILES="/projects/tmp-shots/chess-lab/chaturanga-public-11.lisp ..." \
;;;     --entrypoint /opt/gendl/gdl/program/gdl-ccl genworks/gendl:devo-ccl \
;;;     -l /projects/gw/chaturanga/cold-ccl.lisp

(load "/projects/gw/chaturanga/admit.lisp")

(let ((files (uiop:split-string (or (uiop:getenv "FILES") "") :separator " ")))
  (format t "~&~%COLD CHECK in ~a ~a~%" (lisp-implementation-type) (lisp-implementation-version))
  (dolist (f (remove "" files :test #'string=))
    (format t "~&~a~%  ~s~%" f
            (funcall (find-symbol "CHECK" :chaturanga-admit) f
                     :substitutions '(("prompt-lab:web-app" . "base-ajax-sheet"))))))
(finish-output)
(ccl:quit 0)
