;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; ci/cold-load.lisp -- load Chaturanga on a COLD Gendl image, then smoke it.
;;;;
;;;; Run inside genworks/gendl:devo-ccl, an image that has never seen this
;;;; repository (the image the Prompt Lab's VM is built from).  In order:
;;;;
;;;;   1. the web server, then Quicklisp, then the Prompt Lab (the page object is a
;;;;      prompt-lab:web-app) from a demos checkout and Monocle beside it, their
;;;;      warnings muffled (not this repository's to fix);
;;;;   2. the chaturanga system through ASDF, from the generated chaturanga.asd: ANY
;;;;      warning or error fails the job (a file that sorts ahead of package.lisp, a
;;;;      form that needs one from a later file, a dependency nobody declared);
;;;;   3. the app published at /chaturanga and its page fetched from the image's own
;;;;      server: a whole page, the board's script and the 3D script in it;
;;;;   4. (retired: the Prompt Lab handover file is no longer made here);
;;;;   5. with CHATURANGA_TESTS set, the tests (tests.lisp, chaturanga-tests:run-all):
;;;;      any test that fails, or none run, fails the job.  The pipeline sets it, so
;;;;      its cold-load job is the gate.
;;;;
;;;; With CREATE_ASD set, step 2 first runs (gdl:cl-lite DIR :create-asd-file? t), which
;;;; (re)writes chaturanga.asd from the .sexp files (the only way the .asd is ever made),
;;;; then loads through ASDF as before.
;;;;
;;;; Locally:
;;;;   docker run --rm -v <checkouts>:/src:ro --entrypoint bash genworks/gendl:devo-ccl -c \
;;;;     'cp -r /src/chaturanga /src/sky-textures /src/demos /src/monocle /tmp/ &&
;;;;      cd /opt/gendl && CHATURANGA_DIR=/tmp/chaturanga SKY_TEXTURES_DIR=/tmp/sky-textures \
;;;;      DEMOS_DIR=/tmp/demos MONOCLE_DIR=/tmp/monocle \
;;;;      ./gdl/program/gdl-ccl -n -b --load /tmp/chaturanga/ci/cold-load.lisp'

(in-package :gdl-user)

(gendl:start-gendl!)
(load-quicklisp)

(defun env-dir (name &optional fallback)
  (let ((dir (or (uiop:getenv name) (and fallback (uiop:getenv fallback)))))
    (and dir (plusp (length dir)) (uiop:ensure-directory-pathname dir))))

(defparameter *chaturanga-dir*
  (or (env-dir "CHATURANGA_DIR" "CI_PROJECT_DIR")
      (error "Set CHATURANGA_DIR or CI_PROJECT_DIR to the chaturanga checkout.")))
(defparameter *demos-dir* (or (env-dir "DEMOS_DIR") (error "Set DEMOS_DIR to a demos checkout.")))
(defparameter *monocle-dir* (env-dir "MONOCLE_DIR"))
(defparameter *sky-textures-dir*
  (or (env-dir "SKY_TEXTURES_DIR") (error "Set SKY_TEXTURES_DIR to a sky-textures checkout.")))

(defvar *failures* nil "((what problem ...) ...), newest first.")

(defun step! (what thunk)
  "Run THUNK, which returns true or signals; any error, or nil, is a failure of WHAT."
  (let ((start (get-internal-real-time)) (problem nil))
    (handler-case (unless (funcall thunk) (setq problem "check failed"))
      (error (e) (setq problem (format nil "~a: ~a" (type-of e) e))))
    (format t "~&~a ~a (~,1f s)~%" (if problem "FAIL" "ok  ") what
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))
    (when problem
      (format t "      ~a~%" problem)
      (push (list what problem) *failures*))
    (null problem)))

(format t "~&Cold load of Chaturanga from ~a~%Image: ~a ~a, Gendl ~a~%"
        *chaturanga-dir* (lisp-implementation-type) (lisp-implementation-version) *gendl-version*)

(dolist (dir (remove nil (list *chaturanga-dir* *sky-textures-dir* *demos-dir* *monocle-dir*)))
  (pushnew (namestring dir) ql:*local-project-directories* :test #'equalp))
(ql:register-local-projects)

;;; 1. The Prompt Lab and what it needs, their warnings muffled; their errors still fail.
(step! "the Prompt Lab"
       (lambda ()
         (let ((*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning #'muffle-warning))
             (asdf:load-system :prompt-lab)))
         t))

;;; 2. Chaturanga: every warning is a failure.
(step! (if (uiop:getenv "CREATE_ASD") "chaturanga.asd written by cl-lite, then chaturanga by ASDF" "chaturanga, by ASDF")
       (lambda ()
         (let ((warnings nil) (*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning (lambda (w)
                                     (push (format nil "~a: ~a" (type-of w) w) warnings)
                                     (muffle-warning w))))
             (when (uiop:getenv "CREATE_ASD")
               (gdl:cl-lite *chaturanga-dir* :create-asd-file? t)
               (asdf:clear-system :chaturanga))
             (asdf:load-system :chaturanga :force '(:chaturanga)))
           (when warnings
             (error "~d warning~:p:~{~%        ~a~}" (length warnings) (reverse warnings)))
           (find-class (uiop:find-symbol* "APP" :chaturanga)))))

;;; 2b. The skies: every file sky-textures names is in its checkout.
(step! "the skies' files"
       (lambda ()
         (let ((missing (remove-if (lambda (f) (probe-file (uiop:symbol-call :sky-textures :sky-file-path f)))
                                   (uiop:symbol-call :sky-textures :sky-file-names))))
           (when missing (error "missing: ~{~a~^, ~}" missing))
           t)))

;;; 2c. The 3D board's files: every file the page names is in assets/, and the pieces'
;;; meshes and print solids there are what this commit's pieces make (piece-files.lisp,
;;; print-files.lisp): a commit that changes a piece carries its files made again.
(step! "the 3D board's files"
       (lambda ()
         (let* ((assets (merge-pathnames "assets/" *chaturanga-dir*))
                (sym (lambda (n) (symbol-value (uiop:find-symbol* n :chaturanga))))
                (names (append (funcall sym "*CS-BOARD-FILES*") (funcall sym "*CS-PIECE-TEX-FILES*")
                               (mapcar #'cdr (funcall sym "*CS-PIECE-FILES*"))
                               (list (funcall sym "*CS-PRINT-FILE*") "chess-3d.jpg")))
                (missing (remove-if (lambda (f) (probe-file (merge-pathnames f assets))) names)))
           (when missing (error "missing from assets/: ~{~a~^, ~}" missing))
           (load (merge-pathnames "piece-files.lisp" *chaturanga-dir*))
           (let ((r (uiop:symbol-call :chaturanga :cs-check-piece-files assets)))
             (unless (eq r t) (error "the pieces' meshes are not this commit's: ~s" r)))
           (load (merge-pathnames "print-files.lisp" *chaturanga-dir*))
           (unless (uiop:symbol-call :chaturanga :cs-check-print-file assets)
             (error "the print solids are not this commit's"))
           (format t "~&      ~d files, the meshes and the print solids current~%" (length names))
           t)))

;;; 3. The page, from this image's own server.
(defun http-port ()
  (or (and (boundp 'gwl:*http-port*) (integerp gwl:*http-port*) gwl:*http-port*)
      (socket:local-port (net.aserve:wserver-socket gwl::*http-server*))))

(step! "the page at /chaturanga"
       (lambda ()
         (gwl:publish-gwl-app "/chaturanga" (uiop:find-symbol* "APP" :chaturanga))
         (multiple-value-bind (body status)
             (net.aserve.client:do-http-request (format nil "http://127.0.0.1:~a/chaturanga" (http-port))
               :redirect 5 :timeout 180)
           (unless (eql status 200) (error "/chaturanga answered ~a" status))
           (dolist (mark '("</html>" "chess-board" "chess3d"))
             (unless (search mark body :test #'char-equal)
               (error "the page (~a characters) has no ~s" (length body) mark)))
           t)))

;;; 4. The Prompt Lab handover file (build/handover.lisp, admit.lisp) is no longer
;;; made here: nothing deploys it since Chess moved to the Games Room.  It can
;;; still be made and checked by hand.

;;; 5. The tests, when asked for (the pipeline asks; a quick local cold load need not).
(when (uiop:getenv "CHATURANGA_TESTS")
  (step! "the tests (tests.lisp)"
         (lambda ()
           (load (merge-pathnames "tests.lisp" *chaturanga-dir*))
           (let* ((r (uiop:symbol-call :chaturanga-tests :run-all))
                  (failed (getf r :failed)) (total (getf r :total)))
             (format t "~&      ~d of ~d passed~%" (getf r :passed) total)
             (when (or (not (eql failed 0)) (not (and (integerp total) (plusp total))))
               (error "~a of ~a failed:~{~%        ~s~}" failed total (getf r :failures)))
             t))))

(format t "~&~:[Every step passed.~;~:*~d step~:p failed.~]~%" (and *failures* (length *failures*)))
(finish-output)
(uiop:quit (if *failures* 1 0))
