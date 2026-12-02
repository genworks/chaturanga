;;; build/handover.lisp -- make the single deployable file from the codebase.
;;;
;;; The Prompt Lab deploys ONE model file with no header and no in-package form (the lab
;;; supplies both).  The codebase keeps that file's text in source/, one file per concern;
;;; this joins them back: the files named in source/file-ordering.sexp, in that order,
;;; package.lisp left out (the lab makes the package), each taken from the line after its
;;; (in-package :chaturanga) form, so the comment block above that form stays home.
;;; Nothing else changes: the deployed file is byte for byte the source's own text, after
;;; one comment line naming the commit it was built from when one is given.
;;;
;;; Portable Common Lisp with no dependencies, so it runs in any image:
;;;
;;;   ccl -n -b -l build/handover.lisp \
;;;       -e '(chaturanga-build:write-handover "/tmp/chaturanga.lisp" :commit "<sha>")' -e '(quit)'
;;;
;;; or, loaded in a running Lisp, (chaturanga-build:handover-text :commit "<sha>") gives the text.
;;; A build product, never committed: CI makes it for each deploy, and so does a person handing
;;; a file to the Prompt Lab by hand.

(defpackage :chaturanga-build
  (:use :cl)
  (:export #:handover-text #:write-handover #:*root*))

(in-package :chaturanga-build)

(defparameter *root*
  (let ((here (or *load-truename* *default-pathname-defaults*)))
    (make-pathname :name nil :type nil :version nil
                   :directory (butlast (pathname-directory here))
                   :defaults here))
  "The codebase's directory: the parent of build/.")

(defparameter *left-out* '("package")
  "Files of the ordering that are not part of the deployed file.")

(defparameter *package-line* "(in-package :chaturanga)")

(defun file-text (path)
  (with-open-file (in path :external-format :utf-8)
    (let* ((s (make-string (file-length in)))
           (n (read-sequence s in)))
      (subseq s 0 n))))

(defun ordering (&optional (root *root*))
  (with-open-file (in (merge-pathnames "source/file-ordering.sexp" root))
    (read in)))

(defun body (name text)
  "TEXT from the line after its in-package line; an error when it has none, or another."
  (let ((at (search (format nil "~a~%" *package-line*) text)))
    (unless (and at (or (zerop at) (char= (char text (1- at)) #\Newline)))
      (error "~a.lisp has no line ~s." name *package-line*))
    (let ((rest (subseq text (+ at (length *package-line*) 1))))
      (when (search "(in-package" rest)
        (error "~a.lisp has a second in-package form." name))
      rest)))

(defun handover-text (&key (root *root*) commit)
  "The deployable file's text: the ordering's files, each from the line after its in-package
line.  With COMMIT (a git commit's name), one comment line naming it comes first, so the
deployed source page shows which commit is live; without, the text is the files' alone."
  (with-output-to-string (o)
    (when commit
      (format o ";; Built from genworks/chaturanga at commit ~a by build/handover.lisp.~%" commit))
    (dolist (name (ordering root))
      (unless (member name *left-out* :test #'string=)
        (write-string (body name (file-text (merge-pathnames (format nil "source/~a.lisp" name) root))) o)))))

(defun write-handover (path &key (root *root*) commit)
  "Write the deployable file to PATH (see handover-text); return PATH and its length in characters."
  (let ((text (handover-text :root root :commit commit)))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    (values path (length text))))
