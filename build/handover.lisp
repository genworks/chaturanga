;;; build/handover.lisp -- make the single deployable file from the codebase.
;;;
;;; The Prompt Lab deploys ONE model file with no header and no in-package form (the lab
;;; supplies both).  The codebase keeps that file's text in source/, one file per concern;
;;; this joins them back: the files named in source/file-ordering.sexp, in that order,
;;; package.lisp left out (the lab makes the package), each taken from the line after its
;;; (in-package :chaturanga) form, so the comment block above that form stays home.
;;;
;;; The libraries chaturanga uses come first, each the same way: its own file-ordering.sexp,
;;; its own in-package line, and only the files the deployed app needs (*libraries*).  The lab
;;; puts the whole file in one package, so the libraries' names and chaturanga's meet there
;;; as they do in-house, where chaturanga's package uses each library's.
;;;
;;; Nothing else changes: the deployed file is byte for byte the sources' own text, after one
;;; comment line naming the commit it was built from when one is given, and one for each
;;; library whose commit is given.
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
  (:export #:handover-text #:write-handover #:*root* #:*libraries* #:library-root))

(in-package :chaturanga-build)

(defparameter *root*
  (let ((here (or *load-truename* *default-pathname-defaults*)))
    (make-pathname :name nil :type nil :version nil
                   :directory (butlast (pathname-directory here))
                   :defaults here))
  "The codebase's directory: the parent of build/.")

(defparameter *left-out* '("package")
  "Files of chaturanga's ordering that are not part of the deployed file.")

(defparameter *libraries*
  '(("sky-textures" "SKY_TEXTURES_DIR" ("package" "files")))
  "The libraries joined ahead of chaturanga's files, in order.  Each: its name (also its
package's and its checkout directory's), the environment variable that names its checkout
when it is not beside chaturanga's, and the files of its ordering left out of the deployed
file (its package, and what only an in-house load uses).")

(defun file-text (path)
  (with-open-file (in path :external-format :utf-8)
    (let* ((s (make-string (file-length in)))
           (n (read-sequence s in)))
      (subseq s 0 n))))

(defun ordering (root)
  (with-open-file (in (merge-pathnames "source/file-ordering.sexp" root))
    (read in)))

(defun body (package name text)
  "TEXT from the line after its in-package line for PACKAGE; an error when it has none, or another."
  (let* ((line (format nil "(in-package :~a)" package))
         (at (search (format nil "~a~%" line) text)))
    (unless (and at (or (zerop at) (char= (char text (1- at)) #\Newline)))
      (error "~a.lisp has no line ~s." name line))
    (let ((rest (subseq text (+ at (length line) 1))))
      (when (search "(in-package" rest)
        (error "~a.lisp has a second in-package form." name))
      rest)))

(defun library-root (name &key (root *root*))
  "The checkout of library NAME: its environment variable's directory when set, else the
directory NAME beside ROOT."
  (let* ((lib (or (assoc name *libraries* :test #'string=) (error "No library ~s." name)))
         (env (let ((v (uiop-free-getenv (second lib)))) (and v (plusp (length v)) v))))
    (if env
        (pathname (if (char= (char env (1- (length env))) #\/) env (concatenate 'string env "/")))
        (make-pathname :directory (append (butlast (pathname-directory root)) (list name))
                       :name nil :type nil :defaults root))))

(defun uiop-free-getenv (name)
  "The environment variable NAME, or nil: UIOP's getenv when UIOP is loaded, else the
implementation's own."
  (let ((f (and (find-package :uiop) (find-symbol "GETENV" :uiop))))
    (cond (f (funcall f name))
          (t #+ccl (ccl:getenv name) #+sbcl (sb-ext:posix-getenv name) #-(or ccl sbcl) nil))))

(defun codebase-text (package root left-out out)
  (dolist (name (ordering root))
    (unless (member name left-out :test #'string=)
      (write-string (body package name (file-text (merge-pathnames (format nil "source/~a.lisp" name) root))) out))))

(defun handover-text (&key (root *root*) commit library-commits)
  "The deployable file's text: each library's files (*libraries*), then chaturanga's ordering's
files, each from the line after its in-package line.  With COMMIT (a git commit's name), one
comment line naming it comes first, so the deployed source page shows which commit is live,
and a line for each library in LIBRARY-COMMITS ((name . commit) ...); without, the text is
the files' alone."
  (with-output-to-string (o)
    (when commit
      (format o ";; Built from genworks/chaturanga at commit ~a by build/handover.lisp.~%" commit))
    (loop for (name . c) in library-commits
          do (format o ";; With genworks/~a at commit ~a.~%" name c))
    (dolist (lib *libraries*)
      (codebase-text (first lib) (library-root (first lib) :root root) (third lib) o))
    (codebase-text "chaturanga" root *left-out* o)))

(defun write-handover (path &key (root *root*) commit library-commits)
  "Write the deployable file to PATH (see handover-text); return PATH and its length in characters."
  (let ((text (handover-text :root root :commit commit :library-commits library-commits)))
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    (values path (length text))))
