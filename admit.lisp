;;; admit.lisp -- the Prompt Lab's own admission checks, run in-house on a handover file
;;; before it goes to a Deploy.  The lab's write-model (demos prompt-lab/source/tools.lisp)
;;; refuses a source before compiling it when:
;;;   - it has an in-package form (in-package-line?), or
;;;   - for a web app, it defines a name its session package does not own
;;;     (foreign-definitions, kinds.lisp): the first element of a defining form's name
;;;     when that is a list, so (define-lens (x3d my-type) ...) counts as defining x3d.
;;; public-11 was refused at Deploy for the second (2026-11-27); the in-house load never
;;; ran either check.  The lab's fix (demos 69e8052) reads a lens by its TYPE and lets a
;;; defmethod on an existing generic function stand when it specializes on a class of the
;;; source's own; that is the default rule here (:lens-by-type), and :rule :lens-by-format
;;; gives the old.  This mirrors both, reading the file in a fresh package made the way
;;; the lab makes a session's (gwl:define-package), and a list of what it finds.
;;;
;;;   (load "/projects/gw/chaturanga/admit.lisp")
;;;   (chaturanga-admit:check "/projects/tmp-shots/chess-lab/chaturanga-public-12.lisp")
;;;   => (:admitted t)  or  (:admitted nil :in-package-line t :foreign (("x3d" "define-lens" "GEOM-BASE")))
;;;
;;; Keep *defining-forms* in step with kinds.lisp's.

(in-package :cl-user)

(defpackage :chaturanga-admit (:use :cl) (:export #:check))

(in-package :chaturanga-admit)

(defparameter *defining-forms*
  '("defun" "defmacro" "defgeneric" "defmethod" "defvar" "defparameter" "defconstant"
    "defstruct" "defclass" "deftype" "define-object" "define-object-amendment"
    "define-format" "define-lens" "define-condition" "define-compiler-macro" "defsetf")
  "As the lab's kinds.lisp *defining-forms*.")

(defun fresh-package ()
  "A new package made as the lab makes a session's, named apart from any in use."
  (let ((name (format nil "CHATURANGA-ADMIT-~d" (get-universal-time))))
    (eval `(gwl:define-package ,(intern name :keyword)))
    (find-package name)))

(defun in-package-line? (source)
  "True when SOURCE has an in-package form at the start of a line (the lab's test is
textual too)."
  (with-input-from-string (in source)
    (loop for line = (read-line in nil) while line
          thereis (let ((l (string-left-trim " 	" line)))
                    (and (> (length l) 11) (string-equal "(in-package" l :end2 11))))))

(defun method-on-own-class? (form package)
  "As the lab's (69e8052): the defmethod FORM specializes a required parameter on a class
whose name is PACKAGE's own."
  (let ((lambda-list (find-if #'listp (cddr form))))
    (loop for param in lambda-list
          until (member param lambda-list-keywords)
          thereis (and (consp param) (symbolp (second param)) (not (keywordp (second param)))
                       (eq (symbol-package (second param)) package)))))

(defun foreign-definitions (package source &optional (rule :lens-by-type))
  "As the lab's foreign-definitions: (name operator home-package) for each name SOURCE
defines that PACKAGE does not own, under RULE (:lens-by-type, the lab's since demos
69e8052, or :lens-by-format, before it)."
  (let ((*package* package) (*read-eval* nil) (found nil) (new? (eq rule :lens-by-type)))
    (with-input-from-string (in source)
      (loop for form = (read in nil in)
            until (eq form in)
            do (when (and (consp form) (symbolp (first form)) (consp (rest form))
                          (member (symbol-name (first form)) *defining-forms* :test #'string-equal))
                 (let* ((op (symbol-name (first form)))
                        (name (second form))
                        (symbol (cond ((and new? (string-equal op "define-lens") (consp name) (consp (rest name)))
                                       (second name))
                                      ((symbolp name) name)
                                      ((and (consp name) (eq (first name) 'setf) (symbolp (second name)))
                                       (second name))
                                      ((and (consp name) (symbolp (first name))) (first name)))))
                   (when (and symbol (not (keywordp symbol))
                              (not (eq (symbol-package symbol) *package*))
                              (not (and new? (string-equal op "defmethod")
                                        (let ((fname (if (consp name) name symbol)))
                                          (and (fboundp fname)
                                               (typep (fdefinition fname) 'generic-function)))
                                        (method-on-own-class? form *package*))))
                     (pushnew (list (format nil "~(~a~)" symbol) (format nil "~(~a~)" (first form))
                                    (package-name (symbol-package symbol)))
                              found :test #'equal))))))
    (nreverse found)))

(defun substituted-copy (file substitutions)
  "A temporary copy of FILE with each (OLD . NEW) of SUBSTITUTIONS made, for an image that
lacks a package the file names; its pathname."
  (let ((text (uiop:read-file-string file))
        (copy (format nil "/tmp/admit-copy-~d.lisp" (get-universal-time))))
    (loop for (old . new) in substitutions
          do (loop for at = (search old text) while at
                   do (setq text (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))
    (with-open-file (out copy :direction :output :if-exists :supersede) (write-string text out))
    copy))

(defun compile-cold (file &key substitutions)
  "Compile FILE as the lab does before loading it: alone, in a fresh package, in a
compilation unit of its own, nothing loaded.  The warnings it gives, as strings.  The
in-house load.lisp compiles and loads inside one unit, where CCL reports an undefined
function only if it is still undefined when the unit ends, so it showed none of the four
undefined-function warnings the lab's compile of public-11 gave (2026-11-27).  A warm
image hides them too, once an earlier load has defined the function: run it where the
file was never loaded.  The parity check is cold-ccl.lisp, in a throwaway container of
genworks/gendl:devo-ccl (the image the lab's VM is built from: CCL).  Narad's engine room
(SBCL) is a quicker second opinion; both Lisps warn.  Neither image has prompt-lab, so pass
SUBSTITUTIONS '((\"prompt-lab:web-app\" . \"base-ajax-sheet\")),
and a copy is compiled."
  (let* ((package (fresh-package))
         (source (if substitutions (substituted-copy file substitutions) file))
         (fasl (format nil "/tmp/~a.fasl" (package-name package)))
         (warnings nil))
    (unwind-protect
         (handler-bind ((warning (lambda (w)
                                   (push (substitute #\space #\newline (princ-to-string w)) warnings)
                                   (muffle-warning w))))
           (let ((*package* package)
                 (*error-output* (make-broadcast-stream))
                 (*standard-output* (make-broadcast-stream)))
             (with-compilation-unit (:override t)
               (compile-file source :output-file fasl))))
      (ignore-errors (delete-file fasl))
      (when substitutions (ignore-errors (delete-file source)))
      (delete-package package))
    (remove-duplicates (nreverse warnings) :test #'string= :from-end t)))

(defun check (file &key (rule :lens-by-type) (compile t) substitutions)
  "The lab's two refusals for FILE, a web app's handover, under RULE, and with COMPILE the
warnings of a cold compile: (:admitted t :warnings (...)) when neither refusal applies."
  (let* ((source (if substitutions
                     (let ((copy (substituted-copy file substitutions)))
                       (prog1 (uiop:read-file-string copy) (delete-file copy)))
                     (uiop:read-file-string file)))
         (package (fresh-package))
         (in-package (in-package-line? source))
         (foreign (unwind-protect (foreign-definitions package source rule)
                    (delete-package package)))
         (warnings (when compile (compile-cold file :substitutions substitutions))))
    (if (or in-package foreign)
        (list :admitted nil :in-package-line in-package :foreign foreign :warnings warnings)
        (list :admitted t :warnings warnings))))
