;;; package.lisp -- the CHATURANGA package, made as the Prompt Lab makes a session's
;;; (gwl:define-package).  Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  Not part of the
;;; deployable single file: at a Deploy the lab supplies the package (build/handover.lisp).
;;; It uses SKY-TEXTURES, whose sets.lisp the handover joins ahead of these files, so nothing
;;; here names that package and the joined file needs none.

(in-package :gdl-user)

(gwl:define-package :chaturanga (:use :sky-textures))
