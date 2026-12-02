;;; engine.lisp -- the computer player: the evaluation, move ordering, and the search.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)


;;; ---------------- helpers for legality and the engine ----------------

(defvar *cs-nodes* 0)
(defvar *cs-deadline* nil)
(defparameter *cs-mate* 100000)

(defun cs-piece-value (c)
  (case c (#\P 100) (#\N 320) (#\B 330) (#\R 500) (#\Q 900) (t 0)))

(defun cs-pst (kind sq white?)
  (let* ((f (cs-file sq)) (r0 (cs-rank sq)) (r (if white? r0 (- 7 r0)))
         (dist (max (abs (- (* 2 f) 7)) (abs (- (* 2 r0) 7)))))
    (case kind
      (#\P (+ (* 7 r) (cond ((member f '(3 4)) 10) ((member f '(2 5)) 4) (t 0))))
      (#\N (* 6 (- 7 dist)))
      (#\B (* 3 (- 7 dist)))
      (#\R (if (= r 6) 12 0))
      (#\Q (- 7 dist))
      (#\K (+ (* -3 (- 7 dist)) (if (and (= r 0) (or (<= f 2) (>= f 6))) 20 0)))
      (t 0))))

(defun cs-evaluate (pl side)
  (let ((s 0))
    (dotimes (i 64)
      (let ((p (svref pl i)))
        (when p
          (let ((v (+ (cs-piece-value (cs-kind-char p))
                      (cs-pst (cs-kind-char p) i (eq (cs-color p) :white)))))
            (if (eq (cs-color p) :white) (incf s v) (decf s v))))))
    (if (eq side :white) s (- s))))

(defun cs-move-order (pl m)
  (let* ((victim (if (eq (third m) :ep) :wp (svref pl (second m))))
         (att (svref pl (first m))))
    (+ (if victim (+ 10000 (* 10 (cs-piece-value (cs-kind-char victim)))
                     (- (floor (cs-piece-value (cs-kind-char att)) 100)))
           0)
       (if (eq (third m) :promo) 9000 0))))
