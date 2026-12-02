;;; engine.lisp -- the computer player: the evaluation, move ordering, and the search.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)


;;; ---------------- the evaluation ----------------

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

;;; ---------------- the search ----------------

;;; Mixed into chess-position (position.lisp): every node of the search is a position object,
;;; its successors ordered captures first.  The computer's strengths: easy looks one ply ahead
;;; and picks at random among the moves within half a pawn of the best; medium and hard are
;;; negamax with alpha-beta by iterative deepening, to depth 2 and 3, within a time cap.
(define-object chess-engine-mixin ()
  :computed-slots
  ((ordered-successors
    (let ((pl (the placement)))
      (stable-sort (copy-list (the successors)) #'>
                   :key (lambda (s) (cs-move-order pl (the-object s via-move))))))
   (static-eval (cs-evaluate (the placement) (the side))))
  :functions
  ((easy-move ()
     ;; one ply; random among the moves within half a pawn of the best
     (let* ((t0 (get-internal-real-time))
            (scored (loop for s in (the ordered-successors)
                          collect (cons (the-object s via-move)
                                        (if (null (the-object s legal-moves))
                                            (if (the-object s in-check?) *cs-mate* 0)
                                            (- (the-object s static-eval))))))
            (best (reduce #'max scored :key #'cdr :initial-value -1000000))
            (pool (remove-if (lambda (c) (< (cdr c) (- best 50))) scored))
            (pick (nth (random (length pool)) pool)))
       (list :move-text (cs-move-text (car pick)) :move (car pick) :score (cdr pick) :depth 1
             :nodes (1+ (length scored))
             :seconds (/ (- (get-internal-real-time) t0)
                         (float internal-time-units-per-second)))))
   (engine-move (strength) (the (engine-move-capped strength 2)))
   (engine-move-capped (strength seconds)
     (ecase strength
       (:easy (the (easy-move)))
       (:medium (the (best-move 2 seconds)))
       (:hard (the (best-move 3 (min seconds 2))))))
   (negamax (depth ply alpha beta)
     (incf *cs-nodes*)
     (when (and *cs-deadline* (zerop (mod *cs-nodes* 64))
                (> (get-internal-real-time) *cs-deadline*))
       (throw :cs-timeout nil))
     (if (zerop depth)
         (the static-eval)
         (let ((succ (the ordered-successors)))
           (if (null succ)
               (if (the in-check?) (- ply *cs-mate*) 0)
               (let ((best -1000000))
                 (dolist (s succ best)
                   (let ((v (- (the-object s (negamax (1- depth) (1+ ply) (- beta) (- alpha))))))
                     (when (> v best) (setf best v))
                     (when (> v alpha) (setf alpha v))
                     (when (>= alpha beta) (return best)))))))))
   (best-move (max-depth seconds)
     (let* ((t0 (get-internal-real-time))
            (*cs-nodes* 0)
            (deadline (+ t0 (round (* seconds internal-time-units-per-second))))
            (succ (the ordered-successors))
            (result nil))
       (when succ
         (loop for d from 1 to max-depth
               do (let ((r (catch :cs-timeout
                             (let* ((*cs-deadline* (if (= d 1) nil deadline))
                                    (prev (getf result :move))
                                    (order (if prev
                                               (let ((f (find prev succ :key (lambda (s) (the-object s via-move))
                                                                        :test #'equal)))
                                                 (cons f (remove f succ)))
                                               succ))
                                    (alpha -1000000) (best nil) (bestv -1000000))
                               (dolist (s order)
                                 (let ((v (- (the-object s (negamax (1- d) 1 -1000000 (- alpha))))))
                                   (when (> v bestv) (setf bestv v best s))
                                   (when (> v alpha) (setf alpha v))))
                               (list :move (the-object best via-move) :score bestv :depth d)))))
                    (if r (setf result r) (return))
                    (when (> (abs (getf result :score)) (- *cs-mate* 1000)) (return)))))
       (append (list :move-text (and result (cs-move-text (getf result :move))))
               result
               (list :nodes *cs-nodes*
                     :seconds (/ (- (get-internal-real-time) t0)
                                 (float internal-time-units-per-second))))))))
