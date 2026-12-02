;;; position.lisp -- a position as a tree of Gendl objects (its legal moves and successors), and the game.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

;;; ---------------- squares and positions ----------------

(define-object chess-square ()
  :input-slots (cpos sqi)
  :computed-slots
  ((occupant (svref (the-object (the cpos) placement) (the sqi)))
   (sq-name (cs-sq-name (the sqi))))
  :objects
  ((piece :type (cs-piece-class (the occupant))
          :sequence (:size (if (the occupant) 1 0))
          :cpos (the cpos)
          :pcolor (if (the occupant) (cs-color (the occupant)) :white)
          :sqi (the sqi))))

(define-object chess-position ()
  :input-slots
  ((placement (cs-start-placement))
   (side :white)
   (castling (list :wk :wq :bk :bq))
   (ep nil)
   (via-move nil))
  :computed-slots
  ((foe-side (cs-other (the side)))
   (attacks-white (the (compute-attacks :white)))
   (attacks-black (the (compute-attacks :black)))
   (pseudo-moves (loop for p in (the (pieces-of (the side)))
                       append (the-object p pseudo-moves)))
   ;; legality from the position's own slots: king square, checkers, pins, attacked squares
   (king-square (cs-find-king (the placement) (the side)))
   (checkers (let ((k (the king-square)))
               (when k
                 (loop for p in (the (pieces-of (the foe-side)))
                       when (member k (the-object p attack-squares))
                         collect (the-object p sqi)))))
   (in-check? (and (the checkers) t))
   (check-mask (let ((cs (the checkers)))
                 (when (= 1 (length cs))
                   (cs-between-mask (the placement) (the king-square) (first cs)))))
   (pins (cs-pins (the placement) (the king-square) (the side)))
   (xray-forbidden (let ((out nil))
                     (dolist (c (the checkers) out)
                       (when (member (cs-kind-char (svref (the placement) c)) '(#\B #\R #\Q))
                         (let ((b (cs-behind (the king-square) c)))
                           (when b (push b out)))))))
   (legal-moves
    (let ((k (the king-square)) (n (length (the checkers))) (mask (the check-mask))
          (pins (the pins)) (forb (the xray-forbidden)) (foe (the foe-side)))
      (loop for m in (the pseudo-moves)
            for from = (first m)
            for dst = (second m)
            for kind = (third m)
            when (cond ((eql from k)
                        (or (member kind '(:castle-k :castle-q))
                            (and (not (the (attacked? dst foe))) (not (member dst forb)))))
                       ((eq kind :ep)
                        (not (cs-attacked-p (cs-apply (the placement) m) k foe)))
                       ((> n 1) nil)
                       (t (and (or (zerop n) (member dst mask))
                               (let ((pin (assoc from pins)))
                                 (or (null pin) (member dst (cdr pin)))))))
              collect m)))
   (successors (loop for m in (the legal-moves)
                     collect (make-object 'chess-position
                                          :placement (cs-apply (the placement) m)
                                          :side (the foe-side)
                                          :castling (cs-next-castling (the castling) m)
                                          :ep (cs-next-ep (the placement) m)
                                          :via-move m)))
   (ordered-successors
    (let ((pl (the placement)))
      (stable-sort (copy-list (the successors)) #'>
                   :key (lambda (s) (cs-move-order pl (the-object s via-move))))))
   (static-eval (cs-evaluate (the placement) (the side)))
   (status (cond ((the legal-moves) :playing)
                 ((the in-check?) :checkmate)
                 (t :stalemate))))
  :functions
  ((pieces-of (color)
     (loop for i below 64
           for p = (svref (the placement) i)
           when (and p (eq (cs-color p) color))
             collect (the (squares i) (piece 0))))
   (compute-attacks (color)
     (let ((v (make-array 64 :element-type 'bit :initial-element 0)))
       (dolist (p (the (pieces-of color)) v)
         (dolist (s (the-object p attack-squares)) (setf (sbit v s) 1)))))
   (attacked? (sq color)
     (= 1 (sbit (if (eq color :white) (the attacks-white) (the attacks-black)) sq)))
   (easy-move ()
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
                                 (float internal-time-units-per-second)))))))
  :objects
  ((squares :type 'chess-square :sequence (:size 64) :cpos self :sqi (the-child index))))

;;; ---------------- the game ----------------

(define-object chess-game ()
  :computed-slots
  ((moves nil :settable)
   (current-position
    (let ((p (the opening-position)))
      (dolist (m (the moves) p)
        (setf p (or (find m (the-object p successors)
                          :key (lambda (s) (the-object s via-move)) :test #'equal)
                    (error "Illegal move ~a" m))))))
   (move-texts (mapcar #'cs-move-text (the moves))))
  :objects
  ((opening-position :type 'chess-position)))
