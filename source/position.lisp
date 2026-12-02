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

(define-object chess-position (chess-engine-mixin)
  :input-slots
  ((placement (cs-start-placement))
   (side :white)
   (castling (list :wk :wq :bk :bq))
   (ep nil)
   (halfmove-clock 0)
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
                                          :halfmove-clock (cs-next-halfmove (the placement) m (the halfmove-clock))
                                          :via-move m)))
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
     (= 1 (sbit (if (eq color :white) (the attacks-white) (the attacks-black)) sq))))
  :objects
  ((squares :type 'chess-square :sequence (:size 64) :cpos self :sqi (the-child index))))

(defun cs-pos-key (p)
  (list (coerce (the-object p placement) 'list) (the-object p side)
        (sort (copy-list (the-object p castling)) #'string< :key #'symbol-name)
        (the-object p ep)))

;;; ---------------- the game ----------------

(define-object chess-game ()
  :computed-slots
  ((moves nil :settable)
   (positions
    (let* ((p (the opening-position))
           (hist (list p)))
      (dolist (m (the moves) (nreverse hist))
        (setf p (or (find m (the-object p successors)
                          :key (lambda (s) (the-object s via-move)) :test #'equal)
                    (error "Illegal move ~a" m)))
        (push p hist))))
   (current-position (car (last (the positions))))
   (repetition-count
    (let ((key (cs-pos-key (the current-position))))
      (count key (the positions) :key #'cs-pos-key :test #'equal)))
   (move-texts (mapcar #'cs-move-text (the moves))))
  :objects
  ((opening-position :type 'chess-position)))
