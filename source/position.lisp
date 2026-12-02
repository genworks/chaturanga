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

(defun cs-utc-date (&optional (ut (get-universal-time)))
  (multiple-value-bind (s m h d mo y) (decode-universal-time ut 0)
    (declare (ignore s m h))
    (format nil "~4,'0d.~2,'0d.~2,'0d" y mo d)))

(defun cs-san (p m np)
  "Standard algebraic notation of move M made from position P, leading to NP."
  (let* ((pl (the-object p placement)) (from (first m)) (to (second m)) (kind (third m))
         (piece (svref pl from)) (k (cs-kind-char piece))
         (capture (or (svref pl to) (eq kind :ep)))
         (promo (case kind
                  ((:promo :promo-q) "=Q")
                  (:promo-r "=R")
                  (:promo-b "=B")
                  (:promo-n "=N")
                  (t "")))
         (suffix (cond ((eq (the-object np status) :checkmate) "#")
                       ((the-object np in-check?) "+")
                       (t ""))))
    (cond ((eq kind :castle-k) (format nil "O-O~a" suffix))
          ((eq kind :castle-q) (format nil "O-O-O~a" suffix))
          ((char= k #\P)
           (format nil "~a~a~a~a"
                   (if capture (format nil "~ax" (code-char (+ 97 (cs-file from)))) "")
                   (cs-sq-name to) promo suffix))
          (t (let* ((others (loop for o in (the-object p legal-moves)
                                  when (and (= (second o) to) (/= (first o) from)
                                            (eq (svref pl (first o)) piece))
                                    collect (first o)))
                    (dis (cond ((null others) "")
                               ((notany (lambda (o) (= (cs-file o) (cs-file from))) others)
                                (string (code-char (+ 97 (cs-file from)))))
                               ((notany (lambda (o) (= (cs-rank o) (cs-rank from))) others)
                                (format nil "~d" (1+ (cs-rank from))))
                               (t (cs-sq-name from)))))
               (format nil "~a~a~a~a~a" k dis (if capture "x" "") (cs-sq-name to) suffix))))))

(defun cs-pgn-text (game-no white black result reason san plies
                    &key (event "Computer vs computer") (site "?") (date (cs-utc-date)))
  (let ((words nil))
    (loop for s in san for i from 0
          do (when (evenp i) (push (format nil "~d." (1+ (floor i 2))) words))
             (push s words))
    (push result words)
    (let ((lines nil) (line ""))
      (dolist (w (nreverse words))
        (cond ((zerop (length line)) (setf line w))
              ((> (+ (length line) 1 (length w)) 78) (push line lines) (setf line w))
              (t (setf line (concatenate 'string line " " w)))))
      (push line lines)
      (format nil "[Event \"~a\"]~%[Site \"~a\"]~%[Date \"~a\"]~%[Round \"~a\"]~%[White \"~a\"]~%[Black \"~a\"]~%[Result \"~a\"]~%[Termination \"~a\"]~%[PlyCount \"~d\"]~%~%~{~a~^~%~}"
              event site date game-no white black result reason plies (nreverse lines)))))

(defun cs-material-points (p)
  (case (cs-kind-char p) (#\Q 9) (#\R 5) (#\B 3) (#\N 3) (#\P 1) (t 0)))

(defun cs-capture-order (p)
  (case (cs-kind-char p) (#\Q 0) (#\R 1) (#\B 2) (#\N 3) (#\P 4) (t 5)))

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
   (move-texts (mapcar #'cs-move-text (the moves)))
   (san-texts
    (loop for p in (the positions)
          for np in (rest (the positions))
          for m in (the moves)
          collect (cs-san p m np)))
   (captured-info
    (let ((by-white nil) (by-black nil))
      (loop for p in (the positions)
            for m in (the moves)
            do (let* ((pl (the-object p placement))
                      (cap (cond ((eq (third m) :ep)
                                  (if (eq (the-object p side) :white) :bp :wp))
                                 (t (svref pl (second m))))))
                 (when cap
                   (if (eq (cs-color cap) :black)
                       (push cap by-white)
                       (push cap by-black)))))
      (let ((pl (the-object (the current-position) placement))
            (diff 0))
        (dotimes (i 64)
          (let ((p (svref pl i)))
            (when p
              (if (eq (cs-color p) :white)
                  (incf diff (cs-material-points p))
                  (decf diff (cs-material-points p))))))
        (list :by-white (stable-sort (nreverse by-white) #'< :key #'cs-capture-order)
              :by-black (stable-sort (nreverse by-black) #'< :key #'cs-capture-order)
              :diff diff)))))
  :objects
  ((opening-position :type 'chess-position)))
