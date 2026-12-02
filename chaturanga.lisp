;; Edited directly in-house from public-8 (sha256 9147d5c8e369ee20559319ec6649fccde75c83c67c637cd7e758a657b0db0fea), outside the Prompt Lab, from 2026-11-27.
;; The 3D pieces are the final Staunton set from the Batten pieces session (44,856 triangles at :fine); see the note above batten-pieces' code.

;; Continued from prompt-lab session lucky-cog-81 (Copyright (C) 2026 the author of prompt-lab session lucky-cog-81).

;; Continued from prompt-lab session breezy-trestle-50 (Copyright (C) 2026 the author of prompt-lab session breezy-trestle-50).

;; Continued from prompt-lab session stalwart-lever-85 (Copyright (C) 2026 the author of prompt-lab session stalwart-lever-85).

;; Continued from prompt-lab session breezy-gimbal-18 (Copyright (C) 2026 the author of prompt-lab session breezy-gimbal-18).

;; Continued from prompt-lab session mighty-spindle-65 (Copyright (C) 2026 the author of prompt-lab session mighty-spindle-65).

;; Pasted by hand from the deployed chess source at chess.gen.works (sha256 a7fac46ed1eea3610b3f6816fd937cf1a6c1dc514fe8d429b97ca8d2f8b50fe2).

;; Continued from prompt-lab session stalwart-swivel-97 (Copyright (C) 2026 the author of prompt-lab session stalwart-swivel-97).

;; Continued from prompt-lab session brave-lever-94 (Copyright (C) 2026 the author of prompt-lab session brave-lever-94).

;;; Chaturanga: chess for two people in two browsers, written in Gendl. AGPL-3.0-or-later.

;; Continued from prompt-lab session chipper-mandrel-51 (Copyright (C) 2026 the author of prompt-lab session chipper-mandrel-51).

;; Continued from prompt-lab session brisk-keyway-15 (Copyright (C) 2026 the author of prompt-lab session brisk-keyway-15).

;; Continued from prompt-lab session perky-keyway-73 (Copyright (C) 2026 the author of prompt-lab session perky-keyway-73).

;; Continued from prompt-lab session jolly-spline-42 (Copyright (C) 2026 the author of prompt-lab session jolly-spline-42).

;; Continued from prompt-lab session steady-cam-58 (Copyright (C) 2026 the author of prompt-lab session steady-cam-58).

;;; Chess as a tree of Gendl objects.  Squares are 0..63, a1 = 0, h1 = 7, a8 = 56.
;;; A piece on the board is a keyword: :wp :wn :wb :wr :wq :wk :bp ... ; empty is nil.
;;; A move is (from to kind), kind one of :normal :promo :ep :castle-k :castle-q.

(defun cs-file (i) (mod i 8))
(defun cs-rank (i) (floor i 8))
(defun cs-sq-name (i) (format nil "~a~d" (code-char (+ 97 (cs-file i))) (1+ (cs-rank i))))
(defun cs-color (p) (if (char= (char (symbol-name p) 0) #\W) :white :black))
(defun cs-other (c) (if (eq c :white) :black :white))
(defun cs-kind-char (p) (char (symbol-name p) 1))

(defun cs-piece-class (p)
  (if (null p)
      'chess-pawn
      (ecase (cs-kind-char p)
        (#\P 'chess-pawn) (#\N 'chess-knight) (#\B 'chess-bishop)
        (#\R 'chess-rook) (#\Q 'chess-queen) (#\K 'chess-king))))

(defun cs-start-placement ()
  (let ((v (make-array 64 :initial-element nil))
        (back '(:r :n :b :q :k :b :n :r)))
    (dotimes (f 8)
      (setf (svref v f) (intern (format nil "W~a" (nth f back)) :keyword)
            (svref v (+ 8 f)) :wp
            (svref v (+ 48 f)) :bp
            (svref v (+ 56 f)) (intern (format nil "B~a" (nth f back)) :keyword)))
    v))

(defun cs-find-king (placement color)
  (position (if (eq color :white) :wk :bk) placement))

(defun cs-apply (placement move)
  (destructuring-bind (from to kind) move
    (let* ((v (copy-seq placement)) (p (svref v from)) (w (eq (cs-color p) :white)))
      (setf (svref v from) nil)
      (setf (svref v to) (if (eq kind :promo) (if w :wq :bq) p))
      (case kind
        (:ep (setf (svref v (+ (* 8 (cs-rank from)) (cs-file to))) nil))
        (:castle-k (setf (svref v (+ from 1)) (svref v (+ from 3)) (svref v (+ from 3)) nil))
        (:castle-q (setf (svref v (- from 1)) (svref v (- from 4)) (svref v (- from 4)) nil)))
      v)))

(defun cs-next-castling (castling move)
  (let ((rights castling))
    (dolist (s (list (first move) (second move)) rights)
      (setf rights
            (set-difference rights
                            (case s (4 '(:wk :wq)) (60 '(:bk :bq)) (0 '(:wq)) (7 '(:wk))
                              (56 '(:bq)) (63 '(:bk)) (t nil)))))))

(defun cs-next-ep (placement move)
  (let ((p (svref placement (first move))))
    (when (and (member p '(:wp :bp)) (= 2 (abs (- (cs-rank (second move)) (cs-rank (first move))))))
      (/ (+ (first move) (second move)) 2))))

(defun cs-move-text (m)
  (format nil "~a-~a~a" (cs-sq-name (first m)) (cs-sq-name (second m))
          (if (eq (third m) :promo) "=Q" "")))


;;; ---------------- helpers for legality and the engine ----------------

(defvar *cs-nodes* 0)
(defvar *cs-deadline* nil)
(defparameter *cs-mate* 100000)
(defparameter *cs-dirs* '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))
(defparameter *cs-knight-offsets* '((1 2) (2 1) (2 -1) (1 -2) (-1 -2) (-2 -1) (-2 1) (-1 2)))

(defun cs-slides-p (p d)
  (let ((k (cs-kind-char p)))
    (if (and (/= (first d) 0) (/= (second d) 0))
        (member k '(#\B #\Q))
        (member k '(#\R #\Q)))))

;; Plain test over a placement vector: is SQ attacked by color BY?  Used only for en passant.
(defun cs-attacked-p (v sq by)
  (let ((f (cs-file sq)) (r (cs-rank sq)) (white (eq by :white)))
    (flet ((at (ff rr) (and (<= 0 ff 7) (<= 0 rr 7) (svref v (+ (* rr 8) ff)))))
      (or (let ((pr (if white (1- r) (1+ r))) (pk (if white :wp :bp)))
            (or (eq (at (1- f) pr) pk) (eq (at (1+ f) pr) pk)))
          (loop for o in *cs-knight-offsets*
                thereis (eq (at (+ f (first o)) (+ r (second o))) (if white :wn :bn)))
          (loop for o in *cs-dirs*
                thereis (eq (at (+ f (first o)) (+ r (second o))) (if white :wk :bk)))
          (loop for d in *cs-dirs*
                thereis (let ((ff (+ f (first d))) (rr (+ r (second d))))
                          (loop while (and (<= 0 ff 7) (<= 0 rr 7))
                                do (let ((p (svref v (+ (* rr 8) ff))))
                                     (when p
                                       (return (and (eq (cs-color p) by) (cs-slides-p p d)))))
                                   (incf ff (first d)) (incf rr (second d)))))))))

(defun cs-pins (pl k side)
  "Alist (pinned-square . ray-squares) for SIDE's pieces pinned against its king on K."
  (let ((out nil))
    (when k
      (dolist (d *cs-dirs* out)
        (let ((f (+ (cs-file k) (first d))) (r (+ (cs-rank k) (second d)))
              (cand nil) (ray nil))
          (loop while (and (<= 0 f 7) (<= 0 r 7))
                do (let* ((i (+ (* r 8) f)) (p (svref pl i)))
                     (push i ray)
                     (when p
                       (cond ((null cand)
                              (if (eq (cs-color p) side) (setf cand i) (return)))
                             (t (when (and (not (eq (cs-color p) side)) (cs-slides-p p d))
                                  (push (cons cand (reverse ray)) out))
                                (return)))))
                   (incf f (first d)) (incf r (second d))))))))

(defun cs-between-mask (pl k c)
  (let ((p (svref pl c)))
    (if (member (cs-kind-char p) '(#\B #\R #\Q))
        (let ((df (signum (- (cs-file c) (cs-file k))))
              (dr (signum (- (cs-rank c) (cs-rank k))))
              (out nil))
          (loop for f = (+ (cs-file k) df) then (+ f df)
                for r = (+ (cs-rank k) dr) then (+ r dr)
                do (push (+ (* r 8) f) out)
                until (= (+ (* r 8) f) c))
          out)
        (list c))))

(defun cs-behind (k c)
  (let ((f (+ (cs-file k) (signum (- (cs-file k) (cs-file c)))))
        (r (+ (cs-rank k) (signum (- (cs-rank k) (cs-rank c))))))
    (and (<= 0 f 7) (<= 0 r 7) (+ (* r 8) f))))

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


;;; ---------------- pieces ----------------

(define-object chess-piece-mixin ()
  :input-slots (cpos pcolor sqi)
  :computed-slots
  ((pfile (mod (the sqi) 8))
   (prank (floor (the sqi) 8))
   (foe (cs-other (the pcolor)))
   (placement (the-object (the cpos) placement))
   (step-moves (loop for dst in (the attack-squares)
                     for tp = (svref (the placement) dst)
                     unless (and tp (eq (cs-color tp) (the pcolor)))
                       collect (list (the sqi) dst :normal)))
   (pseudo-moves (the step-moves))))

(define-object chess-slider-mixin (chess-piece-mixin)
  :computed-slots
  ((attack-squares
    (let ((pl (the placement)) (out nil))
      (dolist (d (the directions) (nreverse out))
        (let ((f (+ (the pfile) (first d))) (r (+ (the prank) (second d))))
          (loop while (and (<= 0 f 7) (<= 0 r 7))
                do (let ((i (+ (* r 8) f)))
                     (push i out)
                     (when (svref pl i) (return)))
                   (incf f (first d)) (incf r (second d)))))))))

(define-object chess-leaper-mixin (chess-piece-mixin)
  :computed-slots
  ((attack-squares
    (loop for o in (the offsets)
          for f = (+ (the pfile) (first o))
          for r = (+ (the prank) (second o))
          when (and (<= 0 f 7) (<= 0 r 7)) collect (+ (* r 8) f)))))

(define-object chess-rook (chess-slider-mixin)
  :computed-slots ((directions '((1 0) (-1 0) (0 1) (0 -1)))))
(define-object chess-bishop (chess-slider-mixin)
  :computed-slots ((directions '((1 1) (1 -1) (-1 1) (-1 -1)))))
(define-object chess-queen (chess-slider-mixin)
  :computed-slots ((directions '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))))
(define-object chess-knight (chess-leaper-mixin)
  :computed-slots ((offsets '((1 2) (2 1) (2 -1) (1 -2) (-1 -2) (-2 -1) (-2 1) (-1 2)))))

(define-object chess-king (chess-leaper-mixin)
  :computed-slots
  ((offsets '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))
   (castle-moves
    (let* ((w (eq (the pcolor) :white)) (home (if w 4 60)) (pl (the placement))
           (cast (the-object (the cpos) castling)) (rook (if w :wr :br))
           (foe (the foe)) (cpos (the cpos)) (out nil))
      (when (and (= (the sqi) home) (not (the-object cpos (attacked? home foe))))
        (when (and (member (if w :wk :bk) cast)
                   (eq (svref pl (+ home 3)) rook)
                   (null (svref pl (+ home 1))) (null (svref pl (+ home 2)))
                   (not (the-object cpos (attacked? (+ home 1) foe)))
                   (not (the-object cpos (attacked? (+ home 2) foe))))
          (push (list home (+ home 2) :castle-k) out))
        (when (and (member (if w :wq :bq) cast)
                   (eq (svref pl (- home 4)) rook)
                   (null (svref pl (- home 1))) (null (svref pl (- home 2))) (null (svref pl (- home 3)))
                   (not (the-object cpos (attacked? (- home 1) foe)))
                   (not (the-object cpos (attacked? (- home 2) foe))))
          (push (list home (- home 2) :castle-q) out)))
      out))
   (pseudo-moves (append (the step-moves) (the castle-moves)))))

(define-object chess-pawn (chess-piece-mixin)
  :computed-slots
  ((dir (if (eq (the pcolor) :white) 1 -1))
   (attack-squares
    (loop for df in '(-1 1)
          for f = (+ (the pfile) df)
          for r = (+ (the prank) (the dir))
          when (and (<= 0 f 7) (<= 0 r 7)) collect (+ (* r 8) f)))
   (pseudo-moves
    (let* ((pl (the placement)) (from (the sqi)) (r1 (+ (the prank) (the dir)))
           (promo-rank (if (eq (the pcolor) :white) 7 0))
           (start-rank (if (eq (the pcolor) :white) 1 6))
           (ep (the-object (the cpos) ep))
           (one (+ (* r1 8) (the pfile)))
           (out nil))
      (when (null (svref pl one))
        (push (list from one (if (= r1 promo-rank) :promo :normal)) out)
        (let ((two (+ (* (+ r1 (the dir)) 8) (the pfile))))
          (when (and (= (the prank) start-rank) (null (svref pl two)))
            (push (list from two :normal) out))))
      (dolist (dst (the attack-squares))
        (let ((tp (svref pl dst)))
          (cond ((and tp (eq (cs-color tp) (the foe)))
                 (push (list from dst (if (= r1 promo-rank) :promo :normal)) out))
                ((and (null tp) ep (= dst ep))
                 (push (list from dst :ep) out)))))
      (nreverse out)))))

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

;;; ---------------- locks, threads, small helpers ----------------

(defvar *cs-lock*
  #+sbcl (sb-thread:make-mutex :name "chess")
  #+ccl (ccl:make-lock "chess")
  #-(or sbcl ccl) nil)

(defmacro cs-with-lock (&body body)
  #+sbcl `(sb-thread:with-recursive-lock (*cs-lock*) ,@body)
  #+ccl `(ccl:with-lock-grabbed (*cs-lock*) ,@body)
  #-(or sbcl ccl) `(progn ,@body))

(defun cs-spawn (fn)
  #+sbcl (sb-thread:make-thread fn :name "chess-engine")
  #+ccl (ccl:process-run-function "chess-engine" fn)
  #-(or sbcl ccl) (funcall fn))

(defun cs-esc (s)
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
               (t (write-char c o))))))

(defparameter *cs-strengths*
  '(("easy" . :easy) ("medium" . :medium) ("hard" . :hard)))

(defun cs-strength (x)
  "Visitor text is looked up as a string in a fixed alist; nothing is interned."
  (cond ((member x '(:easy :medium :hard)) x)
        ((stringp x) (or (cdr (assoc x *cs-strengths* :test #'string-equal)) :medium))
        (t :medium)))

;;; At most 3 computer searches at once, across all tables and the experiment.
(defparameter *cs-max-searches* 3)
(defvar *cs-active* 0)
(defvar *cs-waiting* nil)   ; thunks waiting for a search slot, oldest first

(defun cs-spawn-search (fn)
  (cs-spawn (lambda () (unwind-protect (funcall fn) (cs-search-done)))))

(defun cs-run-search (fn)
  "Run FN in a thread now (:started), or queue it (:queued) when 3 searches are running."
  (cs-with-lock
    (cond ((< *cs-active* *cs-max-searches*)
           (incf *cs-active*) (cs-spawn-search fn) :started)
          (t (setf *cs-waiting* (append *cs-waiting* (list fn))) :queued))))

(defun cs-search-done ()
  (cs-with-lock
    (decf *cs-active*)
    (let ((next (and (< *cs-active* *cs-max-searches*) (pop *cs-waiting*))))
      (when next (incf *cs-active*) (cs-spawn-search next)))))

(defun cs-exp-acquire ()
  "The experiment's own thread waits here for a search slot."
  (loop (when (cs-with-lock
                (when (and (< *cs-active* *cs-max-searches*) (null *cs-waiting*))
                  (incf *cs-active*) t))
          (return))
        (sleep 0.2)))

;;; ---------------- seats and the shared table ----------------

(defparameter *cs-away-seconds* 30)
(defparameter *cs-gone-seconds* 300)

(define-object chess-seat ()
  :input-slots (color)
  :computed-slots
  ((holder nil :settable)
   (computer-strength nil :settable)   ; nil for a person; :easy :medium :hard for the computer
   (last-seen 0 :settable))
  :functions
  ((seat-state ()
     ;; nil: free, the computer, or a holder seen lately.  :away after 30 s unseen, :gone after 5 minutes.
     (and (the holder) (not (the computer-strength))
          (let ((d (- (get-universal-time) (the last-seen))))
            (cond ((> d *cs-gone-seconds*) :gone)
                  ((> d *cs-away-seconds*) :away)
                  (t nil)))))))

(defun cs-valid-key? (k)
  (and (stringp k) (<= 8 (length k) 64) (not (string= k "computer"))
       (every #'alphanumericp k)))

(defun cs-random-table-name ()
  (let ((rs (make-random-state t)))
    (coerce (loop repeat 6 collect (code-char (+ 97 (random 26 rs)))) 'string)))

(define-object chess-table ()
  :input-slots (name)
  :computed-slots
  ((position-now (the game current-position))
   (turn (the-object (the position-now) side))
   (game-status (the-object (the position-now) status))
   (both-seated? (every (lambda (s) (the-object s holder)) (list-elements (the seats))))
   (waiting-for-opponent? (not (the both-seated?)))
   (generation 0 :settable)      ; bumped by New game, Undo, a leaving computer: discards a running search
   (busy nil :settable)          ; true while an engine thread runs for this table
   (queued nil :settable)        ; true while its search waits for a free slot
   (last-watched (get-universal-time) :settable)
   (moved-at nil :settable)   ; the last move, new game or undo (the Games list); nil before any
   (think-info nil :settable)    ; what the computer's last move cost
   (away-state nil :settable)    ; the seats' away states as the last sweep saw them
   (watchers nil :settable))     ; the pages watching this table (pushed to on every change)
  :functions
  ((computer-seat ()
     (find-if (lambda (s) (the-object s computer-strength)) (list-elements (the seats))))
   (computer-to-move? ()
     (let ((c (the (computer-seat))))
       (and c (the both-seated?)
            (eq (the-object c color) (the turn))
            (eq (the game-status) :playing))))
   (seat-computer-raw! (color strength)
     (cs-with-lock
       (let ((s (find color (list-elements (the seats)) :key (lambda (x) (the-object x color)))))
         (cond ((the-object s holder) :taken)
               (t (the-object s (set-slot! :holder "computer"))
                  (the-object s (set-slot! :computer-strength strength))
                  (the-object s (set-slot! :last-seen (get-universal-time)))
                  (the (maybe-think!))
                  :ok)))))
   (maybe-think! ()
     ;; one engine thread per table; it searches a private copy of the position
     (cs-with-lock
       (when (and (the (computer-to-move?)) (not (the busy)))
         (let* ((tbl self)
                (gen (the generation))
                (moves (the game moves))
                (pos (the position-now))
                (strength (the-object (the (computer-seat)) computer-strength))
                (copy (make-object 'chess-position
                                   :placement (copy-seq (the-object pos placement))
                                   :side (the-object pos side)
                                   :castling (copy-list (the-object pos castling))
                                   :ep (the-object pos ep))))
           (the (set-slot! :busy t))
           (the (set-slot! :queued
                           (eq :queued
                               (cs-run-search
                                (lambda ()
                                  (cs-with-lock (the-object tbl (set-slot! :queued nil)))
                                  (let ((res (if (/= gen (the-object tbl generation))
                                                 nil
                                                 (handler-case (the-object copy (engine-move strength))
                                                   (error (e) (list :error (princ-to-string e)))))))
                                    (the-object tbl (finish-think! gen moves res))))))))
           t))))
   (finish-think-raw! (gen moves res)
     (cs-with-lock
       (the (set-slot! :busy nil))
       (cond ((getf res :error)
              (let ((c (the (computer-seat))))
                (when c
                  (the-object c (set-slot! :holder nil))
                  (the-object c (set-slot! :computer-strength nil))))
              (the (set-slot! :think-info (list :error (getf res :error)))))
             ((and (= gen (the generation))
                   (equal moves (the game moves))
                   (the (computer-to-move?)))
              (let ((mv (find (getf res :move) (the-object (the position-now) legal-moves)
                              :test #'equal))
                    (strength (the-object (the (computer-seat)) computer-strength)))
                (when mv
                  (the game (set-slot! :moves (append moves (list mv))))
                  (the (set-slot! :moved-at (get-universal-time)))
                  (the (set-slot! :think-info
                                  (list :text (getf res :move-text) :seconds (getf res :seconds)
                                        :nodes (getf res :nodes) :score (getf res :score)
                                        :depth (getf res :depth) :strength strength)))))))
       (the (maybe-think!))))
   (tidy! ()
     ;; the computer stays only while a person holds the other seat
     (cs-with-lock
       (let* ((c (the (computer-seat)))
              (o (and c (find-if (lambda (x) (not (eq x c))) (list-elements (the seats))))))
         (when (and c (null (the-object o holder)))
           (the-object c (set-slot! :holder nil))
           (the-object c (set-slot! :computer-strength nil))
           (the (set-slot! :generation (1+ (the generation))))
           (the (set-slot! :think-info nil))))))
   (watch! (page)
     (cs-with-lock
       (the (set-slot! :last-watched (get-universal-time)))
       (unless (member page (the watchers))
         (the (set-slot! :watchers (cons page (the watchers))))))
     :ok)
   (unwatch! (page)
     (cs-with-lock (the (set-slot! :watchers (remove page (the watchers)))))
     :ok)
   (notify! ()
     ;; push: run each watching page's own copy step, then tell its stream.
     ;; A page whose call signals an error, or whose session has expired, is dropped; one
     ;; dead page never stops the rest.
     (dolist (pg (copy-list (the watchers)))
       (unless (and (not (ignore-errors (the-object pg (clear-now?))))
                    (ignore-errors (the-object pg (sync!)) (sheet-changed! pg) t))
         (cs-with-lock (the (set-slot! :watchers (remove pg (the watchers))))))))
   ;; every state change goes through a wrapper that notifies after the lock is released
   (take! (visitor color) (prog1 (the (take-raw! visitor color)) (the (notify!))))
   (leave! (visitor) (prog1 (the (leave-raw! visitor)) (the (notify!))))
   (play! (visitor from to)
     (let ((r (the (play-raw! visitor from to))))
       (when (eq r :ok) (the (notify!)))
       r))
   (new-game! () (prog1 (the (new-game-raw!)) (the (notify!))))
   (undo! () (prog1 (the (undo-raw!)) (the (notify!))))
   (seat-computer! (color strength)
     (prog1 (the (seat-computer-raw! color strength)) (the (notify!))))
   (finish-think! (gen moves res)
     (prog1 (the (finish-think-raw! gen moves res)) (the (notify!))))
   (sweep! ()
     (let ((before (the (snapshot))))
       (the (sweep-raw!))
       (let ((now (mapcar (lambda (s) (the-object s (seat-state))) (list-elements (the seats)))))
         (unless (and (equal now (the away-state)) (equal before (the (snapshot))))
           (the (set-slot! :away-state now))
           (the (notify!))))))
   (claim! (visitor) (prog1 (the (claim-raw! visitor)) (the (notify!))))
   (claim-raw! (visitor)
     ;; the other player frees a seat whose holder has been away 5 minutes
     (cs-with-lock
       (let* ((mine (the (seat-of visitor)))
              (other (and mine (find-if (lambda (s) (not (eq s mine))) (list-elements (the seats))))))
         (cond ((null mine) :not-seated)
               ((or (null (the-object other holder)) (the-object other computer-strength)) :nothing)
               ((not (eq (the-object other (seat-state)) :gone)) :too-soon)
               (t (the-object other (set-slot! :holder nil))
                  (the (tidy!))
                  :ok)))))
   (seat-of (visitor)
     (and visitor
          (find visitor (list-elements (the seats))
                :key (lambda (s) (the-object s holder)) :test #'equal)))
   (may-move? (visitor)
     (let ((s (the (seat-of visitor))))
       (and s (the both-seated?)
            (eq (the-object s color) (the turn))
            (eq (the game-status) :playing))))
   (leave-raw! (visitor)
     (cs-with-lock
       (dolist (s (list-elements (the seats)))
         (when (equal (the-object s holder) visitor)
           (the-object s (set-slot! :holder nil))))
       (the (tidy!))))
   (take-raw! (visitor color)
     ;; the check and the take under one lock (public-17): two visitors taking the same open
     ;; seat from the Games list at once, one is seated and the other told it is taken
     (cs-with-lock
       (let ((s (find color (list-elements (the seats)) :key (lambda (x) (the-object x color)))))
         (cond ((and (the-object s holder) (not (equal (the-object s holder) visitor))) :taken)
               (t (the (leave-raw! visitor))
                  (the-object s (set-slot! :holder visitor))
                  (the-object s (set-slot! :last-seen (get-universal-time)))
                  :ok)))))
   (touch! (visitor)
     (the (set-slot! :last-watched (get-universal-time)))
     (let ((s (the (seat-of visitor))))
       (when s (the-object s (set-slot! :last-seen (get-universal-time))))))
   (sweep-raw! ()
     ;; seats are no longer freed by time: only Leave seat or a claim frees one
     (the (tidy!)))
   (play-raw! (visitor from to)
     ;; the checks, the legal-move lookup and the append under one lock (public-22b): unlocked,
     ;; two moves sent at once (the same seat from two tabs), or a move beside Undo, New game or
     ;; the computer's reply, could each be checked against the old position and appended to
     ;; the new move list -- two moves for one side, and a list the game can no longer replay
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (cond ((null s) :watcher)
               ((not (the both-seated?)) :waiting)
               ((not (eq (the-object s color) (the turn))) :not-your-turn)
               ((not (eq (the game-status) :playing)) :game-over)
               (t (let ((mv (find-if (lambda (m) (and (= (first m) from) (= (second m) to)))
                                     (the-object (the position-now) legal-moves))))
                    (cond (mv (the game (set-slot! :moves (append (the game moves) (list mv))))
                              (the (set-slot! :moved-at (get-universal-time)))
                              (the (maybe-think!))
                              :ok)
                          (t :illegal))))))))
   (new-game-raw! ()
     (cs-with-lock
       (the (set-slot! :generation (1+ (the generation))))
       (the (set-slot! :think-info nil))
       (the game (set-slot! :moves nil))
       (the (set-slot! :moved-at (get-universal-time)))
       (the (maybe-think!))
       :ok))
   (undo-raw! ()
     ;; against the computer: its reply and the person's move go together
     (cs-with-lock
       (let* ((n (length (the game moves)))
              (c (the (computer-seat)))
              (drop (if (and c (eq (the-object c color) (cs-other (the turn)))) 2 1)))
         (the (set-slot! :generation (1+ (the generation))))
         (the (set-slot! :think-info nil))
         (the game (set-slot! :moves (butlast (the game moves) (min drop n))))
         (the (set-slot! :moved-at (get-universal-time)))
         (the (maybe-think!))
         :ok)))
   (snapshot ()
     (let ((ss (list-elements (the seats))))
       (list (the game moves)
             (mapcar (lambda (s) (the-object s holder)) ss)
             (mapcar (lambda (s) (the-object s (seat-state))) ss)
             (mapcar (lambda (s) (the-object s computer-strength)) ss)
             (the think-info)
             (the queued)
             (and (the (computer-to-move?)) t)))))
  :objects
  ((game :type 'chess-game)
   (seats :type 'chess-seat :sequence (:size 2)
          :color (if (zerop (the-child index)) :white :black))))

;;; The registry: one TABLE object per name, reachable from every visitor's page.
(defvar *cs-tables*
  (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t))

(defun cs-clean-name (n)
  (let ((s (string-downcase (string-trim " " (or n "")))))
    (if (zerop (length s)) "table-1" (subseq s 0 (min 40 (length s))))))

(defparameter *cs-max-tables* 500)
(defparameter *cs-max-names* 5000)
(defparameter *cs-idle-seconds* (* 24 3600))
(defvar *cs-last-prune* 0)

(defun cs-table-keep? (tbl now)
  "A table unwatched for 24 hours is kept only while a game is under way and a person
holding a seat was seen within that time."
  (or (< (- now (the-object tbl last-watched)) *cs-idle-seconds*)
      (ignore-errors
       (and (the-object tbl game moves)
            (eq (the-object tbl game-status) :playing)
            (some (lambda (s) (and (the-object s holder) (not (the-object s computer-strength))
                                   (< (- now (the-object s last-seen)) *cs-idle-seconds*)))
                  (list-elements (the-object tbl seats)))))))

(defun cs-prune-tables (&optional (room 0))
  "Call with the registry locked.  Drops idle tables, then the longest-unwatched
ones until there is room for ROOM more under the cap."
  (let ((now (get-universal-time)) (dead nil))
    (maphash (lambda (k v) (unless (cs-table-keep? v now) (push k dead))) *cs-tables*)
    (dolist (k dead) (remhash k *cs-tables*))
    (let ((excess (- (+ (hash-table-count *cs-tables*) room) *cs-max-tables*)))
      (when (plusp excess)
        (let ((all nil))
          (maphash (lambda (k v) (push (cons k (the-object v last-watched)) all)) *cs-tables*)
          (setf all (sort all #'< :key #'cdr))
          (loop repeat excess for e in all do (remhash (car e) *cs-tables*)))))
    (setf *cs-last-prune* now)))

(defun cs-find-table (name)
  (flet ((body ()
           (or (gethash name *cs-tables*)
               (progn
                 (cs-prune-tables 1)
                 (let ((tbl (make-object 'chess-table :name name)))
                   (the-object tbl (set-slot! :last-watched (get-universal-time)))
                   (setf (gethash name *cs-tables*) tbl))))))
    (when (> (- (get-universal-time) *cs-last-prune*) 60)
      (cs-with-lock
        #+sbcl (sb-ext:with-locked-hash-table (*cs-tables*) (cs-prune-tables 0))
        #-sbcl (cs-prune-tables 0)))
    #+sbcl (sb-ext:with-locked-hash-table (*cs-tables*) (body))
    #-sbcl (body)))

;;; ---------------- the computer-vs-computer experiment ----------------

(defvar *cs-experiment* nil)   ; the one experiment, kept beside the tables
(defvar *cs-exp-watchers* nil) ; pages showing the experiment

(defun cs-exp-watch! (page)
  (cs-with-lock (pushnew page *cs-exp-watchers*)))

(defun cs-notify-exp ()
  "Push: each watching page runs its own experiment copy step, then its stream is told."
  (dolist (pg (copy-list *cs-exp-watchers*))
    (unless (and (not (ignore-errors (the-object pg (clear-now?))))   ; an expired session's page goes too
                 (ignore-errors (the-object pg (sync-exp!)) (sheet-changed! pg) t))
      (cs-with-lock (setf *cs-exp-watchers* (remove pg *cs-exp-watchers*))))))

(defun cs-current-experiment () *cs-experiment*)
(defun cs-strength-name (s) (string-capitalize (symbol-name s)))
(defun cs-mean (xs) (if xs (/ (reduce #'+ xs) (length xs)) 0))
(defun cs-pts (x) (format nil "~,1f" x))

(defun cs-pos-key (p)
  (list (coerce (the-object p placement) 'list) (the-object p side)
        (sort (copy-list (the-object p castling)) #'string< :key #'symbol-name)
        (the-object p ep)))

(defun cs-insufficient-p (pl)
  (let ((pieces (loop for i below 64
                      for p = (svref pl i)
                      when (and p (not (member p '(:wk :bk)))) collect (cons p i))))
    (cond ((null pieces) t)
          ((and (null (cdr pieces)) (member (cs-kind-char (car (first pieces))) '(#\N #\B))) t)
          ((every (lambda (c) (char= (cs-kind-char (car c)) #\B)) pieces)
           (null (cdr (remove-duplicates
                       (mapcar (lambda (c) (mod (+ (cs-file (cdr c)) (cs-rank (cdr c))) 2)) pieces)))))
          (t nil))))

(defun cs-san (p m np)
  "Standard algebraic notation of move M made from position P, leading to NP."
  (let* ((pl (the-object p placement)) (from (first m)) (to (second m)) (kind (third m))
         (piece (svref pl from)) (k (cs-kind-char piece))
         (capture (or (svref pl to) (eq kind :ep)))
         (suffix (cond ((eq (the-object np status) :checkmate) "#")
                       ((the-object np in-check?) "+")
                       (t ""))))
    (cond ((eq kind :castle-k) (format nil "O-O~a" suffix))
          ((eq kind :castle-q) (format nil "O-O-O~a" suffix))
          ((char= k #\P)
           (format nil "~a~a~a~a"
                   (if capture (format nil "~ax" (code-char (+ 97 (cs-file from)))) "")
                   (cs-sq-name to) (if (eq kind :promo) "=Q" "") suffix))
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

(defun cs-pgn-text (game-no white black result reason san plies)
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
      (format nil "[Event \"Computer vs computer\"]~%[Site \"?\"]~%[Date \"????.??.??\"]~%[Round \"~d\"]~%[White \"~a\"]~%[Black \"~a\"]~%[Result \"~a\"]~%[Termination \"~a\"]~%[PlyCount \"~d\"]~%~%~{~a~^~%~}"
              game-no white black result reason plies (nreverse lines)))))

;; A finished game, as data.  Everything shown about it is computed from these inputs.
(define-object chess-record ()
  :input-slots (game-no a-white? strength-a strength-b result reason moves san white-times black-times)
  :computed-slots
  ((plies (length (the moves)))
   (move-count (ceiling (the plies) 2))
   (white-label (format nil "~a (~a)" (if (the a-white?) "A" "B")
                        (cs-strength-name (if (the a-white?) (the strength-a) (the strength-b)))))
   (black-label (format nil "~a (~a)" (if (the a-white?) "B" "A")
                        (cs-strength-name (if (the a-white?) (the strength-b) (the strength-a)))))
   (mean-white (cs-mean (the white-times)))
   (mean-black (cs-mean (the black-times)))
   (points-a (cond ((string= (the result) "*") nil)
                   ((string= (the result) "1/2-1/2") 1/2)
                   (t (if (eq (and (string= (the result) "1-0") t) (and (the a-white?) t)) 1 0))))
   (pgn (cs-pgn-text (the game-no) (the white-label) (the black-label) (the result)
                     (the reason) (the san) (the plies)))))

(define-object chess-experiment ()
  :input-slots ((strength-a :medium) (strength-b :medium) (games 4))
  :computed-slots
  ((state :idle :settable)       ; :idle :running :finished :stopped :error
   (stop? nil :settable)
   (records nil :settable)       ; the finished games, as chess-record objects
   (live nil :settable)          ; the game in progress, for the page's live board
   (error-text nil :settable)
   (finished-records (remove "*" (the records) :key (lambda (r) (the-object r result)) :test #'string=))
   (score-a (reduce #'+ (mapcar (lambda (r) (or (the-object r points-a) 0)) (the records))))
   (score-b (- (length (the finished-records)) (the score-a)))
   (pgn-all (format nil "~{~a~^~%~%~}" (mapcar (lambda (r) (the-object r pgn)) (the records))))
   (status-line
    (let ((live (the live)) (n (length (the records))))
      (case (the state)
        (:idle "Ready.")
        (:running
         (if live
             (format nil "Game ~d of ~d: A has ~a. ~a to move, ~d plies played~@[, last move ~a~]."
                     (getf live :game) (the games)
                     (if (equal (getf live :white) "A") "White" "Black")
                     (if (eq (getf live :side) :white) "White" "Black")
                     (getf live :plies) (getf live :last))
             "Starting..."))
        (:finished (format nil "Finished: ~d game~:p. Score A ~a, B ~a." n
                           (cs-pts (the score-a)) (cs-pts (the score-b))))
        (:stopped (format nil "Stopped after ~d game~:p. Score A ~a, B ~a." n
                          (cs-pts (the score-a)) (cs-pts (the score-b))))
        (t (format nil "The run stopped on an error: ~a" (the error-text)))))))
  :functions
  ((start! ()
     (the (set-slot! :state :running))
     (let ((e self))
       (cs-spawn (lambda () (the-object e (play-all!)))))
     :ok)
   (play-all! ()
     (unwind-protect
          (handler-case
              (progn
                (loop for g from 1 to (the games)
                      until (the stop?)
                      do (let ((rec (the (play-game! g))))
                           (cs-with-lock (the (set-slot! :records (append (the records) (list rec)))))
                           (cs-notify-exp)))
                (the (set-slot! :state (if (the stop?) :stopped :finished))))
            (error (e)
              (the (set-slot! :error-text (princ-to-string e)))
              (the (set-slot! :state :error))))
       (progn (when (eq (the state) :running) (the (set-slot! :state :stopped)))
              (cs-notify-exp))))
   (play-game! (game-no)
     ;; A is White in odd games, B in even games
     (let* ((a-white? (and (oddp game-no) t))
            (str-w (if a-white? (the strength-a) (the strength-b)))
            (str-b (if a-white? (the strength-b) (the strength-a)))
            (p (make-object 'chess-position))
            (seen (make-hash-table :test 'equal))
            (moves nil) (san nil) (tw nil) (tb nil) (result nil) (reason nil))
       (setf (gethash (cs-pos-key p) seen) 1)
       (the (set-slot! :live (list :game game-no :white (if a-white? "A" "B")
                                   :placement (the-object p placement) :side :white
                                   :plies 0 :last nil)))
       (cs-notify-exp)
       (loop
         (let ((st (the-object p status)))
           (cond ((eq st :checkmate)
                  (setf result (if (eq (the-object p side) :white) "0-1" "1-0") reason "checkmate"))
                 ((eq st :stalemate) (setf result "1/2-1/2" reason "stalemate"))
                 ((cs-insufficient-p (the-object p placement)) (setf result "1/2-1/2" reason "material"))
                 ((>= (gethash (cs-pos-key p) seen 0) 3) (setf result "1/2-1/2" reason "repetition"))
                 ((>= (length moves) 150) (setf result "1/2-1/2" reason "150 plies"))
                 ((the stop?) (setf result "*" reason "stopped"))))
         (when result (return))
         (let* ((side (the-object p side))
                (copy (make-object 'chess-position
                                   :placement (copy-seq (the-object p placement))
                                   :side side
                                   :castling (copy-list (the-object p castling))
                                   :ep (the-object p ep)))
                (res (progn (cs-exp-acquire)
                            (unwind-protect
                                 (the-object copy (engine-move-capped (if (eq side :white) str-w str-b) 2))
                              (cs-search-done))))
                (m (getf res :move))
                (np (find m (the-object p successors)
                          :key (lambda (s) (the-object s via-move)) :test #'equal)))
           (push (cs-san p m np) san)
           (if (eq side :white) (push (getf res :seconds) tw) (push (getf res :seconds) tb))
           (push m moves)
           (setf p np)
           (incf (gethash (cs-pos-key p) seen 0))
           (the (set-slot! :live (list :game game-no :white (if a-white? "A" "B")
                                       :placement (the-object p placement) :side (the-object p side)
                                       :plies (length moves) :last (cs-move-text m))))
           (cs-notify-exp)))
       (make-object 'chess-record
                    :game-no game-no :a-white? a-white?
                    :strength-a (the strength-a) :strength-b (the strength-b)
                    :result result :reason reason
                    :moves (reverse moves) :san (reverse san)
                    :white-times (reverse tw) :black-times (reverse tb))))))

(defparameter *cs-exp-max-games* 4)
(defparameter *cs-exp-gap-seconds* 600)
(defvar *cs-exp-last-start* nil)   ; universal time the last run began

(defun cs-clock (ut)
  (multiple-value-bind (s m h) (decode-universal-time ut 0)
    (format nil "~2,'0d:~2,'0d:~2,'0d UTC" h m s)))

(defun cs-exp-strength (x)
  "Experiments take Easy or Medium only."
  (if (eq (cs-strength x) :easy) :easy :medium))

(defun cs-start-experiment (a b n)
  "Returns :ok, :busy, or (:too-soon NEXT-UNIVERSAL-TIME)."
  (cs-with-lock
    (let ((now (get-universal-time)))
      (cond ((and *cs-experiment* (eq (the-object *cs-experiment* state) :running)) :busy)
            ((and *cs-exp-last-start* (< (- now *cs-exp-last-start*) *cs-exp-gap-seconds*))
             (list :too-soon (+ *cs-exp-last-start* *cs-exp-gap-seconds*)))
            (t (let ((e (make-object 'chess-experiment
                                     :strength-a (cs-exp-strength a) :strength-b (cs-exp-strength b)
                                     :games (max 1 (min *cs-exp-max-games* (if (integerp n) n 4))))))
                 (setf *cs-experiment* e *cs-exp-last-start* now)
                 (the-object e (start!))
                 (cs-notify-exp)
                 :ok))))))

;;; ---------------- the 3D park set (millimetres, life size) ----------------

;;; The pieces are the Batten pieces session's final Staunton set (2026-11-26):
;;; batten-pieces.lisp (sha256 226e46a4170f6ab601eb0fd69c0bd965111dcb8420735ff572cc14d9e24b2176)
;;; and staunton.lisp (sha256 d04de2bb920b83c55bf8fab12f9c63215ef2429e5d3ecee6279c8047002fa770),
;;; pasted below without their in-package lines.  44,856 triangles for 32 pieces at :fine.
;;; Changed in-house since: bp-tube's two unused bindings are gone, so the lab's cold
;;; compile is quiet (public-12); and from public-18 the server draws no piece at all.  The
;;; x3d lens (and its writers, *bp-x3d-cache*) is gone: cs-piece-json writes each kind's
;;; meshes as JSON, two files (pieces-fine.json, pieces-coarse.json) served by the lab's
;;; files door, and the page's script builds every piece from them.

;;; batten-pieces.lisp -- chess pieces as Batten NURBS surfaces, for Chaturanga.
;;;
;;; Standalone (it does not touch the chess app's model): two sets, a
;;; CHATURANGA set after the original pieces (raja, mantri, ratha, gaja,
;;; ashva, padati) and a refined STAUNTON set.  Units mm, Z up, a piece
;;; standing on z = 0 at its square's center, as chess-3d-piece in
;;; chaturanga-public-6.lisp; every size scales with SQUARE-SIZE (600 at
;;; park size).  Each piece is a few b-spline-surfaces on the Batten kernel
;;; (rational: a 9-point quadratic ring in v, a cubic in u), meshed by
;;; Batten's tessellator and written to X3D as ONE IndexedFaceSet per piece.
;;; White faces +y (toward Black), Black faces -y, as the app's FWD.

;;; ------------------------------------------------------------ vectors

(defun bp-v (x y z) (make-vector (to-double-float x) (to-double-float y) (to-double-float z)))
(defun bp+ (&rest vs) (reduce (lambda (a b) (bp-v (+ (get-x a) (get-x b)) (+ (get-y a) (get-y b)) (+ (get-z a) (get-z b)))) vs))
(defun bp- (a b) (bp-v (- (get-x a) (get-x b)) (- (get-y a) (get-y b)) (- (get-z a) (get-z b))))
(defun bp* (k a) (bp-v (* k (get-x a)) (* k (get-y a)) (* k (get-z a))))
(defun bp-cross (a b)
  (bp-v (- (* (get-y a) (get-z b)) (* (get-z a) (get-y b)))
        (- (* (get-z a) (get-x b)) (* (get-x a) (get-z b)))
        (- (* (get-x a) (get-y b)) (* (get-y a) (get-x b)))))
(defun bp-unit (a)
  (let ((l (sqrt (+ (expt (get-x a) 2) (expt (get-y a) 2) (expt (get-z a) 2)))))
    (if (zerop l) a (bp* (/ l) a))))

(defparameter *bp-x* (bp-v 1 0 0))
(defparameter *bp-y* (bp-v 0 1 0))
(defparameter *bp-z* (bp-v 0 0 1))

;;; ------------------------------------------------------------ sections

;;; A section is the 9-point rational quadratic ring (the exact ellipse when
;;; K is 1) as a list of (point . weight).  K above 1 raises the four corner
;;; weights, squaring the section toward a rounded rectangle.

(defparameter *bp-w* (/ (sqrt 2d0) 2))
(defparameter *bp-ring* '((1 0) (1 1 :c) (0 1) (-1 1 :c) (-1 0) (-1 -1 :c) (0 -1) (1 -1 :c) (1 0)))
(defparameter *bp-ring-knots* '(0 0 0 1/4 1/4 1/2 1/2 3/4 3/4 1 1 1))

(defun bp-section (c ax ay a b &optional (k 1))
  "The 9-point rational quadratic ring about C in the plane of AX, AY, half-axes A, B,
as a list of (point . weight).  K squares it toward a rounded rectangle by raising
the corner weights (sqrt 2)/2 * K^3: moving the corner points out instead would
break tangency where the four arcs meet."
  (let ((wc (* *bp-w* (expt k 3))))
    (mapcar (lambda (e)
              (destructuring-bind (dx dy &optional corner) e
                (cons (bp+ c (bp* (* a dx) ax) (bp* (* b dy) ay))
                      (if corner wc 1))))
            *bp-ring*)))

(defun bp-expand (pts)
  "Control-polygon entries (a b) or (a b n), the latter repeated N times (2 tightens a
corner, 3 makes it sharp)."
  (loop for p in pts append (make-list (or (third p) 1) :initial-element (list (first p) (second p)))))

(defun bp-rev (profile &key (origin (bp-v 0 0 0)) (ax *bp-x*) (ay *bp-y*) (az *bp-z*) (k 1) (squash 1))
  "Sections of a surface of revolution: PROFILE is a control polygon of (r z) about
the axis AZ through ORIGIN.  SQUASH scales the AY half-axis (an oval), K squares it."
  (mapcar (lambda (rz)
            (bp-section (bp+ origin (bp* (second rz) az)) ax ay (first rz) (* squash (first rz)) k))
          (bp-expand profile)))

(defun bp-tube (spine &key (lateral *bp-x*) (k 1) dir)
  "Sections of a lofted tube along SPINE, a control polygon of (x y z a b [k]) lying
in a plane normal to LATERAL; A is the half-width along LATERAL, B the half-depth
across the spine.  A section with A = B = 0 closes the end."
  (let* ((spine (bp-expand-spine spine))
         (cs (mapcar (lambda (s) (bp-v (first s) (second s) (third s))) spine))
         (n (length cs)))
    (loop for i below n for s in spine
          collect (let* ((tg (or dir (bp-spine-tangent cs i)))
                         (b (bp-unit (bp-cross lateral tg))))
                    (bp-section (nth i cs) lateral b (fourth s) (fifth s) (or (sixth s) k))))))

(defun bp-spine-tangent (cs i)
  "Unit tangent at center I of CS, from the nearest centers on each side that differ
from it (repeated points sharpen a tube's ends)."
  (let* ((c (nth i cs))
         (prev (or (find-if (lambda (p) (> (3d-distance p c) 1d-6)) (reverse (subseq cs 0 i))) c))
         (next (or (find-if (lambda (p) (> (3d-distance p c) 1d-6)) (subseq cs (1+ i))) c)))
    (bp-unit (bp- next prev))))

(defun bp-expand-spine (spine)
  (loop for s in spine append (if (and (> (length s) 6) (integerp (seventh s)))
                                  (make-list (seventh s) :initial-element (subseq s 0 6))
                                  (list s))))

(defun bp-circle-pts (rc zc radius from to n &key (bulge 1.0))
  "N+1 control points (r z) around the circle of RADIUS about (RC ZC), FROM to TO
degrees (0 = outward, 90 = up).  BULGE above 1 compensates the cubic's pull inward."
  (loop for i from 0 to n
        collect (let ((a (* pi (/ (+ from (* i (/ (- to from) n))) 180))))
                  (list (+ rc (* bulge radius (cos a))) (+ zc (* bulge radius (sin a)))))))

;;; ------------------------------------------------------------ interpolation

;;; A patch is a list of sections (the u control polygon) or (:interp . sections):
;;; then the surface passes THROUGH every section, a cubic in u at chord-length
;;; parameters with averaged knots (Piegl & Tiller 9.2.1).  Each ring position's
;;; weight is the same in every section, so each row interpolates on its own.

(defun bp-basis (i p u knots)
  "N_{i,p}(u) by Cox-de Boor, the last knot span closed."
  (let ((n (1- (- (length knots) p 1))))
    (if (zerop p)
        (if (or (and (<= (aref knots i) u) (< u (aref knots (1+ i))))
                (and (= u (aref knots (1+ n))) (= i n)))
            1d0 0d0)
        (let ((a (- (aref knots (+ i p)) (aref knots i)))
              (b (- (aref knots (+ i p 1)) (aref knots (1+ i)))))
          (+ (if (zerop a) 0d0 (* (/ (- u (aref knots i)) a) (bp-basis i (1- p) u knots)))
             (if (zerop b) 0d0 (* (/ (- (aref knots (+ i p 1)) u) b) (bp-basis (1+ i) (1- p) u knots))))))))

(defun bp-solve (m rhs)
  "Solve the square system M x = RHS (Gaussian elimination, partial pivots)."
  (let* ((n (length rhs)) (a (make-array (list n (1+ n)))))
    (dotimes (i n) (dotimes (j n) (setf (aref a i j) (aref m i j))) (setf (aref a i n) (nth i rhs)))
    (dotimes (c n)
      (let ((piv (loop with best = c for r from c below n
                       when (> (abs (aref a r c)) (abs (aref a best c))) do (setq best r)
                       finally (return best))))
        (dotimes (j (1+ n)) (rotatef (aref a c j) (aref a piv j)))
        (loop for r from 0 below n unless (= r c)
              do (let ((f (/ (aref a r c) (aref a c c))))
                   (dotimes (j (1+ n)) (decf (aref a r j) (* f (aref a c j))))))))
    (loop for i below n collect (/ (aref a i n) (aref a i i)))))

(defun bp-interp-sections (sections &optional (p 3))
  "(values control-sections u-knots): sections whose cubic passes through SECTIONS."
  (let* ((n (length sections))
         (p (min p (1- n)))
         (centers (mapcar (lambda (sec)
                            (bp* (/ 1d0 (length sec)) (apply #'bp+ (mapcar #'car sec))))
                          sections))
         (chords (loop for (a b) on centers while b collect (max 1d-6 (3d-distance a b))))
         (total (reduce #'+ chords))
         (params (cons 0d0 (let ((acc 0d0)) (mapcar (lambda (c) (incf acc (/ c total))) chords))))
         (knots (coerce (append (make-list (1+ p) :initial-element 0d0)
                                (loop for j from 1 to (- n p 1)
                                      collect (/ (loop for i from j below (+ j p) sum (nth i params)) p))
                                (make-list (1+ p) :initial-element 1d0))
                        'vector))
         (m (make-array (list n n))))
    (setf (car (last params)) 1d0)
    (dotimes (r n)
      (dotimes (c n)
        (setf (aref m r c) (if (= r (1- n))           ; the end of a clamped curve is its last point
                               (if (= c (1- n)) 1d0 0d0)
                               (bp-basis c p (nth r params) knots)))))
    (let ((rows (loop for j below 9
                      collect (let ((pts (mapcar (lambda (sec) (car (nth j sec))) sections)))
                                (let ((xs (bp-solve m (mapcar #'get-x pts)))
                                      (ys (bp-solve m (mapcar #'get-y pts)))
                                      (zs (bp-solve m (mapcar #'get-z pts))))
                                  (mapcar #'bp-v xs ys zs))))))
      (values (loop for i below n
                    collect (loop for j below 9
                                  collect (cons (nth i (nth j rows)) (cdr (nth j (first sections))))))
              (coerce knots 'list)))))

;;; A patch may be wrapped as (:detail FACTOR patch): meshed at FACTOR times the
;;; piece's tolerance, so a small feature (a ball, an ear) keeps its silhouette.

;;; Or as (:trim HOLE patch): HOLE a closed polyline of (u v) in the patch's parameter
;;; space, clockwise, cut out of it by Batten's trimmed tessellation (N_TessTrimmedSrf).

(defun bp-fine (factor patch) (list :detail factor patch))
(defun bp-trim (hole patch) (list :trim hole patch))

(defun bp-patch-unwrap (patch &optional (factor 1) hole)
  "(values sections-or-interp factor hole) of a possibly wrapped PATCH."
  (case (first patch)
    (:detail (bp-patch-unwrap (third patch) (* factor (second patch)) hole))
    (:trim (bp-patch-unwrap (third patch) factor (second patch)))
    (t (values patch factor hole))))

(defun bp-patch-factor (patch) (nth-value 1 (bp-patch-unwrap patch)))
(defun bp-patch-sections (patch) (values (bp-patch-unwrap patch)))
(defun bp-patch-hole (patch) (nth-value 2 (bp-patch-unwrap patch)))

(defun bp-clamped-knots (n p)
  "The clamped uniform knot vector for N control points of degree P."
  (append (make-list (1+ p) :initial-element 0)
          (loop for j from 1 to (- n p 1) collect (/ j (- n p)))
          (make-list (1+ p) :initial-element 1)))

;;; ------------------------------------------------------------ surfaces

(define-object bp-surface (b-spline-surface)
  :documentation (:description "A Batten b-spline-surface meshed at its own chord tolerance
(surf's %mesh% asks the kernel with none, and ifs-array is a reserved word, so the
tolerance mesh has its own slot).")
  :input-slots ((mesh-tolerance nil)
                ("List of (u v), or nil. A closed clockwise polyline cut out of the surface."
                 hole nil))
  :computed-slots
  (("List (points triangles normals uvs): Batten's tessellation at MESH-TOLERANCE with the
surface's own normal at each vertex (N_TessTrimmedSrf with normals), less HOLE, and each
vertex's (u v) as Batten gives them (lengths along the surface, about mm at park size; kept
for the pieces' textures, public-18)."
    tolerance-mesh
    (multiple-value-bind (pts tris uv nrm)
        (surf::with-batten (bp-surface-mesh)
          (let ((tol (when (the mesh-tolerance) (to-double-float (the mesh-tolerance))))
                (hole (the hole)))
            (apply #'batten:tessellate-surface (surf::kernel-native-surface (the geometry-kernel) self)
                   :tolerance tol :normals t
                   (when hole
                     (list :trim-tolerance (when tol (* 0.25d0 tol))
                           :holes (list (loop for (a b) on (append hole (list (first hole))) while b
                                              collect (batten::%parameter-line
                                                       (to-double-float (first a)) (to-double-float (second a))
                                                       (to-double-float (first b)) (to-double-float (second b))))))))))
      (let ((n (array-dimension pts 0)))
        (list (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (make-vector (aref pts i 0) (aref pts i 1) (aref pts i 2)))))
              (loop for j below (array-dimension tris 0)
                    collect (list (aref tris j 0) (aref tris j 1) (aref tris j 2)))
              (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (make-vector (aref nrm i 0) (aref nrm i 1) (aref nrm i 2)))))
              (let ((v (make-array n)))
                (dotimes (i n v) (setf (svref v i) (list (aref uv i 0) (aref uv i 1)))))))))))

(defun bp-weld (verts tris &optional normals uvs (eps 0.05d0))
  "VERTS (a vector of points) and TRIS (lists of three indexes) with coincident
vertices merged and the triangles that collapse dropped: (values points tris
normals uvs), the NORMALS of vertices at one place summed.  With UVS (a vector of (u v)),
vertices merge only where their (u v) agree too: the two at a revolved surface's seam
(v at its end and at its start) stay apart, so a texture does not smear across it, and
both get the normal summed over the place (public-18)."
  (let ((table (make-hash-table :test #'equal)) (places (make-hash-table :test #'equal))
        (map (make-array (length verts)))
        (out (make-array 0 :adjustable t :fill-pointer t))
        (out-uv (make-array 0 :adjustable t :fill-pointer t))
        (place-of (make-array 0 :adjustable t :fill-pointer t)))
    (dotimes (i (length verts))
      (let* ((p (svref verts i))
             (at (list (round (get-x p) eps) (round (get-y p) eps) (round (get-z p) eps)))
             (uv (and uvs (svref uvs i)))
             (key (if uv (list* (round (first uv) 0.01d0) (round (second uv) 0.01d0) at) at))
             (j (gethash key table)))
        (unless j
          (setf j (fill-pointer out) (gethash key table) j)
          (vector-push-extend p out)
          (vector-push-extend uv out-uv)
          (vector-push-extend at place-of))
        (setf (svref map i) j)
        (when normals
          (let ((s (or (gethash at places) (setf (gethash at places) (list 0d0 0d0 0d0))))
                (q (svref normals i)))
            (incf (first s) (get-x q)) (incf (second s) (get-y q)) (incf (third s) (get-z q))))))
    (values (coerce out 'simple-vector)
            (loop for tri in tris
                  for (a b c) = (mapcar (lambda (i) (svref map i)) tri)
                  ;; collapsed where two corners share a place, whatever their (u v): the
                  ;; slivers along a seam and at a pole have no area
                  unless (or (equal (aref place-of a) (aref place-of b)) (equal (aref place-of b) (aref place-of c))
                             (equal (aref place-of a) (aref place-of c)))
                    collect (list a b c))
            (when normals (map 'simple-vector (lambda (at) (apply #'bp-v (gethash at places))) place-of))
            (when uvs (coerce out-uv 'simple-vector)))))

(defun bp-plane-uvs (points normals)
  "(u v) for each of POINTS, a flat face's, in mm in its own plane: the two coordinates
left when the axis its first of NORMALS leans on most is dropped (public-18)."
  (let* ((n (and (plusp (length normals)) (svref normals 0)))
         (ax (if (null n) 2
                 (let ((x (abs (get-x n))) (y (abs (get-y n))) (z (abs (get-z n))))
                   (cond ((and (>= x y) (>= x z)) 0) ((>= y z) 1) (t 2))))))
    (map 'simple-vector (lambda (p) (ecase ax
                                      (0 (list (get-y p) (get-z p)))
                                      (1 (list (get-x p) (get-z p)))
                                      (2 (list (get-x p) (get-y p)))))
         points)))

(defun bp-fix-normals (points tris normals &key (max-angle 40))
  "Unit vertex normals for the mesh: the surface's own (NORMALS, Batten's), turned to
agree with the mesh's area-weighted face normals; where Batten's is degenerate (a
pole, a sharp wall) or more than MAX-ANGLE degrees off, the face normal itself."
  (let* ((n (length points))
         (faces (make-array n :initial-element nil))
         (limit (cos (* pi (/ max-angle 180)))))
    (dolist (tri tris)
      (destructuring-bind (a b c) tri
        (let ((fn (bp-cross (bp- (svref points b) (svref points a)) (bp- (svref points c) (svref points a)))))
          (dolist (v tri) (setf (svref faces v) (if (svref faces v) (bp+ (svref faces v) fn) fn))))))
    (let ((out (make-array n)))
      (dotimes (i n out)
        (let* ((f (bp-unit (or (svref faces i) *bp-z*)))
               (s (and normals (svref normals i)))
               (len (if s (sqrt (+ (expt (get-x s) 2) (expt (get-y s) 2) (expt (get-z s) 2))) 0)))
          (setf (svref out i)
                (if (< len 1d-6)
                    f
                    (let* ((u (bp* (/ len) s))
                           (d (+ (* (get-x u) (get-x f)) (* (get-y u) (get-y f)) (* (get-z u) (get-z f))))
                           (u (if (minusp d) (bp* -1 u) u)))
                      (if (< (abs d) limit) f u)))))))))

;;; ------------------------------------------------------------ the piece

(defparameter *bp-fine-tolerances*
  '(staunton-pawn 6.75d0 staunton-rook 9d0 staunton-knight 7.5d0 staunton-bishop 8.25d0
    staunton-queen 9.25d0 staunton-king 7.75d0
    padati 6d0 ratha 9.75d0 ashva 11.5d0 gaja 14d0 mantri 7d0 raja 9.75d0)
  "Plist: piece type -> its :fine chord tolerance in mm at park size, the smallest that
keeps the piece within its triangle budget (bp-tune in bp-export.lisp writes the values).")

(defvar *bp-mesh-cache*(make-hash-table :test #'equal #+sbcl :synchronized #+sbcl t)
  "Meshes at the origin by (type scale heading tolerance); clrhash it after changing a
piece's patches.")

(define-object bp-piece (base-object)
  :documentation (:description "Base of every piece.  PATCHES (each a list of sections in local
coordinates, facing +y, at park size) make the rigid body; PARTS are named groups of
patches that a later phase may move, each about its own PIVOT.  All are Batten
surfaces scaled by SQUARE-SIZE / 600 and turned by HEADING; each group's welded mesh
is one IndexedFaceSet, a part's inside a Transform at its pivot.")
  :input-slots
  ((square-size 600)
   (white? t)
   ("Keyword. :fine, or :coarse at twice the chord tolerance (about half the triangles)."
    detail :fine)
   ("Number. The :fine chord tolerance in mm at park size, tuned per piece type to keep
it within 1,500 triangles (*bp-fine-tolerances*, made by bp-tune)."
    fine-tolerance (or (getf *bp-fine-tolerances* (class-name (class-of self))) 5d0))
   ("Number. Chord tolerance of the mesh, mm."
    mesh-tolerance (* (the s) (the fine-tolerance) (ecase (the detail) (:fine 1) (:coarse 2))))
   ("1 or -1. +1 faces +y (White, toward Black), -1 faces -y." facing (if (the white?) 1 -1))
   ("Number. The turn about Z, radians, from facing +y; from FACING unless given."
    heading (if (eql (the facing) 1) 0d0 pi))
   (light-color :grey-light-very)
   (dark-color :grey-slate-dark))

  :computed-slots
  ((s (/ (the square-size) 600d0))
   (crease-angle 1.0)
   ("List of patches: the rigid body." patches nil)
   ("List of movable parts, each (name (x y z) patch ...): its name, its pivot in the
park-size frame, its patches." parts nil)
   ("List of (points triangles normals [shade]), flat faces of the body in the park-size
frame (the walls of a cut), meshed as given; each face has its own vertices, so its
edges stay sharp.  A face with a SHADE is drawn apart, in the piece's color times SHADE
(a cut reads dark from its own shadow, which X_ITE does not draw)." flat-faces nil)
   ("List of (points triangles normals shade uvs): the shaded flat faces in the piece's frame,
each vertex's (u v) in its face's plane (bp-plane-uvs)."
    local-shaded
    ;; one Shape per shade: faces of the same shade are merged
    (let ((by-shade nil))
      (loop for (v p n shade) in (the flat-faces)
            when shade
              do (let ((entry (or (assoc shade by-shade) (car (push (list shade nil nil nil 0 nil) by-shade)))))
                   (destructuring-bind (sh points tris normals base uvs) entry
                     (declare (ignore sh))
                     (let ((xv (map 'list (lambda (q) (the (xf q))) v))
                           (xn (map 'list (lambda (q) (bp-unit (the (xf q)))) n)))
                       (setf (second entry) (append points xv)
                             (third entry) (append tris (mapcar (lambda (tri) (mapcar (lambda (i) (+ i base)) tri)) p))
                             (fourth entry) (append normals xn)
                             (fifth entry) (+ base (length v))
                             (sixth entry) (append uvs (coerce (bp-plane-uvs (coerce xv 'simple-vector) (coerce xn 'simple-vector)) 'list)))))))
      (loop for (shade points tris normals nil uvs) in (nreverse by-shade)
            collect (list (coerce points 'simple-vector) tris (coerce normals 'simple-vector) shade
                          (coerce uvs 'simple-vector)))))
   ("The same, in global coordinates."
    shaded-meshes (let ((c (the center)))
                    (loop for (v p n shade) in (the local-shaded)
                          collect (list (map 'simple-vector (lambda (q) (bp+ c q)) v) p n shade))))
   (color (if (the white?) (the light-color) (the dark-color)))
   (display-controls (list :color (the color)))

   (groups (cons (list* "body" '(0 0 0) (the patches)) (the parts)))
   (all-patches (loop for g in (the groups) append (cddr g)))
   (surface-group (loop for g in (the groups) for i from 0
                        append (make-list (length (cddr g)) :initial-element i)))
   (pivots (mapcar (lambda (g) (the (xf (apply #'bp-v (second g))))) (the groups)))

   ;; the surfaces stand at the origin (scaled and turned); only the mesh is moved to
   ;; CENTER, so a scene tessellates each kind once per color and size (*bp-mesh-cache*)
   (surface-specs
    (mapcar (lambda (patch)
              (multiple-value-bind (sections u-knots)
                  (let ((patch (bp-patch-sections patch)))
                    (if (eq (first patch) :interp) (bp-interp-sections (rest patch)) patch))
                (let ((p (min 3 (1- (length sections)))))
                  (list :u-degree p
                        :tolerance-factor (bp-patch-factor patch)
                        :hole (bp-patch-hole patch)
                        :u-knot-vector (or u-knots (bp-clamped-knots (length sections) p))
                        :control-points (loop for j below 9
                                              collect (mapcar (lambda (sec) (the (xf (car (nth j sec))))) sections))
                        :weights (loop for j below 9
                                       collect (mapcar (lambda (sec) (cdr (nth j sec))) sections))))))
            (the all-patches)))

   ("List of (points triangles normals uvs), one per group, the points relative to its
group's pivot, the normals each surface's own (bp-fix-normals), and each vertex's (u v):
Batten's on a surface, the face's own plane on a flat face (bp-plane-uvs)."
    local-meshes
    (let ((key (list (class-name (class-of self)) (the s) (the heading) (the mesh-tolerance))))
      (or (gethash key *bp-mesh-cache*)
          (setf (gethash key *bp-mesh-cache*)
                (loop for g below (length (the groups))
                      for pivot in (the pivots)
                      collect (let ((points nil) (tris nil) (normals nil) (uvs nil) (base 0))
                                (loop for surface in (list-elements (the surfaces))
                                      for sg in (the surface-group)
                                      when (= sg g)
                                        do (multiple-value-bind (v p n uv)
                                               (apply #'bp-weld (the-object surface tolerance-mesh))
                                             (push (map 'simple-vector (lambda (q) (bp- q pivot)) v) points)
                                             (push (bp-fix-normals v p n) normals)
                                             (push uv uvs)
                                             (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                                             (incf base (length v))))
                                ;; the body's flat faces (a cut's walls), each with its own normals
                                (when (zerop g)
                                  (dolist (flat (remove-if #'fourth (the flat-faces)))
                                    (destructuring-bind (v p n &optional shade) flat
                                      (declare (ignore shade))
                                      (let ((xv (map 'simple-vector (lambda (q) (the (xf q))) v))
                                            (xn (map 'simple-vector (lambda (q) (bp-unit (the (xf q)))) n)))
                                        (push xv points)
                                        (push xn normals)
                                        (push (bp-plane-uvs xv xn) uvs))
                                      (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                                      (incf base (length v)))))
                                (list (apply #'concatenate 'simple-vector (nreverse points)) (nreverse tris)
                                      (apply #'concatenate 'simple-vector (nreverse normals))
                                      (apply #'concatenate 'simple-vector (nreverse uvs)))))))))

   ("(points triangles normals) of the whole piece at rest, points in global coordinates."
    mesh (let ((points nil) (tris nil) (normals nil) (base 0) (c (the center)))
           (loop for (v p n) in (the local-meshes) for pivot in (the pivots)
                 do (push (map 'simple-vector (lambda (q) (bp+ c pivot q)) v) points)
                    (push n normals)
                    (dolist (tri p) (push (mapcar (lambda (i) (+ i base)) tri) tris))
                    (incf base (length v)))
           (list (apply #'concatenate 'simple-vector (nreverse points)) (nreverse tris)
                 (apply #'concatenate 'simple-vector (nreverse normals)))))

   (mesh-points (first (the mesh)))
   (mesh-triangles (second (the mesh)))
   (mesh-normals (third (the mesh)))
   (triangle-count (+ (length (the mesh-triangles))
                      (loop for (nil p) in (the local-shaded) sum (length p))))
   ("List of (name triangles pivot) per group, the pivot in mm relative to CENTER."
    part-summary (loop for g in (the groups) for (nil tris) in (the local-meshes) for pivot in (the pivots)
                       collect (list (first g) (length tris)
                                     (mapcar (lambda (x) (round x)) (list (get-x pivot) (get-y pivot) (get-z pivot))))))
   (surface-count (length (the all-patches))))

  :functions
  ((xf (p)
     "P from the park-size frame (facing +y) to the piece's, about its center: scaled
and turned by HEADING."
     (let* ((s (the s)) (cs (* s (cos (the heading)))) (sn (* s (sin (the heading)))))
       (bp-v (- (* cs (get-x p)) (* sn (get-y p)))
             (+ (* sn (get-x p)) (* cs (get-y p)))
             (* s (get-z p))))))

  :hidden-objects
  ((surfaces :type 'bp-surface
             :sequence (:size (length (the all-patches)))
             :geometry-kernel surf:*batten-geometry-kernel*
             :mesh-tolerance (* (the mesh-tolerance)
                                (getf (nth (the-child index) (the surface-specs)) :tolerance-factor))
             :display-controls (the display-controls)
             :hole (getf (nth (the-child index) (the surface-specs)) :hole)
             :u-degree (getf (nth (the-child index) (the surface-specs)) :u-degree)
             :u-knot-vector (getf (nth (the-child index) (the surface-specs)) :u-knot-vector)
             :v-degree 2
             :v-knot-vector *bp-ring-knots*
             :control-points (getf (nth (the-child index) (the surface-specs)) :control-points)
             :weights (getf (nth (the-child index) (the surface-specs)) :weights))))

(defun cs-piece-json (detail)
  "The six Staunton kinds' meshes at DETAIL (:fine or :coarse), and (public-25) the table-top
table and stool as kinds T and S, as the JSON text the page's
script builds its 3D pieces from (public-18): the files pieces-fine.json and
pieces-coarse.json, which the lab's files door serves, so no page holds a piece on the
server.  Each kind faces +y (White's way; the page turns Black's half a turn) at park size:
its groups -- the body, then each movable part with its name and pivot -- each with points
p in whole mm relative to the group's pivot, unit normals n in hundredths (from the NURBS,
so a light mesh shades like the true surface), texture coordinates t, each vertex's (u v)
in whole units (Batten's lengths along the surface, about mm; split at a seam), and
triangles i; then its shaded flat faces
(a cut's walls), each drawn in SHADE times the piece's color.  colors gives White's and
Black's diffuse color.  The page gives every piece nodes of its own: X_ITE 16.2.0's pointer
sensors do not answer for a piece whose Group, IndexedFaceSet, or even only Coordinate and
Normal is a USE of another piece's (the chess rig, P4b)."
  (flet ((nums (out seq scale)
           (let ((first t))
             (map nil (lambda (p)
                        (dolist (x (list (get-x p) (get-y p) (get-z p)))
                          (format out "~:[,~;~]~d" first (round (* scale x)))
                          (setq first nil)))
                  seq)))
         (uvs (out seq)
           (let ((first t))
             (map nil (lambda (uv)
                        (format out "~:[,~;~]~d,~d" first (round (first uv)) (round (second uv)))
                        (setq first nil))
                  seq)))
         (rgb (c) (format nil "[~{~,3f~^,~}]" (subseq (coerce (lookup-color c) 'list) 0 3))))
    (with-output-to-string (out)
      (let ((p0 (make-object 'staunton-pawn)))
        (format out "{\"set\":\"staunton\",\"detail\":\"~(~a~)\",\"square\":600,\"colors\":{\"w\":~a,\"b\":~a},\"kinds\":{"
                detail (rgb (the-object p0 light-color)) (rgb (the-object p0 dark-color))))
      ;; public-25: then the table-top furniture, the table (T) and the stool (S), at a chord
      ;; tolerance scaled to their size (60 units fine: 6 mm at table-top)
      (loop for k in '(#\K #\Q #\R #\B #\N #\P #\T #\S) for kfirst = t then nil
            do (let ((p (case k
                          (#\T (make-object 'park-table :detail detail :white? t :fine-tolerance 60))
                          (#\S (make-object 'park-stool :detail detail :white? t :fine-tolerance 60))
                          (t (make-object (bp-piece-type :staunton k) :detail detail :white? t)))))
                 (format out "~:[,~;~]\"~a\":{\"groups\":[" kfirst k)
                 (loop for g in (the-object p groups)
                       for (points tris normals tex) in (the-object p local-meshes)
                       for pivot in (the-object p pivots)
                       for gfirst = t then nil
                       do (format out "~:[,~;~]{\"name\":\"~a\",\"pivot\":[~d,~d,~d],\"p\":[" gfirst (first g)
                                  (round (get-x pivot)) (round (get-y pivot)) (round (get-z pivot)))
                          (nums out points 1)
                          (write-string "],\"n\":[" out)
                          (nums out normals 100)
                          (write-string "],\"t\":[" out)
                          (uvs out tex)
                          (format out "],\"i\":[~{~{~d~^,~}~^,~}]}" tris))
                 (write-string "],\"shaded\":[" out)
                 (loop for (points tris normals shade tex) in (the-object p local-shaded)
                       for sfirst = t then nil
                       do (format out "~:[,~;~]{\"shade\":~,3f,\"p\":[" sfirst shade)
                          (nums out points 1)
                          (write-string "],\"n\":[" out)
                          (nums out normals 100)
                          (write-string "],\"t\":[" out)
                          (uvs out tex)
                          (format out "],\"i\":[~{~{~d~^,~}~^,~}]}" tris))
                 (write-string "]}" out)))
      (write-string "}}" out))))

;;; The piece types are in staunton.lisp and chaturanga.lisp; bp-piece-type maps the
;;; app's kind characters to them.

(defun bp-piece-type (set kind)
  "The define-object for KIND (#\\K #\\Q #\\R #\\B #\\N #\\P) in SET (:staunton or :chaturanga)."
  (ecase set
    (:staunton (ecase kind (#\K 'staunton-king) (#\Q 'staunton-queen) (#\R 'staunton-rook)
                 (#\B 'staunton-bishop) (#\N 'staunton-knight) (#\P 'staunton-pawn)))
    (:chaturanga (ecase kind (#\K 'raja) (#\Q 'mantri) (#\R 'ratha)
                   (#\B 'gaja) (#\N 'ashva) (#\P 'padati)))))

;;; staunton.lisp -- the refined Staunton set, on bp-piece (batten-pieces.lisp).
;;; Profiles are cubic control polygons of (r z) in mm at park size (square 600);
;;; (r z 2) tightens a corner, (r z 3) makes it sharp.  Heights: pawn 600, rook 800,
;;; knight 900, bishop 1000, queen 1120, king 1250 (the app's park set: 0.6 to 1.25 m).

;;; ------------------------------------------------------------ shared profile parts

(defun bp-dome (zc radius from &key (n 5) (bulge 1.03))
  "Control points for the upper part of a ball about the axis at height ZC, from
FROM degrees to the pole, ending in a horizontal pair so the pole is smooth."
  (let* ((pts (bp-circle-pts 0 zc radius from 70 n :bulge bulge))
         (top (+ zc (* bulge radius))))
    (append pts (list (list (* 0.32 radius) top) (list 0 top)))))

(defun bp-ball (center radius &key (n 6))
  "Sections of a ball of RADIUS about CENTER (a point), a revolve with smooth poles."
  (let* ((b 1.03) (bottom (* -1 b radius)) (top (* b radius)))
    (bp-rev (append (list (list 0 bottom) (list (* 0.32 radius) bottom))
                    (bp-circle-pts 0 0 radius -70 70 n :bulge b)
                    (list (list (* 0.32 radius) top) (list 0 top)))
            :origin center)))

(defun bp-staunton-foot (r &key bottom?)
  "The Staunton foot: a rounded rim of radius R, a step and a bead, ending at (0.74 R,
0.45 R); with BOTTOM? a flat underside too (only a piece that leaves the board, the
knight in flight, could show it, and its arc peaks below a standing eye; on the
board it costs about 100 triangles for nothing)."
  (append (if bottom? (list '(0 0) (list (* 0.6 r) 0)) nil)
          (list (list r 0) (list (* 1.03 r) 5) (list (* 1.04 r) 24)
                (list (* 1.03 r) (* 0.2 r)) (list (* 0.96 r) (* 0.24 r))
                (list (* 0.85 r) (* 0.26 r)) (list (* 0.86 r) (* 0.31 r)) (list (* 0.89 r) (* 0.37 r))
                (list (* 0.84 r) (* 0.43 r)) (list (* 0.74 r) (* 0.45 r)))))

(defun bp-collar (z r-neck r-collar &key (h 30))
  "A turned collar (a flat ring with rounded edge) at height Z on a neck of R-NECK."
  (list (list r-neck z) (list (* 0.5 (+ r-neck r-collar)) (+ z 4)) (list r-collar (+ z 8))
        (list (* 1.02 r-collar) (+ z (* 0.5 h))) (list r-collar (+ z h -6))
        (list (* 0.5 (+ r-neck r-collar)) (+ z h -2)) (list r-neck (+ z h))))

(defun bp-block (x y z0 z1 a b &key (lateral *bp-x*) (k 1.3) (bottom? nil))
  "Sections of an upright rounded block centered on (X Y), from Z0 to Z1, half-sizes A
along LATERAL and B across it; closed on top, and below when BOTTOM?."
  (bp-tube (append (if bottom? (list (list x y z0 0 0 k)) nil)
                   (list (list x y z0 a b k 2) (list x y z1 a b k 2) (list x y z1 0 0 k)))
           :lateral lateral :dir *bp-z*))

(defun bp-bar (x0 x1 y z a b &key (k 1.3))
  "Sections of a horizontal rounded bar along X from X0 to X1 at (Y Z), half-sizes A
along Y and B along Z, closed at both ends."
  (bp-tube (list (list x0 y z 0 0 k) (list x0 y z a b k 2) (list x1 y z a b k 2) (list x1 y z 0 0 k))
           :lateral *bp-y* :dir *bp-x*))

;;; ------------------------------------------------------------ the pieces

(define-object staunton-rook (bp-piece)
  :computed-slots
  ((merlons 6)
   (patches
    (cons (bp-rev (append (bp-staunton-foot 215)
                          '((140 110) (136 128) (150 150) (148 250) (140 450) (136 540))
                          (bp-collar 545 136 172 :h 32)
                          '((140 590) (160 615) (178 650) (184 700) (184 724 2) (172 728)
                            (142 728 2) (140 700) (140 684 2) (80 684) (0 684))))
          (loop for i below (the merlons)
                collect (let* ((th (* 2 pi (/ (+ i 0.5) (the merlons))))
                               (c (cos th)) (s (sin th)))
                          (bp-fine 0.6 (bp-block (* 162 c) (* 162 s) 724 805 46 22
                                                 :lateral (bp-v (- s) c 0) :k 1.15))))))))

;;; The horse, shared by the Staunton knight and the ashva: a neck of horizontal
;;; slices, a head lofted down a spine from the poll to the muzzle, a mane, ears.

(defun bp-horse-neck (slices &key (k 1.1))
  "SLICES: (z back-y front-y half-width), interpolated, closed on top."
  (let ((last (car (last slices))))
    (cons :interp
          (bp-tube (append (mapcar (lambda (sl) (destructuring-bind (z yb yf a) sl
                                                  (list 0 (* 0.5 (+ yb yf)) z a (* 0.5 (- yf yb)) k)))
                                   slices)
                           (list (list 0 (* 0.5 (+ (second last) (third last))) (+ (first last) 20) 0 0 k)))
                   :lateral *bp-x* :dir *bp-z*))))

(defun bp-horse-head (&key (scale 1) (dy 0) (dz 0))
  "The head, from the poll (back, top) to the muzzle (front, low), interpolated."
  (flet ((s (y z a b) (list (+ dy (* scale y)) (+ dz (* scale z)) (* scale a) (* scale b))))
    (cons :interp
          (bp-tube (mapcar (lambda (e) (destructuring-bind (y z a b) (apply #'s e) (list 0 y z a b 1.08)))
                           '((-72 856 0 0) (-68 853 28 34) (-58 844 50 62) (-20 812 66 92) (40 772 66 96)
                             (110 718 58 74) (170 668 52 60) (210 636 48 50) (232 618 38 36)
                             (244 610 18 16) (248 607 0 0)))
                   :lateral *bp-x*))))

(defun bp-horse-mane (points &key (r 20))
  "A ridge through POINTS (z y) down the back of the neck."
  (let ((pts (mapcar (lambda (p) (list 0 (second p) (first p) r (* 1.1 r))) points)))
    ;; a plain control polygon: it hugs the points without the overshoot of a fit
    (bp-tube (append (list (list 0 (+ 10 (second (first pts))) (third (first pts)) 0 0))
                     pts
                     (list (let ((e (car (last pts)))) (list 0 (+ (second e) 14) (+ (third e) 4) 0 0))))
             :lateral *bp-x*)))

(defun bp-horse-ear (side &key (scale 1) (dy 0) (dz 0))
  "An ear on SIDE (1 or -1), pricked forward."
  (flet ((p (x y z a b) (list (* side x scale) (+ dy (* scale y)) (+ dz (* scale z)) (* scale a) (* scale b))))
    (bp-tube (list (p 32 -36 826 0 0) (p 32 -36 828 16 28) (p 35 -32 880 14 18) (p 37 -28 922 7 8) (p 38 -26 940 0 0))
             :lateral *bp-y*)))

;;; ------------------------------------------------------------ the bishop's mitre

;;; Batten has no booleans, so the slit is lofted, not cut: the mitre is a loft of
;;; sections that are slices of its ovoid by planes tilting from level (at the neck
;;; and the tip) to the cut's slope (at the slit).  The slices at the slit are notched
;;; from the front to the axis, with doubled sections for crisp walls.

(defparameter *bp-mitre-outline*
  '((70 645) (84 660) (98 685) (108 720) (112 760) (110 800) (102 840) (88 875)
    (68 905) (44 928) (24 942) (0 950))
  "The mitre's silhouette, (r z) ascending in z, linear between points.")

(defun bp-outline-radius (outline z)
  "The radius of OUTLINE at height Z, 0 outside it."
  (loop for (a b) on outline while b
        when (<= (second a) z (second b))
          do (return (let ((u (/ (- z (second a)) (max 1d-9 (- (second b) (second a))))))
                       (+ (first a) (* u (- (first b) (first a))))))
        finally (return 0d0)))

(defun bp-tilted-section (outline zc alpha &key (notch 0))
  "The section of the solid of revolution OUTLINE by the plane through (0 0 ZC) rising
ALPHA radians toward +x, fitted as an ellipse; NOTCH mm cut from its +y side."
  (let* ((ca (cos alpha)) (sa (sin alpha))
         (lat *bp-y*) (b-axis (bp-v ca 0 sa)))
    (flet ((edge (sign)
             ;; bisection on t for |t| cos(alpha) = R(zc + t sin(alpha)), t of SIGN
             (let ((lo 0d0) (hi (* sign 400d0)))
               (dotimes (i 50 (* 0.5 (+ lo hi)))
                 (let ((m (* 0.5 (+ lo hi))))
                   (if (< (* (abs m) ca) (bp-outline-radius outline (+ zc (* m sa))))
                       (setq lo m) (setq hi m)))))))
      (let* ((t+ (edge 1)) (t- (edge -1))
             (tm (* 0.5 (+ t+ t-))) (b (* 0.5 (- t+ t-)))
             (r (bp-outline-radius outline (+ zc (* tm sa))))
             (a (sqrt (max 0d0 (- (* r r) (expt (* tm ca) 2)))))
             (c (bp+ (bp-v 0 0 zc) (bp* tm b-axis))))
        (bp-section (bp- c (bp* (* 0.5 notch) lat)) lat b-axis (max 0d0 (- a (* 0.5 notch))) b)))))

(defun bp-mitre (&key (outline *bp-mitre-outline*) (cut-z 800) (slope (/ pi 5.5)) (width 22) (depth 1.0))
  "Sections of the mitre with its slit: CUT-Z the slit's center, SLOPE its tilt, WIDTH
its width in z, DEPTH the notch as a fraction of the half-width (1 reaches the axis)."
  (let* ((h (* 0.5 width))
         (rows `((640 0 nil :point) (648 0) (690 0.25) (742 0.7) (,(- cut-z h 14) 1)
                 (,(- cut-z h) 1) (,(- cut-z h) 1) (,(- cut-z h) 1)
                 (,(- cut-z h) 1 :notch) (,(- cut-z h) 1 :notch) (,(- cut-z h) 1 :notch)
                 (,(+ cut-z h) 1 :notch) (,(+ cut-z h) 1 :notch) (,(+ cut-z h) 1 :notch)
                 (,(+ cut-z h) 1) (,(+ cut-z h) 1) (,(+ cut-z h) 1)
                 (,(+ cut-z h 16) 1) (870 0.6) (905 0.25) (930 0) (943 0) (950 0 nil :point))))
    (mapcar (lambda (row)
              (destructuring-bind (z f &optional notch point) row
                (if point
                    (bp-section (bp-v 0 0 z) *bp-y* *bp-x* 0 0)
                    (let ((full (bp-tilted-section outline z (* f slope))))
                      (if notch
                          (let ((a (3d-distance (car (first full)) (car (fifth full)))))
                            (bp-tilted-section outline z (* f slope) :notch (* depth 0.5 a)))
                          full)))))
            rows)))

;;; ------------------------------------------------------------ more pieces

(defun bp-ellipsoid (center rx ry rz &key (n 5))
  "Sections of an ellipsoid about CENTER with half-axes RX, RY, RZ (a revolve about x)."
  (let ((b 1.03))
    (bp-rev (append (list (list 0 (- (* b rx))) (list (* 0.32 ry) (- (* b rx))))
                    (mapcar (lambda (p) (list (* ry (first p)) (* rx (second p))))
                            (bp-circle-pts 0 0 1 -70 70 n :bulge b))
                    (list (list (* 0.32 ry) (* b rx)) (list 0 (* b rx))))
            :origin center :ax *bp-y* :ay *bp-z* :az *bp-x* :squash (/ rz ry))))

(define-object staunton-pawn (bp-piece)
  :computed-slots
  ((patches
    (list (bp-rev (append (bp-staunton-foot 195)
                          '((120 100) (96 140) (86 230) (77 320) (72 362) (72 372)
                            (112 374) (146 380) (148 397) (122 407) (76 413) (70 426))
                          (bp-dome 534 106 -62)))))))

;;; The mitre's cut, done as a woodturner's saw cut: the mitre is ONE revolved dome
;;; (so above and below the cut it is the same surface and the halves line up), a
;;; hole is trimmed out of it where the cut opens (Batten's trimmed tessellation),
;;; and three flat faces close the cut: the lower wall, the upper wall and the floor,
;;; each with its own normal, so its edges stay sharp.  The cut is the slab between
;;; two parallel planes rising toward +x, sawn in from the front (+y) to a floor plane
;;; a little behind the axis.

(defparameter *bp-mitre-profile*
  '((70 644) (84 656) (102 684) (112 730) (113 790) (100 856) (66 908) (32 936) (16 946) (0 950))
  "The mitre's dome, a control polygon of (r z).")

(defun bp-turn-z (p turn)
  "P turned TURN radians about Z."
  (let ((c (cos turn)) (s (sin turn)))
    (bp-v (- (* c (get-x p)) (* s (get-y p))) (+ (* s (get-x p)) (* c (get-y p))) (get-z p))))

(defparameter *bp-mitre-turn* (+ pi 0.61d0)
  "Which way the cut opens, as a turn about Z from +y (the enemy): toward the owner,
35 degrees to his right, so each player sees his own bishops' cuts.")

(defun bp-mitre-sections (&optional (turn *bp-mitre-turn*))
  ;; the ring turned so that v = 0 (its seam) is behind the cut and v = 1/2 at its mouth
  (bp-rev *bp-mitre-profile* :ax (bp-turn-z (bp-v 0 -1 0) turn) :ay (bp-turn-z *bp-x* turn)))

(defun bp-sections-surface (sections)
  "A bp-surface of SECTIONS as they stand, for evaluating points on it."
  (let ((p (min 3 (1- (length sections)))))
    (make-object 'bp-surface :geometry-kernel surf:*batten-geometry-kernel*
                             :u-degree p :u-knot-vector (bp-clamped-knots (length sections) p)
                             :v-degree 2 :v-knot-vector *bp-ring-knots*
                             :control-points (loop for j below 9 collect (mapcar (lambda (sec) (car (nth j sec))) sections))
                             :weights (loop for j below 9 collect (mapcar (lambda (sec) (cdr (nth j sec))) sections)))))

(defun bp-bisect (f lo hi &optional (n 44))
  "A root of F between LO and HI, where F changes sign."
  (let ((flo (funcall f lo)))
    (dotimes (i n (* 0.5 (+ lo hi)))
      (let* ((m (* 0.5 (+ lo hi))) (fm (funcall f m)))
        (if (eq (minusp fm) (minusp flo)) (setq lo m flo fm) (setq hi m))))))

(defun bp-mitre-cut (sections &key (turn *bp-mitre-turn*) (slope (/ pi 5.6)) (z 795) (width 24)
                                   (floor-y -25) (n 24) (shade 0.45))
  "The cut in the mitre SECTIONS: (values hole flat-faces).  HOLE is the clockwise (u v)
polyline the cut opens in the dome; FLAT-FACES the walls and the floor, as
(points triangles normals shade) in the piece's park-size frame.  In the cut's own
frame (the piece's turned by TURN, the cut opening toward +y) its planes are
z - tan(SLOPE) x = Z -/+ WIDTH/2 and its floor is the plane y = FLOOR-Y.  The faces
are drawn in the piece's color times SHADE, standing in for the cut's own shadow."
  (let* ((s (bp-sections-surface sections))
         (ta (tan slope))
         (c1 (- z (* 0.5 width))) (c2 (+ z (* 0.5 width))))
    (labels ((pt (u v) (the-object s (point u v)))
             (in-cut (p) (bp-turn-z p (- turn)))
             (level (p) (let ((q (in-cut p))) (- (get-z q) (* ta (get-x q)))))
             (u-at (c v) (bp-bisect (lambda (u) (- (level (pt u v)) c)) 0d0 1d0))
             (v-at (c lo hi) (bp-bisect (lambda (v) (- (get-y (in-cut (pt (u-at c v) v))) floor-y)) lo hi))
             (edge (c v0 v1) (loop for i from 0 to n
                                   collect (let ((v (+ v0 (* (- v1 v0) (/ i n))))) (list (u-at c v) v)))))
      (let* ((lower (edge c1 (v-at c1 0.02d0 0.25d0) (v-at c1 0.75d0 0.98d0)))
             (upper (edge c2 (v-at c2 0.02d0 0.25d0) (v-at c2 0.75d0 0.98d0)))
             (hole (append lower (reverse upper)))
             (lower-3d (mapcar (lambda (uv) (apply #'pt uv)) lower))
             (upper-3d (mapcar (lambda (uv) (apply #'pt uv)) upper))
             (up (bp-turn-z (bp-unit (bp-v (- ta) 0 1)) turn)))
        (flet ((wall (arc normal)
                 ;; the arc closed by its chord on the floor, a fan from the chord's middle
                 (let* ((mid (bp* 0.5 (bp+ (first arc) (car (last arc)))))
                        (points (coerce (cons mid arc) 'simple-vector)))
                   (list points
                         (loop for i from 1 below (length arc) collect (list 0 i (1+ i)))
                         (make-array (length points) :initial-element normal)))))
          (values hole
                  (list (append (wall lower-3d up) (list shade))
                        (append (wall upper-3d (bp* -1 up)) (list shade))
                        ;; the floor, between the two walls' chords
                        (list (vector (first lower-3d) (car (last lower-3d)) (car (last upper-3d)) (first upper-3d))
                              (list (list 0 1 2) (list 0 2 3))
                              (make-array 4 :initial-element (bp-turn-z *bp-y* turn))
                              shade))))))))

(define-object staunton-bishop (bp-piece)
  :computed-slots
  ((mitre (bp-mitre-sections))
   (cut (multiple-value-list (bp-mitre-cut (the mitre))))
   (patches
    (list (bp-rev (append (bp-staunton-foot 215)
                          '((124 118) (96 190) (82 380) (76 560))
                          (bp-collar 565 76 128 :h 34)
                          (bp-collar 605 72 102 :h 26)
                          '((70 640) (68 648 2) (40 652) (0 652))))
          ;; the mitre, one dome with the cut trimmed out of it
          (bp-trim (first (the cut)) (the mitre))
          ;; the finial: a small neck and ball on the mitre's tip
          (bp-fine 0.4 (bp-rev (append '((0 940) (12 942) (13 950))
                                       (bp-dome 974 24 -55 :n 4))))))
   (flat-faces (second (the cut)))))

(define-object staunton-knight (bp-piece)
  :computed-slots
  ((patches
    (list (bp-rev (append (bp-staunton-foot 215)
                          '((140 110) (132 135) (142 165) (160 185) (160 200 2) (120 208) (0 208))))))
   (parts
    ;; the head and neck move as one, about the base of the neck (for rearing)
    (list (list "head" '(0 -10 205)
                 (bp-horse-neck '((190 -125 105 100) (280 -132 90 90) (380 -132 72 82) (480 -124 58 76)
                                  (580 -110 60 72) (680 -92 66 68) (770 -72 60 64) (830 -56 28 54)))
                 (bp-horse-head)
                 (bp-horse-mane '((215 -118) (290 -126) (420 -127) (560 -108) (690 -88) (790 -66)
                                  (845 -50)))
                 (bp-fine 0.75 (bp-horse-ear 1)) (bp-fine 0.75 (bp-horse-ear -1))
                 ;; the round cheeks and jaw, the eyes, the nostrils and a forelock
                 (bp-ellipsoid (bp-v 0 6 752) 64 74 70)
                 (bp-fine 0.6 (bp-ball (bp-v 57 42 795) 13 :n 3))
                 (bp-fine 0.6 (bp-ball (bp-v -57 42 795) 13 :n 3))
                 (bp-fine 0.5 (bp-ball (bp-v 30 232 632) 13 :n 3))
                 (bp-fine 0.5 (bp-ball (bp-v -30 232 632) 13 :n 3))
                 (bp-tube '((0 -36 862 0 0) (0 -30 860 18 10) (0 -4 842 16 9) (0 22 820 10 6)
                            (0 30 812 0 0))
                          :lateral *bp-x*))))))

(define-object staunton-queen (bp-piece)
  :computed-slots
  ((crown-balls 8)
   (patches
    (cons (bp-rev (append (bp-staunton-foot 228)
                          '((130 128) (100 220) (86 450) (80 640))
                          (bp-collar 645 80 138 :h 36)
                          (bp-collar 690 82 116 :h 28)
                          '((84 730) (96 790) (130 860) (164 900 2) (152 912) (132 914) (110 930)
                            (80 972) (44 998) (24 1010) (20 1024))
                          (bp-dome 1066 40 -60 :n 4)))
          (loop for i below (the crown-balls)
                collect (let ((th (* 2 pi (/ (+ i 0.5) (the crown-balls)))))
                          (bp-fine 0.6 (bp-ball (bp-v (* 156 (cos th)) (* 156 (sin th)) 921) 22 :n 3))))))))

(define-object staunton-king (bp-piece)
  :computed-slots
  ((patches
    (list (bp-rev (append (bp-staunton-foot 238)
                          '((136 132) (106 230) (90 480) (84 690))
                          (bp-collar 695 84 146 :h 38)
                          (bp-collar 742 86 124 :h 30)
                          '((90 785) (108 850) (146 915) (160 945 2) (146 954) (122 956)
                            (100 976) (70 1010) (42 1030) (34 1040 2) (32 1062 2) (0 1062))))))
   (parts
    ;; the cross pattee, arms flaring to their ends, about its foot
    (list (list "cross" '(0 0 1062)
                (bp-tube '((0 0 1168 20 15 1.15) (60 0 1168 20 21 1.15) (84 0 1168 20 31 1.15 2) (84 0 1168 0 0 1.15))
                         :lateral *bp-y* :dir *bp-x*)
                (bp-tube '((0 0 1168 20 15 1.15) (-60 0 1168 20 21 1.15) (-84 0 1168 20 31 1.15 2) (-84 0 1168 0 0 1.15))
                         :lateral *bp-y* :dir *bp-x*)
                (bp-tube '((0 0 1168 20 15 1.15) (0 0 1228 20 21 1.15) (0 0 1256 20 31 1.15 2) (0 0 1256 0 0 1.15))
                         :lateral *bp-y* :dir *bp-z*)
                (bp-tube '((0 0 1168 20 15 1.15) (0 0 1110 20 20 1.15) (0 0 1056 20 28 1.15 2) (0 0 1056 0 0 1.15))
                         :lateral *bp-y* :dir *bp-z*))))))

;;; public-25: the table-top furniture -- a stone park chess table and two stools, turned like
;;; the pieces and sent with them (cs-piece-json's kinds T and S).  Units are the board's
;;; (park-size mm, a square 600).  At table-top size the world is scaled 1:10, so 7,580 units are
;;; the 0.758 m from the floor to the board's top (data-xr): the table stands from the floor to
;;; the board's underside (z -60), and the page sets a stool where the headset seat puts each
;;; player, 0.65 m (6,500 units) from the board's center.
(defparameter *cs-table-floor* -7580)

(define-object park-table (bp-piece)
  :computed-slots
  ;; a round top 0.86 m across with a rounded edge, flush with the board's underside; a turned
  ;; pedestal; a flared foot on the floor
  ((patches
    (let ((f *cs-table-floor*))
      (list (bp-rev (list (list 0 f) (list 2500 f) (list 2600 (+ f 60) 2)
                          (list 2580 (+ f 260)) (list 2200 (+ f 420)) (list 1300 (+ f 700))
                          (list 950 (+ f 1300)) (list 820 -5200) (list 780 -2600) (list 850 -1500)
                          (list 1200 -900) (list 2200 -660) (list 3600 -580) (list 4200 -560)
                          (list 4320 -470) (list 4340 -250) (list 4300 -110) (list 4150 -60 2) (list 0 -60))))))))

(define-object park-stool (bp-piece)
  :computed-slots
  ;; a stone drum stool, 0.34 m across and 0.45 m high, a waist and a rounded seat
  ((patches
    (let ((f *cs-table-floor*))
      (list (bp-rev (list (list 0 f) (list 1500 f) (list 1560 (+ f 70) 2)
                          (list 1450 (+ f 400)) (list 1150 (+ f 1600)) (list 1100 (+ f 2800))
                          (list 1350 (+ f 3700)) (list 1650 (+ f 4250)) (list 1700 (+ f 4380))
                          (list 1620 (+ f 4480)) (list 1400 (+ f 4500) 2) (list 0 (+ f 4500)))))))))

(define-object model (base-object)
  ;; The board and the lawn only.  The page's script builds the pieces itself, from
  ;; cs-piece-json's files (public-18): until then each 3D page held its pieces' X3D on the
  ;; server, about 11.7 MB a page; the scene is now the board's 15 KB, the same for every page.
  :input-slots
  ((square-size 600)
   (tile-thickness 60)
   (ground-size 10000))
  :functions
  ((square-point (i)
     (translate (the center)
                :right (* (- (cs-file i) 3.5) (the square-size))
                :rear (* (- (cs-rank i) 3.5) (the square-size)))))
  :objects
  ((ground :type 'box :width (the ground-size) :length (the ground-size) :height 20
           :center (translate (the center) :down (+ (the tile-thickness) 10))
           :display-controls (list :color :green-forest))
   (border :type 'box :width (+ (* 8 (the square-size)) 300) :length (+ (* 8 (the square-size)) 300)
           :height (- (the tile-thickness) 10)
           :center (translate (the center) :down (/ (+ (the tile-thickness) 10) 2))
           :display-controls (list :color :brown-dark))
   (tiles :type 'box :sequence (:size 64)
          :width (the square-size) :length (the square-size) :height (the tile-thickness)
          :center (translate (the (square-point (the-child index))) :down (/ (the tile-thickness) 2))
          :display-controls (list :color (if (oddp (+ (cs-file (the-child index)) (cs-rank (the-child index))))
                                             :wheat :sienna)))))

;;; ---------------- the page ----------------

;;; public-27: the flat board's pieces are drawings of the 3D pieces made by Gendl's own
;;; hidden-line remover (Dave's ruling of 2026-11-29, "C looks good": the 12-degree tilt, the
;;; pieces widened and sized per kind, the king's cross face-on, the bishop's cut a slash, the
;;; knight facing left; black a solid with light lines, white a white fill with dark lines).
;;; Made in-house by hlr-pieces.lisp from the 3D pieces' meshes and kept here as text: six
;;; SVG symbols, each the piece's outline and its visible lines in the square's own 0-100 box,
;;; colored by the CSS variables a piece sets (.chess-g.w, .chess-g.b in *cs-layout-css*).
;;; They sit once in the page, outside the board, so a board update carries only a <use> each.
(defparameter *cs-hlr-symbols*
  "<svg xmlns='http://www.w3.org/2000/svg' width='0' height='0' style='position:absolute;width:0;height:0;overflow:hidden' aria-hidden='true' focusable='false'><defs><symbol id='hlr-K' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M23 88.8L24.1 91.1L25.7 91.9L27.1 92.1L27.6 92.5L35.3 93.5L44.4 94L59.8 93.8L71.3 92.6L73.5 91.9L74.3 91.9L76 91.1L76.5 89.4L77.1 88.8L75.7 86.6L74.6 85.9L72.7 85.6L72.7 84L70.2 82.8L68.6 82.5L68.3 82.1L65.6 81.3L64.5 79.6L63.6 79.1L62.5 74.9L62 74.2L59.5 44.9L61.7 44.7L64.7 44L65.6 43.5L66.4 42.3L64.7 41.1L62.3 40.8L63.6 40.1L63.6 39.4L62.8 38.7L60.1 38.2L60.1 37.5L61.4 34.7L67.5 27.4L66.4 26.2L63.6 25.5L62.5 25.5L62.3 25.1L60.6 24.8L55.9 21.7L55.4 21.7L53.7 20.7L53.7 19.6L52.6 19.1L52.9 18.3L51.8 13.3L57.3 14L59.2 14L59.2 10.3L58.1 10.2L52.1 10.9L53.2 6.7L52.4 6.1L47.4 6.1L46.9 6.4L48 10.9L41.9 10.2L40.8 10.3L40.8 14L48.2 13.3L47.1 19.3L46.6 19.3L46.3 19.6L46.3 20.7L44.9 21.5L44.4 21.5L42.2 23.1L41.6 23.1L38.9 24.9L33.7 26.2L32.6 27.4L39.2 35.6L40 37.7L40 38.2L37.8 38.5L36.4 39.2L36.4 40.1L37.8 40.8L35.3 41.1L33.7 42.3L34.5 43.5L35.3 44L36.7 44.2L37.2 44.5L40.5 44.9L38.3 72.5L36.4 78.9L34.8 80.9L34.2 81.1L34.2 81.5L32.6 81.8L32.3 82.1L28.5 83.4L27.4 84L27.4 85.6L26.5 85.6L25.4 85.9L24.9 86.4L24.3 86.4L24.3 87L23 88.3Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M47.3 19.3L47.1 18.7L48.1 13.3L41.4 14L41.4 13.8L48.7 13.2L47.8 19L48 19.5M52 19.5L52.2 19L51.3 13.2L58.6 13.8L58.6 14L51.9 13.3L52.9 18.7L52.7 19.3M50 19L50 12.4L41.4 12.4M50 6.9L50 12.4L58.6 12.4M23.4 89.2L23 88.6L23.8 90.6L24.3 91.2L25.7 91.9L28.1 92.5L31.5 93L35.7 93.4L40.3 93.8L45.3 93.9L50 94L54.7 93.9L59.7 93.8L64.3 93.4L68.5 93L71.9 92.5L74.3 91.9L75.7 91.2L76.2 90.6L77 88.6L76.6 89.2M27.2 87L26.8 86.5L27.5 85.6M35 82.6L36.5 82.9L38.6 83.3L41.2 83.6L44.1 83.7M35.3 92.7L30.9 92.2L27.4 91.6M54.9 92L50 92.1L45.1 92M45.8 89.5L50 89.5L54.2 89.5M55.9 83.7L58.8 83.6L61.4 83.3L63.5 82.9L65 82.6M72.6 91.6L69.1 92.2L64.7 92.7M50 20.2L50 19.7L52.3 19.6L52.5 20M47.5 20L47.7 19.6L46.7 19.3L47.3 19.1M72.8 87L73.2 86.5L72.5 85.6M72.6 85.5L74.2 85.9L75.5 86.5L76.6 87.9L77 88.6M65.8 81.3L69.1 82.6L71.2 83.3L72.4 83.9L72.8 84.4L72.4 85L71.2 85.5L69.1 86L66.2 86.5L62.5 86.9L58.4 87.2L54.2 87.3L50 87.4L45.8 87.3L41.6 87.2L37.5 86.9L33.8 86.5L30.9 86L28.8 85.5L27.6 85L27.2 84.4L27.6 83.9L28.8 83.3L30.9 82.6L34.2 81.3M66.2 81.8L63.7 79L61.9 73.5L59.4 44.9M62.2 40.7L63.3 40.9L64.6 41.2L65.9 42L66.3 42.4L65.9 42.8L65.3 43.7L64.4 44L63 44.4L61 44.7L56.6 45.2L53.4 45.5L50 45.6L46.6 45.5L43.4 45.2L39 44.7L37 44.4L35.6 44L34.7 43.7L33.7 42.4L34.1 42L35.4 41.2L36.7 40.9L37.8 40.7M27.4 85.5L25.8 85.9L24.5 86.5L23.4 87.9L23 88.6M33.8 81.8L36.3 79L38.1 73.5L40.6 44.9M59.9 38.1L60.8 38.3L62.6 38.7L63.5 39.3L62.6 40L59.6 40.6L54.9 41L50 41.1L45.1 41L40.4 40.6L37.4 40L36.5 39.3L37.4 38.7L39.2 38.3L40.1 38.1M63.6 25.7L60.8 24.7L57.1 22.5L53.7 20.6M62.8 25.4L64.3 25.7L65.9 26.1L66.8 26.5L67 26.9L66.8 27.3L65.9 27.7L64.3 28.1L62.1 28.5L59.3 28.7L56.3 29L53.1 29.1L50 29.1L46.9 29.1L43.7 29L40.7 28.7L37.9 28.5L35.7 28.1L34.1 27.7L33.2 27.3L33 26.9L33.2 26.5L32.6 27.4L39 35.6L40.2 38.4L41 38.9L43.1 39.3L46.4 39.6L50 39.7L53.6 39.6L56.9 39.3L59 38.9L59.8 38.4L61 35.6L67.4 27.4L67 27.8L66.2 28.3L64.5 28.7L62.2 29L59.5 29.3L56.4 29.5L53.2 29.6L50 29.7L46.8 29.6L43.6 29.5L40.5 29.3L37.8 29L35.5 28.7L33.8 28.3L33 27.8L32.6 27.4M36.4 25.7L39.2 24.7L42.9 22.5L46.3 20.6M37.2 25.4L35.7 25.7L34.1 26.1L33.2 26.5M39.9 41.1L39.7 41.3L40.4 41.8L42.6 42.3L46.2 42.6L50 42.7L53.8 42.6L57.4 42.3L59.6 41.8L60.3 41.3L60.1 41.1M52.7 19.1L53.3 19.3L52.3 19.6M46.9 6.7L47.6 6.9L48.6 11.5L41.4 10.8L40.9 10.9L40.9 10.3L40.8 12.1L40.9 13.9L40.9 13.6L40.9 12.4L40.9 10.9M47 6.3L47.8 6.1L50 6L52.2 6.1L53 6.3L52.2 6.4L52.4 6.9L51.4 11.5L58.6 10.8L59.1 10.9L59.1 10.3L59.2 12.1L59.1 13.9L59.1 13.6L59.1 12.4L59.1 10.9M47.8 6.4L50 6.5L52.2 6.4M47 6.3L47.8 6.4L47.6 6.9M48 10.9L41.4 10.2L40.9 10.3M46.9 6.7L48 10.9M53.1 6.7L52 10.9L58.6 10.2L59.1 10.3M53 6.3L53.1 6.7M58.6 14L59.1 13.9M59.1 13.6L58.6 13.8M41.4 14L40.9 13.9M40.9 13.6L41.4 13.8M24.1 87.1L24.5 86.5M24.5 87.7L25.8 88.3L28.2 88.9L31.6 89.5L35.8 89.9L40.4 90.2L45.3 90.4L50 90.5L54.7 90.4L59.6 90.2L64.2 89.9L68.4 89.5L71.8 88.9L74.2 88.3L75.5 87.7L75.9 87.1L75.5 86.5M31.2 87.7L34.1 88.2L37.7 88.5L41.8 88.8L45.9 88.5L50 88.6L54.1 88.5L58.2 88.8L62.3 88.5L65.9 88.2L68.8 87.7L70.9 87.2L72.2 86.2L72.5 85.6L72.8 84.4M29.1 87.2L27.8 86.2L27.5 85.6L27.2 84.4M33.7 42.4L34.1 42.8L34.9 43.2L36.4 43.6L38.6 43.9L41.1 44.2L44.1 44.4L47 44.5L50 44.5L53 44.5L55.9 44.4L58.9 44.2L61.4 43.9L63.6 43.6L65.1 43.2L65.9 42.8M47.1 45.3L50 45.3L52.9 45.3L55.7 45.2L58.5 45L61 44.7M44.3 45.2L41.5 45L39 44.7M36.3 39.9L36.5 39.3M37.2 40.6L40.3 41.2L43.1 41.7L46.4 42L50 42.1L53.6 42L56.9 41.7L59.7 41.2L55.1 41.6L50 41.7L44.9 41.6L40.3 41.2M62.8 40.6L63.7 39.9L63.5 39.3M59.7 41.2L62.8 40.6M48.6 21.2L50 21.2L51.4 21.2L52.6 21L53.5 20.9L53.7 20.7L53.6 19.7L53.3 19.3M47.4 21L46.5 20.9L46.3 20.7L46.4 19.7L46.7 19.3M47.7 19.6L50 19.7M67.4 27.4L67 26.9'/></symbol><symbol id='hlr-Q' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M21.3 87.3L22.5 90L25.2 91.1L34.1 92.4L44.1 93L60.8 92.8L73.3 91.5L77.3 90.1L78.8 87.3L78.2 86.2L76.7 85.2L76.7 84.8L74.2 84.1L74.2 83.3L73 81.8L70 80.6L67.8 80.3L66 79.1L66 78.5L63.6 75.3L61.1 58.8L60.5 57L59.6 42.4L62.1 42.2L65.4 41.4L66.3 40.9L66.9 39.5L65.7 38.8L63 38.2L64.2 36.7L63.6 36.5L63.6 36.1L60.2 35.2L61.4 31.9L63.6 29.3L64.8 26.8L69.7 22.8L70 21.7L69.4 21.3L69.4 20.5L70 19.8L68.7 18.4L66.9 18.2L66 18.6L65.1 19.8L65.4 20.3L64.5 20.3L54.4 14.4L54.4 14.1L52.6 13.1L52.6 12.7L54.1 11.6L54.7 9.3L54.1 9.1L52.9 7.6L50.5 7L47.1 7.6L47.1 8L45.3 9.3L45.9 11.6L47.4 12.7L47.4 13.1L45 14.4L45 14.8L42.6 16.3L42 16.3L35.6 20.3L34.4 20.5L35 19.8L34.1 18.6L32.8 18.2L31.3 18.4L30.1 19.6L30.1 20.1L30.7 20.5L30.7 21.1L30.1 21.5L30.4 22.8L35 26.4L36.2 28.9L38.9 32.5L39.5 34.4L39.5 35.4L38 35.6L35.9 36.5L35.9 37.3L37.1 38.2L34.1 38.8L33.1 39.5L33.4 40.7L34.7 41.4L40.1 42.4L39.5 56.7L36.2 75.7L35.6 76.1L33.7 79.3L32.2 80.3L28.6 81L26.7 82L25.8 83.3L25.8 84.1L24.6 84.2L23.1 85L23.1 85.4L21.6 86.3Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M65.6 20.6L65.1 19.9L66.1 18.6L66.6 18.8L65.8 20.1L67.1 20.2M69.2 20.8L70 19.9L69.2 20.1L67.9 20.2M65.6 22.5L65.1 21.8L66.1 20.5L66.6 20.7L65.8 22L67.5 22.1L67.5 23.2L67.1 23.2M66.4 22.9L65.8 22L65.1 21.8M68 23.4L69 23.1L70 21.8L69.2 22L67.5 22.1L67.5 20.7L68.5 20.7L69.2 22L68.5 23.2L67.5 23.2M56 24.5L56.2 24.5L56.7 24.7M55.6 24.1L54.7 23.1L55.8 21.9L56.2 21.7L57.3 21.4L58.8 21.9L58.3 22L57.3 22L56.2 22L55.5 23.3L57.3 23.4L57.3 24.6L56.2 24.5L55.5 23.3L54.7 23.1M58 24.6L58.8 24.4L59.7 23.1L59 23.3L57.3 23.4L57.3 22M41.9 24.6L41.2 24.4L40.3 23.1L41.2 21.9L41.7 22L41 23.3L42.7 23.4L42.7 24.6L41.7 24.5L41 23.3L40.3 23.1M43.3 24.7L43.8 24.5L44.5 23.3L42.7 23.4L42.7 22L43.8 22L44.5 23.3L45.3 23.1L44.4 24.1M44 24.5L43.8 24.5L42.7 24.6M32 23.4L31 23.1L30 21.8L31 20.5L30.8 20.1L32.1 20.2M34.4 22.5L34.9 21.8L34.2 22L32.5 22.1L32.5 23.2L31.5 23.2L30.8 22L32.5 22.1L32.5 20.7L33.4 20.7L34.2 22L33.6 22.9M32.9 23.2L32.5 23.2M30.8 20.8L30 19.9L31 18.6L31.5 18.8L30.8 20.1L30 19.9M34.4 20.6L34.9 19.9L34.2 20.1L32.9 20.2M25.8 84L24.8 84.2L23.5 84.9L23 85.5L23.5 86.2L24.8 86.8L27.4 87.5L30.9 88L35.1 88.5L40 88.8L45.1 89L50 89L54.9 89L60 88.8L64.9 88.5L69.1 88L72.6 87.5L75.2 86.8L76.5 86.2L77 85.5L76.5 84.9L75.2 84.2L74.2 84M37.4 38.2L34.3 38.8L33.1 39.6L33.6 40.6L34.7 41.4L38.3 42.2L43.9 42.6L50 42.8L56.1 42.6L61.7 42.2L65.3 41.4L66.4 40.6L66.9 39.6L65.7 40.4L61.9 41.2L56.2 41.6L50 41.8L43.8 41.6L38.1 41.2L34.3 40.4L33.1 39.6M26.1 84.2L27.5 84.7M30.8 81.1L33.7 79.3L36.4 75.1L39.4 56.4L40.2 42.4M33.7 79.2L32.1 80.2L28.3 81.2L27.1 81.8L26.6 82.3L25.8 83.6L26 84.9L27.7 86L29.9 86.6L33.1 87.1L36.9 87.5L41.1 87.7L50 88L58.9 87.7L63.1 87.5L66.9 87.1L70.1 86.6L72.3 86L74 84.9L74.2 83.6L73.9 84.2M26.3 82.8L26.1 83L25.8 83.6M41.1 86.5L36.7 86.2L32.8 85.8L29.7 85.3M39.9 42.3L40.9 42.7L43.1 43.1L46.3 43.4L50 43.5L53.7 43.4L56.9 43.1L59.1 42.7L60.1 42.3M39.7 35.3L38.3 35.6L36.7 36.1L35.8 36.8L36.1 37.4L37.1 38.1L40.6 39L42.9 39.4L46.3 39.7L50 39.8L53.7 39.7L57.1 39.4L59.4 39L62.9 38.1L63.9 37.4L64.2 36.8L63.3 37.5L60.1 38.1L55.2 38.5L50 38.6L44.8 38.5L39.9 38.1L36.7 37.5L35.8 36.8M30.5 22.4L30.3 22.6L34.7 26.3L38.9 32.8L39.8 35.7L40.5 36.2L42.7 36.7L46.2 37L50 37.1L53.8 37L57.3 36.7L59.5 36.2L60.2 35.7L61.1 32.8L65.3 26.3L69.7 22.6L68.3 23.6L66.4 24L63.9 24.4L60.7 24.8L57.2 25L50 25.2L42.8 25L39.3 24.8L36.1 24.4L33.6 24L31.7 23.6L30.3 22.6M35.4 20.3L34.5 20.5M33.2 23L34.1 23.2L36.6 23.6L39.7 24L41 24M43.8 15.5L35.1 20.5M43.4 15.7L47.4 13L46 11.5L45.4 9.4L47.3 7.6L48.2 7.4L50 7L51.8 7.4L52.7 7.6L54.6 9.4L54.3 9.6L53.3 9.8L51.7 9.9L50 10L48.3 9.9L46.7 9.8L45.7 9.6L45.4 9.4M54.4 86.7L58.9 86.5M50 86.7L45.6 86.7M72.5 84.7L70.3 85.3L67.2 85.8L63.3 86.2M66.3 79.3L63.6 75.1L60.6 56.4L59.8 42.4M66.3 79.2L67.9 80.2L71.7 81.2L72.9 81.8L73.4 82.3L72.9 82.9L71.7 83.4L69.5 84L66.6 84.5L62.8 84.9L58.6 85.1L54.3 85.3L50 85.4L45.7 85.3L41.4 85.1L37.2 84.9L33.4 84.5L30.5 84L28.3 83.4L27.1 82.9L26.6 82.3M62.6 38.2L65.7 38.8L66.9 39.6M44.2 24.2L50 24.4L55.8 24.2M69.5 22.4L69.7 22.6M60.3 35.3L61.7 35.6L63.3 36.1L64.2 36.8M59 24L60.3 24L63.4 23.6L65.9 23.2L66.8 23M64.6 20.3L65.5 20.5M56.2 15.5L64.9 20.5M56.6 15.7L52.6 13L51.8 13.2L50 13.3L48.2 13.2L47.4 13M67.5 18.2L69 18.6L68.5 18.8L67.5 18.8L66.6 18.8M66.1 18.6L67.5 18.2M65.8 20.1L66.1 20.5L67.5 20.1L69 20.5L68.5 20.7M65.1 19.9L65.8 20.1M70 19.9L69 18.6M68.5 18.8L69.2 20.1L69 20.5L70 21.8M67.5 18.8L67.5 20.1M68.5 23.2L69 23.1M67.5 20.7L66.6 20.7M56.2 22L55.8 21.9M58.3 24.5L59 23.3L58.3 22M58.8 24.4L58.3 24.5L57.3 24.6M59.7 23.1L58.8 21.9M42.7 21.4L43.8 21.7L44.2 21.9L43.8 22M41.2 21.9L42.7 21.4M41.7 24.5L41.2 24.4M45.3 23.1L44.2 21.9M42.7 22L41.7 22M32.5 20.1L32.5 18.8L33.4 18.8L34.2 20.1L33.9 20.5L33.4 20.7M31 20.5L31.5 20.7L30.8 22L30 21.8M31.5 23.2L31 23.1M32.5 20.1L33.9 20.5L34.9 21.8M32.5 20.7L31.5 20.7M32.5 18.2L33.9 18.6L33.4 18.8M31 18.6L32.5 18.2M34.9 19.9L33.9 18.6M32.5 18.8L31.5 18.8M21.8 86.3L21.3 87L22.2 89.4L22.7 90L24.2 90.7L26.7 91.4L30.4 91.9L34.8 92.4L39.8 92.7L45 92.9L50 93L55 92.9L60.2 92.7L65.2 92.4L69.6 91.9L73.3 91.4L75.8 90.7L77.3 90L77.8 89.4L78.7 87L78.2 87.7L76.7 88.4L74 89.1L70.3 89.7L65.7 90.1L60.6 90.5L55.2 90.7L50 90.7L44.8 90.7L39.4 90.5L34.3 90.1L29.7 89.7L26 89.1L23.3 88.4L21.8 87.7L21.3 87M23.5 84.9L21.8 86.3M44.9 39.1L50 39.2L55.1 39.1L59.7 38.7L62.9 38.1M40.3 38.7L37.1 38.1M48.2 7.8L50 7.9L51.8 7.8L52.7 7.6M47.3 7.6L48.2 7.8M78.7 87L78.2 86.3L76.5 84.9M74.2 83.6L73.9 83L73.4 82.3M54 11.5L54.6 9.4M52.6 13L54 11.5'/></symbol><symbol id='hlr-R' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M23.5 81.4L23.8 83.8L25.6 85.1L31.1 86.4L39.6 87.3L55.7 87.5L63.3 87.1L71.2 86L74.8 84.9L76.1 84L76.4 79.5L75.2 78.6L72.4 78L72.7 76.2L71.5 75.3L67 73.8L67.9 68.4L67 38.2L69.1 37.8L71.2 36.1L70.9 35.4L68.8 33.9L67.6 33.7L67.6 33.3L68.2 33L68.5 32.2L70.3 30.4L72.1 25.9L72.4 16.5L71.8 15L67.6 15L67 16.5L67 20L64.8 19.8L64.8 13.5L63.6 12.9L58.4 12.4L55.4 12.6L54.8 13.1L54.8 18.9L45.4 18.9L45.4 13.3L43.6 12.4L36.6 12.9L35.1 13.5L35.1 19.8L34.1 20L32.9 20L32.6 15.2L31.7 14.8L28.7 14.8L28.1 15.2L28.1 26.7L28.7 27.4L29.6 30.2L30.8 31.3L31.1 32.2L31.7 32.4L32 33.3L32.6 33.5L31.1 33.9L29.3 35.2L29 36.3L30.8 37.8L33.2 38.2L32 61.5L32.3 70.8L33.2 73.6L27.5 76L27.5 78L25.3 78.4L24.7 79L23.8 79.3Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M63.7 15L63.7 14L64.6 13.9L64.9 13.7L64.9 14.7L64.9 18.4L64.3 17.9L64.1 17.7L63.2 17.6L62.2 17.6L60.7 17.6L58.6 17.8L56.8 17.9L55.7 18.1L55.3 18.3L55.6 18.4L56.4 18.5L56 19.1L56 20.1L56 25.2M55.1 18.5L55.1 14.4M64.7 18.2L64.7 14.9L64.6 13.9M68.5 22.8L68.5 17.8L68.5 16.8L69.7 16.9L70.9 16.8L70.9 17.8L70.9 22.9M67 22.2L67 22.2L67 17L67.4 15.5L67.5 15.2L67.9 15L68.6 14.8L69.7 14.8L70.8 14.8L71.5 15L71.9 15.2L72 15.5L71.9 15.9L71.5 16.1L70.8 16.2L69.7 16.3L68.6 16.2L67.9 16.1L67.5 15.9L67.4 15.5M69.7 22.8L69.7 17.8M59 25.1L61.2 25L64.6 24.6L64.9 24.4L64.9 19.3L64.9 18.4M54.7 24.7L54.7 19.7L54.7 18.8L55.3 18.3M55 24.9L55 19.9L55.1 19L56 19.1M44 25.2L44 20.1L44 19.1L43.6 18.5L44.4 18.4L44.7 18.3L44.3 18.1L43.2 17.9L41.4 17.8L39.3 17.6L37.8 17.6L36.8 17.6L35.9 17.7L35.7 17.9L35.1 18.4L35.1 14.7L35.1 13.7L35.7 13.2L35.9 13.4L36.8 13.5L37.8 13.5L39.3 13.4L41.4 13.3L43.2 13.1L44.3 13L44.7 12.8L44.4 12.6L43.6 12.5L42.5 12.5L41 12.6L38.9 12.7L37.1 12.9L36 13L35.7 13.2M41 25.1L38.8 25L35.4 24.6L35.1 24.4L35.1 19.3L35.1 18.4M45.3 24.7L45.3 19.7L45.3 18.8L45.3 14.2L45.3 13.3L44.7 12.8M45 24.9L45 19.9M29.1 22.9L29.1 17.8L29.1 16.8L30.3 16.9L31.5 16.8L31.5 17.8L31.5 22.8M33 22.2L33 22.2L33 17L32.6 15.5L32.5 15.9L32.1 16.1L31.4 16.2L30.3 16.3L29.2 16.2L28.5 16.1L28.1 15.9L28 15.5L28.1 15.2L28.5 15L29.2 14.8L30.3 14.8L31.4 14.8L32.1 15L32.5 15.2L32.6 15.5M30.3 22.8L30.3 17.8M44.9 18.5L44.9 14.4M36.3 14L35.4 13.9L35.3 14.9L35.3 18.2M27.4 77.9L25.3 78.5L24 79.2L23.5 80L23.9 83.6L24.4 84.3L25.7 85L28.1 85.7L31.5 86.4L35.7 86.9L40.4 87.2L45.3 87.4L50 87.5L54.7 87.4L59.6 87.2L64.3 86.9L68.5 86.4L71.9 85.7L74.3 85L75.6 84.3L76.1 83.6L76.5 80L76 80.7L74.7 81.4L72.2 82.1L68.7 82.7L64.5 83.3L59.7 83.6L54.9 83.8L50 83.9L45.1 83.8L40.3 83.6L35.5 83.3L31.3 82.7L27.8 82.1L25.3 81.4L24 80.7L23.5 80M32.7 74L29 75.2L27.8 75.9L27.3 76.5L27.8 77.1L29 77.7L31 78.3L34 78.9L37.6 79.3L41.6 79.6L45.9 79.8L50 79.9L54.1 79.8L58.4 79.6L62.4 79.3L66 78.9L69 78.3L71 77.7L72.2 77.1L72.7 76.5L72.2 75.9L71 75.2L67.3 74M32.5 33.6L31 34L29.6 35.1L31 36.3L32.9 36.8L35.5 37.3L38.8 37.7L42.5 38L50 38.2L57.5 38L61.2 37.7L64.5 37.3L67.1 36.8L69 36.3L70.4 35.1L69 34L67.5 33.6M33 20.1L34.9 19.7L35.1 19.7M35.1 20.8L34 21L33 21.8M45.3 18.9L50 18.8L54.7 18.9M45.3 19.6L50 19.4L54.7 19.6M33.2 38.3L32.7 50.3L32 64.5L32.5 71.3L33.2 73.4L31.8 74.8M41.1 25.1L41.7 25.2L50 25.5L58.3 25.2L58.9 25.1M35.1 24.2L34.9 24.2L32.1 23.7L29.2 23.4L28.5 22.8L28.2 22.8L27.6 22.2L27.6 23.3L28.1 26.6L29.7 30.2L33.1 34.3L34.3 35.2L38.1 36.1L43.8 36.6L50 36.8L56.2 36.6L61.9 36.1L65.7 35.2L66.9 34.3L70.3 30.2L71.9 26.6L72.4 23.3L72.4 22.2L72.4 17L72 15.5M35.1 23.2L34 22.9L32.9 22.1M64.9 24.2L65.1 24.2L67.9 23.7L70.8 23.4L71.5 22.8L71.8 22.8L72.4 22.2M64.9 23.2L66 22.9L67.1 22.1M54.7 24.4L50 24.5L45.3 24.4M72.6 77.9L74.7 78.5L76 79.2L76.5 80M66.8 38.3L67.3 50.3L68 64.5L67.5 71.3L66.8 73.4L65.7 74.4L61.9 75.2L56.2 75.8L50 75.9L43.8 75.8L38.1 75.2L34.3 74.4L33.2 73.4M68.2 74.8L66.8 73.4M64.9 19.7L65.1 19.7L67 20.1M64.9 20.8L66 21L67 21.8M54.7 22.8L50 22.7L45.3 22.8M59 12.6L61.1 12.7L62.9 12.9L64 13L64.3 13.2L64.1 13.4L63.2 13.5L62.2 13.5L60.7 13.4L58.6 13.3L56.8 13.1L55.7 13L55.3 12.8L55.6 12.6L56.4 12.5L57.5 12.5L59 12.6M64.9 13.7L64.3 13.2M54.7 13.3L54.7 14.2L54.7 18.8L55.1 19M55.3 12.8L54.7 13.3M70.9 16.8L70.8 16.2M62.9 18.2L61.1 18.4L59 18.5L57.5 18.6L56.4 18.5M64 18L64.3 17.9M41 18.5L38.9 18.4L37.1 18.2L36 18L35.7 17.9M42.5 18.6L43.6 18.5M44.9 19L45.3 18.8L44.7 18.3M44 19.1L44.9 19M27.6 17L27.6 22.2M28 15.5L27.6 17M31.5 16.8L31.4 16.2M35.4 13.9L35.1 13.7M31.2 80.4L34.1 81L37.7 81.4L41.7 81.7L45.9 81.9L50 81.9L54.1 81.9L58.3 81.7L62.3 81.4L65.9 81L68.8 80.4L70.9 79.8L72.1 79.2L72.5 78.6L72.7 76.5M29.1 79.8L27.9 79.2L27.5 78.6L27.3 76.5M28.9 35.9L29.3 36.6L30.8 37.7L32.7 38.3L35.4 38.8L38.1 39.2L43.8 39.7L50 39.9L56.2 39.7L61.9 39.2L64.6 38.8L61.3 39.1L57.8 38.8L50 39L42.2 38.8L38.7 39.1L35.4 38.8M29.6 35.1L28.9 35.9L30.3 37.1L32.7 38.3M32.9 36.8L30.3 37.1M42.2 38.8L38.8 37.7M42.5 39.4L50 39.7L57.5 39.4L61.3 39.1M38.7 39.1L42.5 39.4M31.3 25.1L34.2 25.6L37.7 26L41.7 25.2M29.2 23.4L31.3 25.1M61.2 37.7L57.8 38.8M69.7 37.1L71.1 35.9L70.7 36.6L69.2 37.7L67.3 38.3L64.6 38.8M67.1 36.8L69.7 37.1L67.3 38.3M62.3 26L65.8 25.6L68.7 25.1L70.8 23.4M58.3 25.2L62.3 26M71.1 35.9L70.4 35.1'/></symbol><symbol id='hlr-B' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M26.5 83.5L27 85.8L28.1 86.7L33.4 88L40.9 88.8L55.1 89L63.6 88.4L70.3 87.3L71.9 86.7L73 85.8L73.5 83.5L73.2 81.9L70 80.4L70 79.5L69.2 78.3L64.7 77L62 74.5L59.6 65.5L58.5 54.3L58.8 44.2L62.3 43.6L63.4 42.8L63.9 41.9L62.6 40.7L60.4 40.3L61 39.4L59.6 38.2L57.5 37.9L58 36.9L60.2 35.4L61.2 32.3L61.8 31.8L61.8 31L59.1 29.7L62 29.7L61.2 24.3L59.4 20.3L58.5 19.7L58.5 19.3L57.5 18.8L57.5 18.4L56.7 18L56.7 17.6L55.1 16.7L51.1 15.2L51.6 14L52.4 13.4L52.4 12.1L50.8 11L49.2 11L47.6 12.1L47.6 13.4L48.4 14L48.9 15.2L46.8 15.9L46.5 16.3L44.9 16.7L43.3 17.6L43.3 18L40.9 19.9L39.3 23.4L38.8 23.7L38.2 27.2L38.5 32.1L39.8 35.2L42 36.9L42.5 37.9L40.4 38.2L39 39.4L39.6 40.3L37.4 40.7L36.1 41.9L36.1 42.2L37.7 43.6L41.2 44.2L41.5 54.3L40.4 65.5L38 74.5L35.3 77L32.1 77.7L30.5 78.5L30 80.4L26.8 81.9Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M54.2 27.5L40.7 21.7L49.4 25.4L54.3 27.5M55.4 28L54.7 27.7M61.7 29.8L61.9 29.7L61.9 29.7L61.6 29.8L61.6 29.8M61.7 29.8L61.5 29.8L60.9 29.7L60.8 29.8L60.5 29.7M61.8 29.4L62 29.6L62 29.6L62 29.7L61.9 29.7L62 29.6L61.6 27.8L61.1 24.4L61 23.8L59 19.9L56 17.2L51.1 15.1M61.2 28.9L61.1 28.8L61.1 28.9L61.2 28.9L61.4 29.1L61.6 29.2L61.8 29.3L61.8 29.4L61.9 29.4L62 29.6M60.4 28.5L61.1 28.8L61.8 28.6L61.2 28.9M58.1 27.4L57.8 27.2L57.9 27.3L58.5 27.6L59.1 27.8L59.2 27.9L59.7 28.1L59.9 28.2L60.3 28.4L60.4 28.5L60.8 28.7L61.1 28.8M56.9 26.9L56.4 26.7L56.6 26.7L57.2 27L57.8 27.2M54.1 25.7L53.3 25.4L53.4 25.4L54.1 25.7L54.2 25.8L54.9 26L55 26L55.8 26.4L56.4 26.7L54.9 26L56.5 25.5L55 26M50.8 24.5L49.8 24.2L50.1 24.2L50.9 24.5L51.5 24.8L51.8 24.8L52.6 25.1L53.3 25.4L51.5 24.8M48.9 23.8L49.8 24.2L49.1 23.9L48.4 23.7L48.2 23.6L48.2 23.6M48.3 23.6L48.2 23.6L48.2 23.6M45.9 22.9L46.6 23.1L46.8 23.2L47.4 23.4L48.2 23.6L48.4 21.6L48.2 23.6M44.5 22.5L44 22.3L44.1 22.4L44.5 22.5L44.7 22.6L45.2 22.7L45.4 22.8L45.9 22.9L46.6 23.1M42 21.8L42.1 21.9L42.5 22L42.9 22.1L43.1 22.1L43.5 22.2L44 22.3L42.9 22.1L42.1 21.9L42 21.8L41.7 21.9L41.3 21.8L41 21.7L40.7 21.7L40.7 21.6L40.3 22.4L40 23.1L40.3 23.2L40.7 23.3L41 23.4L41.2 23.4L41.5 23.5L41.9 23.5L42.4 23.6L42.5 23.6L42.9 23.8L43.5 23.9L43.6 23.9L44 24.1L44.2 24.1L44.8 24.3L45 24.3L45.6 24.5L46.3 24.7L46.5 24.8L47.2 25.1L47.6 25.1M40.8 21.7L41.3 21.8M61.4 30.9L61.1 30.7L61 30.6L60.7 30.4L60.4 30.2L60.3 30.1L59.9 30.1L59.8 30L59.3 29.7L59.2 29.6L58.8 29.5L58.7 29.4L58.1 29.1L58 29.1L57.4 28.8L56.8 28.6L56.7 28.5L56 28.2L55.2 28L55.1 27.9L54.4 27.6L53.5 27.3L53.4 27.2L52.7 26.9L52.6 26.9L51.8 26.6L51.5 26.5L50.7 26.2L50 26L49.7 25.9L49.6 25.8L48.9 25.6L48.2 25.3L48.1 25.3L48 25.3L48 25.2L47.6 25.1M52.9 27L51.8 26.6L50.8 26.2M53.4 27.2L53.5 27.3M49.4 25.8L50 26L48.1 25.8L48.1 25.3M48.9 15.2L48.6 14.8L48.5 14.4L47.5 13.1L47.6 12.3L47.8 12.1L48.1 11.8M51.1 15.2L51.4 14.8L51.5 14.4L52.5 13.1L52.4 13.2M48.3 13.3L47.6 13.2L47.5 13.1M49.1 12.6L48.3 12.5L47.8 12.4L47.6 13.2L48.6 14.5M51.7 13.3L51 13.4L50 13.5L49 13.4M52.2 12.4L51.7 12.5L50.9 12.6L51 13.4M48.9 15.1L43.9 17.3L40.9 20L38.9 23.9L38.2 27.9L38.6 31.6L38.7 32.3L40 35.2L42.7 37.8L43.1 37.9M50.3 38.6L51.7 38.6L52.6 38.5M49.8 38.6L48.7 38.6L47.5 38.5M47.1 38.5L45.8 38.4L44.9 38.3M44.7 38.3L43.9 38.1L43.3 37.9M61.2 28.9L61.1 28.9M56.7 37.9L56.2 38.1L55.3 38.3M56.9 37.9L57.4 37.7L60.2 35.2L61.4 32.2L61.8 31.4L61.8 31.3L61.8 31.2L61.6 31.1L61.6 31.1L61.5 31L61.5 31L61.3 30.9L61.1 30.7L60.4 30.2L59.3 29.7L58.1 29.1L56.7 28.5M58.4 29.2L58.4 29.2L59.2 29.4L59.6 29.5L59.7 29.5L59.8 29.6L60 29.6L60.2 29.6L60.9 29.7M55.1 38.3L54.3 38.4L52.9 38.5M70.2 80.5L70.7 80.6L73.2 82L73.5 82.7L73 85.6L72.5 86.2L71.4 86.8L69.2 87.5L66.2 88L62.6 88.4L58.4 88.8L54.2 88.9L50 89L45.8 88.9L41.6 88.8L37.4 88.4L33.8 88L30.8 87.5L28.6 86.8L27.5 86.2L27 85.6L26.5 82.7L26.8 82L29.3 80.6L29.8 80.5M64.5 76.8L66.8 77.5L68.4 78L69.4 78.6L69.8 79.1L69.4 79.6L68.4 80.2L66.6 80.7L64 81.2L60.8 81.6L57.3 81.8L53.6 82L50 82L46.4 82L42.7 81.8L39.2 81.6L36 81.2L33.4 80.7L31.6 80.2L30.6 79.6L30.2 79.1L30.6 78.6L31.6 78L33.2 77.5L35.5 76.8M60.2 40.2L62.5 40.7L63.5 41.5L62.5 42.2L59.5 42.9L54.9 43.3L50 43.5L45.1 43.3L40.5 42.9L37.5 42.2L36.5 41.5L36.1 42.1L36.7 42.7L37.7 43.5L40.6 44.1L45.1 44.6L50 44.7L54.9 44.6L53.2 44.6L50 44.7L46.8 44.6L45.1 44.6M57.5 37.8L59.5 38.3L60.3 38.8L59.5 39.4L57.3 39.9L53.7 40.3L50 40.4L46.3 40.3L42.7 39.9L40.5 39.4L39.7 38.8L40.5 38.3L42.5 37.8M39.8 40.2L37.5 40.7L36.5 41.5M34.7 77.6L37.8 74.5L40.2 66.5L41.3 53.9L41.2 44.2M44.3 79.7L39.2 79.2L35.8 78.4M65.3 77.6L62.2 74.5L59.8 66.5L58.7 53.9L58.8 44.2M64.2 78.4L60.8 79.2L55.7 79.7M42.6 37.6L42.3 38.3L42.8 38.7L44.5 39.1L47.1 39.3L50 39.4L52.9 39.3L55.5 39.1L57.2 38.7L57.7 38.3L57.4 37.6M40 23.1L40.7 23.3L41.5 23.5L42.5 23.6L43.6 23.9L45 24.3L46.5 24.8L48.2 25.3M40.7 21.6L40 23.1M61.8 29.3L61.6 29.2M52.4 12.3L52.5 13.1M52.2 12.1L51.7 11.6L51.6 11.5L51 11.1L50.7 11L50 11L49.3 11L49 11.1L48.4 11.5L48.3 11.6L47.6 12.3M56.5 25.5L54.2 25.8M54.1 25.7L56.5 25.5M30.2 79.1L29.9 80L29.7 81.5L31.1 82.6L33 83.1L35.6 83.6L38.9 84L42.5 84.3L50 84.5L57.5 84.3L61.1 84L64.4 83.6L67 83.1L68.9 82.6L70.3 81.5L70.1 80L69.8 79.1M26.5 82.7L26.8 83.3L28.1 84L30.3 84.6L33.3 85.2L37.1 85.6L41.3 85.9L45.7 86.1L50 86.2L54.3 86.1L58.7 85.9L62.9 85.6L66.7 85.2L69.7 84.6L71.9 84L73.2 83.3L73.5 82.7M36.1 42.1L37.1 42.9L40.2 43.6L44.9 44.1L50 44.2L55.1 44.1L59.8 43.6L62.9 42.9L63.9 42.1L63.3 42.7L62.3 43.5L59.4 44.1L54.9 44.6M41.9 40.7L39.8 40.2L39 39.6L39.7 38.8M42.6 41L44.3 41.4L47.1 41.7L50 41.7L52.9 41.7L55.7 41.4L57.4 41L58.1 40.7L60.2 40.2L61 39.6L60.3 38.8M45.9 41.1L50 41.2L54.1 41.1L57.8 40.8L60.2 40.2M42.2 40.8L39.8 40.2M63.9 42.1L63.5 41.5'/></symbol><symbol id='hlr-N' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M21.2 35.8L22.4 38L23 38L24.8 39L27.6 39.3L30.6 38.6L34.2 37.4L34.5 37L38.1 36L38.4 35.6L40.8 35L41.1 34.6L43.5 33.8L44.1 33.8L44.4 34.8L45 45.7L43.5 52.1L42.9 57.1L40.2 67.5L38.1 68.1L34.8 68.5L33 69.3L32.7 70.1L35.7 74L35.4 75.8L34.2 76.2L33.6 76.8L30.3 77.8L29.4 79L29.4 80L25.7 81.6L25.1 84.2L25.7 84.6L26.3 86L29.1 87.2L33.3 88L46.2 89L57.6 89L64.9 88.6L73 87.6L76.6 86.6L77.5 86L78.1 84.6L78.7 84.2L78.4 82L76.3 80.6L74.5 80L74.5 79L73.6 77.8L70.3 76.8L69.7 76.2L68.5 75.8L68.2 74.4L71.2 69.7L70.3 68.9L67.3 68.3L67.3 67.9L68.2 67.5L69.4 63.7L69.7 54.7L69.1 48.3L68.5 46.9L67.9 42.1L63.7 26.4L62.5 24.2L64 22L63.1 20.8L62.5 20.6L62.2 19.8L61.6 19.6L61 18.4L59.7 17.6L59.1 17.6L57.9 16.6L57.3 16.6L57.3 15.6L55.2 11L54.3 13.2L54.3 15.6L53.4 15.8L52.8 16.4L50.7 16.4L47.4 15.6L43.2 16.2L42.3 16.8L42.3 17.2L40.8 18L40.5 18.8L39 19.8L39 20.2L37.2 21.2L37.2 21.6L35.4 22.6L35.4 23L33.6 24L33.6 24.4L31.8 25.4L31.8 25.8L30 26.8L30 27.2L28.2 28.2L28.2 28.6L22.7 32.4L21.5 34Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M23.4 37.2L23.4 37.2L23.4 37.2M22.7 36.4L23 36.4L24 36.5L24 37M24.3 36.5L24 36.5L24 36.2M23.2 36.1L23 36.4L23.4 37.2L23.5 37.2M45.9 24.1L45.9 24.1L46.9 24.2L46.9 24.5M45.9 24.2L45.9 24.1L45.9 24M47.2 24.1L46.9 24.2L46.9 23.8M57.2 20.2L57.2 20L56.9 17.4L56.1 14.7L55.7 13.4L55.1 12.3L54.7 13.4L54.5 14.5L54.2 17.2L54.3 17.7M55 20.1L54.9 20L54.7 17.4L54.7 14.7L54.8 13.4L55.1 12.3L55.3 13.5L55.4 14.8L55.8 17.5L56.1 20.1L56.2 20.9M57.4 17.7L57.3 17.2L56.4 14.5L55.8 13.4L55.1 12.3M55.3 12.7L55.3 12.2L55.1 11L54.7 12.1L54.5 13.3L54.2 15.6M54.7 13.3L54.8 12.2L55.1 11L55.7 12.2L56.1 13.4L56.6 15M57.4 16.4L57.3 16L56.4 13.3L55.8 12.1L55.1 11M67.1 68L67.3 67.8L68.4 65.1L68.9 57.7L68.3 49.8L66.7 41.7L63 27.4L61.9 24.5M60.7 26.5L61.2 27.7L62.2 31.8M54.4 15.6L53.9 15.7L53.5 15.8L52.5 16.4L52.8 17.1L53.7 18L54.7 18.9M52.5 16.4L51.1 16.4L47.1 15.6L44 16L43.5 16.1L41.3 17.7L39.5 19.6L35.3 22.9L27.1 29.2L23 32.3L21.6 34.2L21.2 35.3L22.1 37.8L24.8 39L25.3 39.1L27.3 39.2L30.5 38.6L36 36.6L44.2 33.6M57.3 17.8L57.7 18.1L59.5 19.5L61.3 20.8L62.6 21.8L63.5 22.2L63.8 22.1L63.2 23.3L62.6 24L63.7 27L67.6 41.4L69.1 49.5L69.7 57.5L69.1 64.9L67.9 67.7L67.1 68.1L67.1 69.4M57 16.2L60.6 18.2L63.5 21.5L63.8 22.1M39.9 20.4L41.8 18.6M36.8 24.9L45.5 18.9L44 17.1L43.5 16.1M61.9 22.8L62.9 23.3L61 25.3M59.7 22.9L60.6 23.5M58.7 28.4L58.8 29.1M59.5 22.6L58.8 22.8L56.5 23L53.4 23.1L52.1 23M39.6 69.2L42.7 57.5L45.1 44.5L44.2 33.7M29.2 80L28.6 80.2L27.3 80.9L25.8 81.7L25.4 82.4L25.1 83.8L26 85.4L26.5 86.1L27.9 86.7L30.3 87.4L33.6 87.9L37.7 88.4L42.4 88.7L47.2 88.9L51.9 89L56.6 88.9L61.4 88.7L66.1 88.4L70.2 87.9L73.6 87.4L76 86.7L77.3 86.1L77.8 85.4L78.8 83.8L78.4 82.4L78 83L76.6 83.7L74.1 84.4L70.7 85L66.5 85.4L61.7 85.8L56.7 86L51.9 86L47.1 86L42.2 85.8L37.4 85.4L33.1 85L29.8 84.4L27.3 83.7L25.8 83L25.4 82.4M40 67.7L39.3 67.8L35.8 68.4L34 68.9L33 69.4L32.7 69.9L34.5 72.6L35.6 74L36.6 74.9L40.4 75.6L45.9 76.2L51.9 76.3L57.9 76.2L63.5 75.6L67.2 74.9L68.3 74L69.4 72.6L70.8 70.4L71.2 69.9L70.4 71M25.6 84.4L25.1 83.8M32.9 81.2L30.9 80.7M43.6 82.4L39.5 82.2M35.3 75.7L32.9 76.9L31.2 77.5L30 78L29.7 78.6L30 79.2L31.2 79.7L33.3 80.3L36.2 80.8L39.8 81.2L43.7 81.5L47.8 81.6L51.9 81.7L56 81.6L60.1 81.5L64.1 81.2L67.7 80.8L70.6 80.3L72.6 79.7L73.8 79.2L74.2 78.6L73.8 78L72.6 77.5L70.9 76.9L68.5 75.7M51.9 87.5L56.9 87.4M64.3 82.2L60.2 82.4M73 80.7L70.9 81.2M74.6 80L75.3 80.2L76.6 80.9L78 81.7L78.4 82.4M67.1 68.2L68.1 68.4L69.9 68.9L70.8 69.4L71.2 69.9M29.7 78.6L29.3 79.5L29.1 81.1L30.6 82.3L32.8 82.8L35.7 83.3L39.4 83.7L43.5 84L51.9 84.3L60.4 84L64.4 83.7L68.2 83.3L71.1 82.8L73.2 82.3L74.8 81.1L72.6 81.6L70.6 82.2L67.7 82.7L64.1 83.1L60.1 83.3L51.9 84.3L43.7 83.3L39.8 83.1L36.2 82.7L33.3 82.2L31.2 81.6L29.1 81.1M35.3 76L35.6 74M36.5 76.8L40.3 77.6L45.8 78.1L51.9 78.3L58.1 78.1L63.6 77.6L67.3 76.8L68.5 76L68.3 74M35.8 71.3L38.3 71.8L41.3 72.1L44.8 72.4L48.4 72.5L51.9 72.5L55.4 72.5L59 72.4L62.5 72.1L65.5 71.8L68.1 71.3L69.9 70.9L70.8 70.4M34 70.9L33 70.4L32.7 69.9M74.2 78.6L74.6 79.5L74.8 81.1'/></symbol><symbol id='hlr-P' viewBox='0 0 100 100'><path style='fill:var(--pf);stroke:var(--po);stroke-width:var(--pw);vector-effect:non-scaling-stroke;stroke-linejoin:round' fill-rule='evenodd' d='M20.8 78.2L21.5 80.8L22.9 82.1L28.8 83.7L38.2 84.7L56.4 85L65.1 84.5L73.9 83.2L77.1 82.1L78.2 81.4L79.3 78L79 76.7L77.5 75.4L76.8 75.4L75.7 74.6L74.6 74.6L75 73.3L73.1 71.5L68.8 70.5L66.2 69.2L63.7 64.2L60.8 44.5L64.8 44.2L69.1 43.2L70.6 42.1L71 40.3L68 39L60.4 37.7L59.3 37.2L58.9 35.6L61.9 33.6L64.8 29.7L65.1 24.5L63.7 21.3L62.6 20.8L62.6 20.3L59.7 18.5L59.7 18L58.6 17.2L57.9 17.2L55.3 15.6L53.1 15.1L46.9 15.1L44.8 15.6L43.3 16.7L41.5 17.2L36.4 21.3L35.3 24.5L34.6 25L34.9 28.9L37.9 33.3L41.1 35.6L40.8 36.9L39.7 37.7L38.2 37.7L30.2 39.5L28.8 40.6L29.5 42.4L30.2 42.9L35.3 44.2L39.3 44.5L36 65.3L35.3 65.8L33.9 69.2L31.3 70.5L26.9 71.5L25.1 73.3L25.5 74.6L22.9 75.1L21.5 76.2Z'/><path style='fill:none;stroke:var(--pl);stroke-width:var(--plw);vector-effect:non-scaling-stroke;stroke-linecap:round;stroke-linejoin:round' d='M25.4 74.5L23.8 74.9L22.4 75.7L21.3 76.5L20.8 77.3L21.2 79.8L21.6 80.8L22.1 81.5L23.7 82.3L26.3 83.1L29.9 83.8L34.4 84.3L39.5 84.7L44.9 84.9L50 85L55.1 84.9L60.5 84.7L65.6 84.3L70.1 83.8L73.7 83.1L76.3 82.3L77.9 81.5L78.4 80.8L78.8 79.8L79.2 77.3L78.7 78.1L77.2 78.9L74.4 79.7L70.7 80.4L66 81L60.8 81.4L55.4 81.6L50 81.7L44.6 81.6L39.2 81.4L34 81L29.3 80.4L25.6 79.7L22.8 78.9L21.3 78.1L20.8 77.3M32.1 70.1L29.8 70.7L27.6 71.3L26.3 72L25.8 72.7L26.3 73.3L27.6 74L29.8 74.6L33 75.2L36.8 75.7L41.1 76L45.6 76.2L50 76.2L54.4 76.2L58.9 76L63.2 75.7L67 75.2L70.2 74.6L72.4 74L73.7 73.3L74.2 72.7L73.7 72L74.4 72.9L74.9 73.6L74.4 74.2L73.1 74.9L70.8 75.6L67.6 76.2L63.7 76.7L59.2 77L54.5 77.2L50 77.3L45.5 77.2L40.8 77L36.3 76.7L32.4 76.2L29.2 75.6L26.9 74.9L25.6 74.2L25.1 73.6L25.6 72.9L26.3 72M21.9 76.4L22.4 77.2L23.8 77.9M32 70.2L33.7 69.1M33.6 69.3L36 64.8L39.2 44.6M44.9 80.5L39.7 80.3M39.9 37.5L32.4 39L30.5 39.6L29.3 40.2L28.9 40.7L29.5 42L29.8 42.5L30.9 43.1L32.8 43.6L35.5 44.1L38.8 44.5L42.4 44.8L46.2 45L50 45L53.8 45L57.6 44.8L61.2 44.5L64.5 44.1L67.2 43.6L69.1 43.1L70.2 42.5L70.5 42L71.1 40.7L70.7 41.3L69.5 41.9L67.6 42.4L64.8 42.9L61.5 43.3L57.7 43.6L53.8 43.8L50 43.9L46.2 43.8L42.3 43.6L38.5 43.3L35.2 42.9L32.4 42.4L30.5 41.9L29.3 41.3L28.9 40.7M36.9 38.2L39.8 37.6L40.6 37.1M50 80.6L55.1 80.5L60.3 80.3M77.6 77.2L76.2 77.9M78.1 76.4L77.6 75.7L78.7 76.5L79.2 77.3M74.6 74.5L76.2 74.9L77.6 75.7M66.3 69.1L68 70.2M66.4 69.3L64 64.8L60.8 44.6M67.9 70.1L70.2 70.7L72.4 71.3L73.7 72M60.1 37.5L67.6 39L69.5 39.6L70.7 40.2L71.1 40.7M59.4 37.1L60.2 37.6M60.2 18.7L58.9 17.5L55.4 15.8L52.9 15.2L50 15L47.1 15.2L44.6 15.8L41.1 17.5L36.6 21.2L34.7 25.2L35.2 29.2L37.8 33L41 35.8L40.5 37.2L41.3 37.7L43.3 38.2L46.5 38.5L50 38.6L53.5 38.5L56.7 38.2L58.7 37.7L59.5 37.2L59 35.8L58.3 36.3L56.4 36.7L53.3 37L50 37.1L46.7 37L43.6 36.7L41.7 36.3L41 35.8M59.5 18.1L63.4 21.2L65.3 25.2L64.8 29.2L62.2 33L59 35.8M25.1 73.6L25.4 74.6L25.6 75.4L27.3 76.7L29.5 77.4L32.7 78L36.6 78.4L41 78.8L50 79L59 78.8L63.4 78.4L67.3 78L70.5 77.4L72.7 76.7L74.4 75.4L74.6 74.6L74.9 73.6M43.7 45L50 45.2L56.3 45L62.1 44.5L64.5 44.1M37.9 44.5L35.5 44.1'/></symbol></defs></svg>")

(defun cs-piece-svg (p &optional style)
  "Piece P drawn from *cs-hlr-symbols*: an inline <svg class='chess-g w|b'> holding a <use> of its
kind's symbol, sized by .chess-g or STYLE; named for a screen reader as the glyph was read."
  (let ((white (eq (cs-color p) :white)) (k (cs-kind-char p)))
    (format nil "<svg class='chess-g ~a' viewBox='0 0 100 100' role='img' aria-label='~a ~a'~@[ style='~a'~]><use href='#hlr-~a'/></svg>"
            (if white "w" "b") (if white "white" "black")
            (ecase k (#\K "king") (#\Q "queen") (#\R "rook") (#\B "bishop") (#\N "knight") (#\P "pawn"))
            style k)))

(defparameter *cs-btn* "padding:10px 16px;min-height:44px;font-size:15px;background:#2563eb;color:#fff;border-radius:8px;border:0;cursor:pointer;margin-right:8px"
  "The page's buttons: 44 px tall at least, a finger's width on a phone.")

(defvar *cs-names*
  (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t))
(defvar *cs-name-keys* nil)   ; remembered visitor keys, newest first

(defun cs-remember-name (key name)
  "Remember NAME for KEY; past 5,000 names the oldest goes first."
  (cs-with-lock
    (unless (nth-value 1 (gethash key *cs-names*)) (push key *cs-name-keys*))
    (setf (gethash key *cs-names*) name)
    (loop while (> (hash-table-count *cs-names*) *cs-max-names*)
          do (let ((old (car (last *cs-name-keys*))))
               (setf *cs-name-keys* (butlast *cs-name-keys*))
               (remhash old *cs-names*)))
    t))

(defun cs-holder-name (key) (and key (gethash key *cs-names*)))

(defparameter *cs-big-btn*
  "display:block;width:100%;max-width:420px;padding:18px 24px;font-size:22px;font-weight:bold;background:#2563eb;color:#fff;border:0;border-radius:10px;cursor:pointer")

(defparameter *cs-details-style*
  "margin:12px 0;border:1px solid #ddd;border-radius:8px;padding:10px 14px;background:#fff")

(defparameter *cs-landing-css*
  "#chess-hero{margin-bottom:8px}
#chess-hero .chess-title{font-size:clamp(28px,7vw,40px);font-weight:800;color:#111827;line-height:1.1;margin:4px 0 6px}
#chess-hero .chess-pitch{font-size:clamp(16px,4.2vw,19px);color:#374151;margin:0 0 6px;max-width:44rem}
#chess-hero .chess-live{font-size:14px;color:#047857;margin:0 0 12px}
#chess-hero .chess-cards{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,300px),1fr));gap:16px;margin:14px 0}
#chess-hero .chess-card{background:#fff;border:1px solid #e5e7eb;border-radius:12px;padding:16px;box-shadow:0 1px 2px rgba(0,0,0,.05)}
#chess-hero .chess-card h2{font-size:20px;font-weight:700;color:#111827;margin:0 0 10px}
#chess-hero .chess-note{font-size:14px;color:#4b5563;margin:10px 0 0}
#chess-hero details summary{cursor:pointer;font-size:15px;color:#1d4ed8;padding:10px 0;min-height:44px;box-sizing:border-box}
#chess-hero .chess-feature{margin:18px 0 8px;background:#fff;border:1px solid #e5e7eb;border-radius:12px;overflow:hidden}
#chess-hero .chess-feature img{display:block;width:100%;height:auto}
#chess-hero .chess-feature figcaption{padding:14px 16px;font-size:15px;color:#374151}
@media (min-width:800px){#chess-hero .chess-feature{display:grid;grid-template-columns:3fr 2fr;align-items:center}#chess-hero .chess-feature figcaption{padding:20px 24px;font-size:16px}}
#chess-hero .chess-free{font-size:14px;color:#4b5563;margin:12px 0 4px}
#chess-hero select,#chess-hero input[type=text]{min-height:44px;font-size:16px}
select,input[type=text],input[type=number]{min-height:44px;font-size:16px}
details>summary{padding:10px 0;min-height:44px;box-sizing:border-box}"
  "CSS for the landing (#chess-hero): two cards that stack on a phone, the 3D picture,
type sized to the screen; and for the whole page, fields, menus and the sections' toggles
44 px tall, fields with 16 px text (a phone does not zoom into them).")

(defparameter *cs-games-offer-seat* t
  "Boolean. Whether the Games list offers 'Take the open seat' on a table waiting for a second
player, beside Watch (Dave, 2026-11-28: 'Also open seats').")

(defparameter *cs-games-max-rows* 50 "Integer. The most rows the Games list shows.")
(defparameter *cs-games-idle-seconds* (* 30 60)
  "Integer. A game no one has moved in, and no one has looked at, for this long leaves the list
(the table itself is kept 24 hours, so a link to it still works).")
(defparameter *cs-games-finished-seconds* (* 10 60)
  "Integer. A finished game stays on the list this long after its last move.")
(defvar *cs-board-heals* 0
  "How many times a page's board was re-synced because its move buttons disagreed with the
table (public-21's heal-board!); for the diagnostics.")

(defparameter *cs-3d-watcher-cap* 100
  "Integer. Watchers of one table who may have its 3D board: each is a 3D page on the server
(about 0.5 MB on the server since public-18, when the page builds its own pieces; 11.7 MB
before), and its pieces load the watcher's browser and GPU; past this, a new watcher's 3D board
says it is busy and the flat board shows the game.  20 until public-18c, then 100.")

(defun cs-seat-label (seat)
  "Who sits in SEAT, for the Games list: the typed name, the computer and its strength, or nil."
  (let ((h (the-object seat holder)))
    (cond ((null h) nil)
          ((the-object seat computer-strength)
           (format nil "the computer (~a)" (cs-strength-name (the-object seat computer-strength))))
          (t (or (cs-holder-name h) (if (eq (the-object seat color) :white) "White" "Black"))))))

(defun cs-games (&optional (now (get-universal-time)))
  "The Games list: one plist a table worth showing, games in play first (the latest move first),
then tables waiting for a second player, then finished games; at most *cs-games-max-rows*."
  (let ((rows nil))
    (cs-with-lock
      (maphash
       (lambda (name tbl)
         (let* ((seats (list-elements (the-object tbl seats)))
                (w (cs-seat-label (first seats))) (b (cs-seat-label (second seats)))
                (status (the-object tbl game-status))
                (moves (length (the-object tbl game moves)))
                (looked (or (the-object tbl last-watched) 0))
                (moved (or (the-object tbl moved-at) looked))
                (both (and w b t))
                (kind (cond ((not (eq status :playing)) :finished) (both :playing) (t :waiting)))
                (fresh (case kind
                         (:finished (< (- now moved) *cs-games-finished-seconds*))
                         (t (< (- now (max moved looked)) *cs-games-idle-seconds*)))))
           (when (and fresh (or w b))
             (push (list :name name :white w :black b :kind kind :status status
                         :moves moves :turn (the-object tbl turn) :moved moved
                         :open (cond ((and (null w) b) :white) ((and w (null b)) :black)))
                   rows))))
       *cs-tables*))
    (let ((rank (lambda (r) (case (getf r :kind) (:playing 0) (:waiting 1) (t 2)))))
      (setq rows (sort rows (lambda (a b) (or (< (funcall rank a) (funcall rank b))
                                              (and (= (funcall rank a) (funcall rank b))
                                                   (> (getf a :moved) (getf b :moved))))))))
    (values (subseq rows 0 (min (length rows) *cs-games-max-rows*)) (length rows))))

(defun cs-ago (seconds)
  "SECONDS as 'just now', '4 min ago', '2 h ago'."
  (cond ((< seconds 60) "just now")
        ((< seconds 3600) (format nil "~d min ago" (floor seconds 60)))
        (t (format nil "~d h ago" (floor seconds 3600)))))

(defun cs-games-key (&optional (now (get-universal-time)))
  "What the Games list shows, as a string: the page redraws the list when it changes (and each
minute, for the times)."
  (format nil "~s" (mapcar (lambda (r) (list (getf r :name) (getf r :white) (getf r :black)
                                              (getf r :kind) (getf r :moves) (floor (- now (getf r :moved)) 60)))
                            (cs-games now))))

(defun cs-live-counts ()
  "(values people tables): people seen at a table in the last 30 seconds (their page
polls every 10), not the computer, and the tables they sit at."
  (let ((people 0) (tables 0))
    (cs-with-lock
      (maphash (lambda (k tbl)
                 (declare (ignore k))
                 (let ((here (count-if (lambda (s)
                                         (and (the-object s holder)
                                              (not (the-object s computer-strength))
                                              (null (the-object s (seat-state)))))
                                       (list-elements (the-object tbl seats)))))
                   (when (plusp here) (incf people here) (incf tables))))
               *cs-tables*))
    (values people tables)))

(defun cs-int (x)
  "A square index from a page call: an integer, or digits in a string; anything else nil."
  (cond ((integerp x) x)
        ((stringp x) (parse-integer x :junk-allowed t))
        (t nil)))

;;; public-23: the page's own scripts are Parenscript, compiled once at load.
(defvar *cs-ps-pretty* nil
  "True to compile the page's Parenscript laid out, for reading it (the served page has it compact).")

(defun cs-ps (form)
  "The page's Parenscript, compiled compact: the served page carries it on one line, as the
hand-written scripts were (a browser's own pretty-printer shows it laid out)."
  (let ((ps:*ps-print-pretty* *cs-ps-pretty*))
    (ps:ps* form)))

;;; Board handling in the browser: selecting and dragging are local, so they make no
;;; call and the page does not shade; only a finished move calls the server, by
;;; clicking that move's hidden button (one per legal move, written by the server).
(defparameter *cs-board-js*
  (cs-ps
   '((lambda ()
       (let ((sel nil) (down nil)
             (dot (ps:chain -string (from-char-code 9679)))
             (nb (ps:chain -string (from-char-code 160))))
         (defun sq (i)
           (ps:chain document (query-selector (+ ".chess-board td[data-sq='" i "']"))))
         (defun dests (i)
           (let* ((e (sq i)) (d (and e (ps:chain e (get-attribute "data-dests")))))
             (if d (ps:chain d (split " ")) (array))))
         (defun msg (tx)
           (let ((m (ps:chain document (get-element-by-id "chess-local-msg"))))
             (when m (setf (ps:@ m text-content) (or tx "")))))
         (defun clear ()
           (ps:chain document (query-selector-all ".chess-board td[data-sq]")
                     (for-each (lambda (td)
                                 (when (ps:chain td class-list (contains "chess-hl"))
                                   (ps:chain td class-list (remove "chess-hl"))
                                   (setf (ps:@ td style background) (ps:chain td (get-attribute "data-bg")))
                                   (unless (ps:chain td (get-attribute "data-p"))
                                     (setf (ps:@ td text-content) nb))))))
           (setf sel nil))
         (defun live ()
           (unless (eql sel nil)
             (let ((e (sq sel)))
               (when (or (not e) (not (ps:chain e class-list (contains "chess-hl"))))
                 (setf sel nil)))))
         (defun select (i)
           (clear)
           (setf sel i)
           (let ((e (sq i)))
             (ps:chain e class-list (add "chess-hl"))
             (setf (ps:@ e style background) "#f7ec6e"))
           (ps:chain (dests i)
                     (for-each (lambda (tt)
                                 (let ((x (sq tt)))
                                   (when x
                                     (ps:chain x class-list (add "chess-hl"))
                                     (if (ps:chain x (get-attribute "data-p"))
                                         (setf (ps:@ x style background) "#e9967a")
                                         (setf (ps:@ x text-content) dot))))))))
         ;; a move of our own: the piece goes over at once, and the page's hidden move button
         ;; is pressed; chessOwnPly tells look() not to slide our own move back at us
         (defun go-move (f tt)
           (let ((b (ps:chain document
                              (query-selector (+ ".chess-moves button[data-mv='" f "-" tt "']")))))
             (if (not b)
                 false
                 (let ((a (sq f)) (z (sq tt)))
                   (sweep)
                   (clear)
                   (when (and a z)
                     (let ((g (ps:chain a (query-selector ".chess-g"))))
                       (when g
                         (setf (ps:@ g style visibility) ""
                               (ps:@ z text-content) "")
                         (ps:chain z (append-child g))
                         (setf (ps:@ z style color) (ps:@ a style color)
                               (ps:@ z style text-shadow) (ps:@ a style text-shadow)
                               (ps:@ a text-content) nb))))
                   (ps:chain document (query-selector-all ".chess-board td[data-dests]")
                             (for-each (lambda (td) (ps:chain td (remove-attribute "data-dests")))))
                   (let ((tb (ps:chain document (query-selector "table.chess-board"))))
                     (setf (ps:@ window chess-own-ply)
                           (+ (if tb (parse-int (ps:chain tb (get-attribute "data-ply")) 10) -na-n) 1)))
                   (ps:chain b (click))
                   t))))
         (defun cell (el)
           (if (and el (ps:@ el closest)) (ps:chain el (closest ".chess-board td[data-sq]")) nil))
         (ps:chain
          document
          (add-event-listener
           "pointerdown"
           (lambda (e)
             (let ((td (cell (ps:@ e target))))
               (when td
                 (stop-anim)
                 (unless (and (not (eql (ps:@ e button) undefined)) (> (ps:@ e button) 0))
                   (live)
                   (msg "")
                   (let ((i (ps:chain td (get-attribute "data-sq"))))
                     (cond ((and (not (eql sel nil)) (not (eql sel i))
                                 (>= (ps:chain (dests sel) (index-of i)) 0))
                            (ps:chain e (prevent-default))
                            (go-move sel i))
                           ((ps:chain td (get-attribute "data-dests"))
                            (ps:chain e (prevent-default))
                            ;; public-28d: a press whose release never reached the page is ended
                            ;; first, so its drag copy does not stay on the board
                            (when down (end-press e t))
                            (let ((was (eql sel i)))
                              (select i)
                              (setf down (ps:create :sq i :x (ps:@ e client-x) :y (ps:@ e client-y)
                                                    :was was :ghost nil))))
                           (t
                            (let ((n (ps:chain td (closest ".chess-board") (get-attribute "data-note"))))
                              (when (and n (ps:chain td (get-attribute "data-p"))) (msg n)))
                            (clear))))))))))
         ;; a drag past 6 px lifts a ghost copy of the piece; the square's own glyph is hidden
         (ps:chain
          document
          (add-event-listener
           "pointermove"
           (lambda (e)
             ;; public-28d: a mouse that moves with no button held has lost its release
             (when (and down (eql (ps:@ e pointer-type) "mouse") (eql (ps:@ e buttons) 0))
               (end-press e t))
             (when down
               (let ((go-on t))
                 (unless (ps:@ down ghost)
                   (if (< (+ (abs (- (ps:@ e client-x) (ps:@ down x)))
                             (abs (- (ps:@ e client-y) (ps:@ down y))))
                          6)
                       (setf go-on false)
                       (let* ((td (sq (ps:@ down sq)))
                              (g (and td (ps:chain td (query-selector ".chess-g")))))
                         (if (not g)
                             (setf down nil go-on false)
                             (let ((h (ps:chain document (create-element "div"))))
                               ;; public-27: a copy of the piece's drawing (it was the glyph's text)
                               (ps:chain h (append-child (ps:chain g (clone-node t))))
                               (setf (ps:@ h class-name) "chess-drag"
                                     (ps:@ h first-element-child style visibility) "")
                               (setf (ps:@ h style css-text)
                                     (+ "position:fixed;pointer-events:none;z-index:9999;transform:translate(-50%,-50%) scale(1.15);font-size:"
                                        (ps:@ (get-computed-style td) font-size)
                                        ";color:" (ps:@ td style color)
                                        ";text-shadow:" (ps:@ td style text-shadow)))
                               (ps:chain document body (append-child h))
                               (setf (ps:@ down ghost) h
                                     (ps:@ g style visibility) "hidden"))))))
                 (when go-on
                   (ps:chain e (prevent-default))
                   (setf (ps:@ down ghost style left) (+ (ps:@ e client-x) "px")
                         (ps:@ down ghost style top) (+ (ps:@ e client-y) "px"))))))
           (ps:create :passive false)))
         ;; public-28d: no drag copy outlives its press.  A copy on the page with no press in hand
         ;; is a stray (a ghost piece left on the board: the user's report of 2026-12-01, a third
         ;; bishop); chess2d.strays counts those swept, for the diagnostics and the proofs
         (defun sweep ()
           (ps:chain document (query-selector-all ".chess-drag")
                     (for-each (lambda (h)
                                 (unless (and down (eql (ps:@ down ghost) h))
                                   (ps:chain h (remove))
                                   (when (ps:@ window chess2d) (incf (ps:@ window chess2d strays)))))))
           (unless down
             (ps:chain document (query-selector-all ".chess-board .chess-g")
                       (for-each (lambda (g)
                                   ;; a piece hidden with no press in hand, and not under a slide's copy
                                   (when (and (eql (ps:@ g style visibility) "hidden")
                                              (< (ps:chain hidden (index-of g)) 0))
                                     (setf (ps:@ g style visibility) "")))))))
         (defun end-press (e cancel)
           (when down
             (let ((d down))
               (setf down nil)
               ;; its own copy first, so the sweep counts only strays
               (when (ps:@ d ghost) (ps:chain d ghost (remove)))
               (sweep)
               (if (ps:@ d ghost)
                   (progn
                     (ps:chain d ghost (remove))
                     (let* ((s (sq (ps:@ d sq)))
                            (g (and s (ps:chain s (query-selector ".chess-g")))))
                       (when g (setf (ps:@ g style visibility) "")))
                     (unless cancel
                       (let* ((tt (cell (ps:chain document
                                                  (element-from-point (ps:@ e client-x) (ps:@ e client-y)))))
                              (ti (and tt (ps:chain tt (get-attribute "data-sq")))))
                         (when (and ti (not (eql ti (ps:@ d sq)))
                                    (>= (ps:chain (dests (ps:@ d sq)) (index-of ti)) 0))
                           (go-move (ps:@ d sq) ti)))))
                   (when (and (ps:@ d was) (not cancel)) (clear))))))
         (ps:chain document (add-event-listener "pointerup" (lambda (e) (end-press e false))))
         (ps:chain document (add-event-listener "pointercancel" (lambda (e) (end-press e t))))
         ;; public-28d: the window losing the focus mid-press (a dialog, another window) ends the press
         (ps:chain window (add-event-listener "blur" (lambda (e) (end-press e t))))
         (ps:chain document (add-event-listener "dragstart"
                                                (lambda (e)
                                                  (when (cell (ps:@ e target))
                                                    (ps:chain e (prevent-default))))))
         ;; an arriving move slides: the board as last seen, compared with the board now
         (let ((anim (setf (ps:@ window chess2d) (ps:create :anim false :runs 0 :hops 0 :strays 0)))
               (last-seen nil) (copies (array)) (hidden (array)) (anim-t nil) (lq false))
           (defun snap ()
             (let ((tb (ps:chain document (query-selector "table.chess-board"))))
               (if (not tb)
                   nil
                   (let ((o (ps:create :ply (ps:chain tb (get-attribute "data-ply")) :sq (ps:create))))
                     (ps:chain
                      tb (query-selector-all "td[data-sq]")
                      (for-each
                       (lambda (td)
                         (let ((k (or (ps:chain td (get-attribute "data-k")) ""))
                               (c (or (ps:chain td (get-attribute "data-c")) "")))
                           (when (and k c)
                             (let ((g (ps:chain td (query-selector ".chess-g"))))
                               (setf (aref (ps:@ o sq) (ps:chain td (get-attribute "data-sq")))
                                     (ps:create :p (+ c k) :t (if g (ps:@ g outer-h-t-m-l) "")
                                                :color (ps:@ td style color)
                                                :shadow (ps:@ td style text-shadow)))))))))
                     o))))
           (defun key-of (o)
             (if (not o)
                 ""
                 (let ((s (+ (ps:@ o ply) "|")))
                   (dotimes (i 64)
                     (let ((x (aref (ps:@ o sq) i)))
                       (setf s (+ s (if x (ps:@ x p) "..")))))
                   s)))
           (defun stop-anim ()
             (when anim-t (clear-timeout anim-t) (setf anim-t nil))
             (ps:chain copies (for-each (lambda (h) (ps:chain h (remove)))))
             (setf copies (array))
             (ps:chain hidden (for-each (lambda (g) (setf (ps:@ g style visibility) ""))))
             (setf hidden (array)
                   (ps:@ anim anim) false))
           (defun center (td)
             (let ((r (ps:chain td (get-bounding-client-rect))))
               (ps:create :x (+ (ps:@ r left) (/ (ps:@ r width) 2))
                          :y (+ (ps:@ r top) (/ (ps:@ r height) 2)))))
           (defun copy-at (td s fs)
             (let ((h (ps:chain document (create-element "div"))))
               ;; public-27: the piece's drawing as it was seen, shown even if it was hidden then
               (setf (ps:@ h class-name) "chess-anim"
                     (ps:@ h inner-h-t-m-l) (ps:@ s t))
               (let ((c (ps:@ h first-element-child)))
                 (when c (setf (ps:@ c style visibility) "")))
               (let ((p (center td)))
                 (setf (ps:@ h style css-text)
                       (+ "position:fixed;pointer-events:none;z-index:9999;transform:translate(-50%,-50%);left:"
                          (ps:@ p x) "px;top:" (ps:@ p y) "px;font-size:" fs
                          ";color:" (ps:@ s color) ";text-shadow:" (ps:@ s shadow))))
               (ps:chain document body (append-child h))
               (ps:chain copies (push h))
               h))
           ;; public-28c: a knight hops only when its straight route is blocked -- the two squares it
           ;; passes over, as the 3D board's knight-route has them -- in the position before the move
           (defun route-blocked2 (prev from to)
             (let* ((a (parse-int from 10)) (z (parse-int to 10))
                    (af (rem a 8)) (ar (floor (/ a 8))) (zf (rem z 8)) (zr (floor (/ z 8)))
                    (dx (- zf af)) (dy (- zr ar))
                    (qs (if (eql (abs dx) 2)
                            (let ((x (+ af (/ dx 2)))) (array (+ (* ar 8) x) (+ (* zr 8) x)))
                            (let ((y (+ ar (/ dy 2)))) (array (+ (* y 8) af) (+ (* y 8) zf))))))
               (ps:chain qs (some (lambda (q) (if (aref (ps:@ prev sq) q) t false))))))
           (defun dist (a b)
             (let ((a (+ a)) (b (+ b)))
               (+ (abs (- (rem a 8) (rem b 8)))
                  (abs (- (floor (/ a 8)) (floor (/ b 8)))))))
           (defun look ()
             (let ((now (snap)))
               (unless (eql (key-of now) (key-of last-seen))
                 (let ((prev last-seen)
                       (own (and (not (not now))
                                 (eql (parse-int (ps:@ now ply) 10) (ps:@ window chess-own-ply)))))
                   (setf last-seen now)
                   (stop-anim)
                   ;; public-28d: every new position clears any stray drag copy
                   (sweep)
                   ;; public-28: only on a flat board that shows: under the 3D board its cells
                   ;; measure 0,0, and the copies stood in the page's corner for the slide's 1.5 s
                   (when (and now prev (not own)
                              (let ((tb (ps:chain document (query-selector "table.chess-board"))))
                                (and tb (> (ps:@ (ps:chain tb (get-bounding-client-rect)) width) 0))))
                     (let ((pp (parse-int (ps:@ prev ply) 10))
                           (np (parse-int (ps:@ now ply) 10)))
                       (when (and (not (is-na-n pp)) (eql np (+ pp 1))
                                  (not (and (ps:@ window match-media)
                                            (ps:@ (ps:chain window (match-media "(prefers-reduced-motion: reduce)"))
                                                  matches))))
                         (let ((arrived (array)) (left (array)) (movers (array)))
                           (ps:for-in (k (ps:@ now sq))
                             (when (or (not (aref (ps:@ prev sq) k))
                                       (not (eql (ps:@ (aref (ps:@ prev sq) k) p) (ps:@ (aref (ps:@ now sq) k) p))))
                               (ps:chain arrived (push k))))
                           (ps:for-in (k (ps:@ prev sq))
                             (when (or (not (aref (ps:@ now sq) k))
                                       (not (eql (ps:@ (aref (ps:@ now sq) k) p) (ps:@ (aref (ps:@ prev sq) k) p))))
                               (ps:chain left (push k))))
                           (ps:chain
                            arrived
                            (for-each
                             (lambda (tt)
                               (let ((best -1) (bd 1000000000))
                                 (dotimes (j (ps:@ left length))
                                   (when (eql (ps:@ (aref (ps:@ prev sq) (aref left j)) p)
                                              (ps:@ (aref (ps:@ now sq) tt) p))
                                     (let ((d (dist (aref left j) tt)))
                                       (when (< d bd) (setf bd d best j)))))
                                 (when (>= best 0)
                                   (ps:chain movers
                                             (push (ps:create :from (aref (ps:chain left (splice best 1)) 0)
                                                              :to tt))))))))
                           (when (and (>= (ps:@ movers length) 1) (<= (ps:@ movers length) 2))
                             (incf (ps:@ anim runs))
                             (setf (ps:@ anim anim) t)
                             (ps:chain
                              movers
                              (for-each
                               (lambda (m)
                                 (let ((a (sq (ps:@ m from))) (z (sq (ps:@ m to))))
                                   (when (and a z)
                                     (let ((h (copy-at a (aref (ps:@ prev sq) (ps:@ m from))
                                                       (ps:@ (get-computed-style z) font-size)))
                                           (q (center z))
                                           (g (ps:chain z (query-selector ".chess-g"))))
                                       (when g
                                         (setf (ps:@ g style visibility) "hidden")
                                         (ps:chain hidden (push g)))
                                       (ps:chain h (get-bounding-client-rect))
                                       (setf (ps:@ h style transition) "left 1500ms ease-in-out,top 1500ms ease-in-out"
                                             (ps:@ h style left) (+ (ps:@ q x) "px")
                                             (ps:@ h style top) (+ (ps:@ q y) "px"))
                                       ;; public-28: a knight hops on the flat board too -- up and back
                                       ;; in size, seen from above -- as it jumps on the 3D board
                                       (when (and (ps:@ h animate)
                                                  (eql (ps:chain (ps:@ (aref (ps:@ prev sq) (ps:@ m from)) p) (char-at 1)) "N")
                                                  (route-blocked2 prev (ps:@ m from) (ps:@ m to)))
                                         (incf (ps:@ anim hops))
                                         (ps:chain h (animate (array (ps:create :transform "translate(-50%,-50%) scale(1)")
                                                                     (ps:create :transform "translate(-50%,-50%) scale(1.6)" :offset 0.5)
                                                                     (ps:create :transform "translate(-50%,-50%) scale(1)"))
                                                              (ps:create :duration 1500 :easing "ease-in-out"))))))))))
                             (ps:chain
                              left
                              (for-each
                               (lambda (f)
                                 (let ((a (sq f)))
                                   (when a
                                     (let ((h (copy-at a (aref (ps:@ prev sq) f)
                                                       (ps:@ (get-computed-style a) font-size))))
                                       (ps:chain h (get-bounding-client-rect))
                                       (setf (ps:@ h style transition) "opacity 1500ms ease-in-out"
                                             (ps:@ h style opacity) "0")))))))
                             (setf anim-t (set-timeout stop-anim 1500)))))))))))
           (defun ours (r)
             (if (not (eql (ps:@ r type) "childList"))
                 false
                 (let ((ns (ps:chain (array) slice (call (ps:@ r added-nodes))
                                     (concat (ps:chain (array) slice (call (ps:@ r removed-nodes)))))))
                   (and (> (ps:@ ns length) 0)
                        (ps:chain ns (every (lambda (n)
                                              (and (ps:@ n class-list)
                                                   (ps:chain n class-list (contains "chess-anim"))))))))))
           ;; the slide is set up in the observer itself, before the browser paints: deferred to a
           ;; later task, the new position was painted once first, the piece flashing on its new
           ;; square (public-16)
           (ps:try
            (ps:chain (ps:new (-mutation-observer
                               (lambda (rs)
                                 (unless (ps:chain rs (every ours))
                                   (look)
                                   (unless lq
                                     (setf lq t)
                                     (set-timeout (lambda () (setf lq false) (look)) 0))))))
                      (observe (ps:@ document body)
                               (ps:create "subtree" t "childList" t "attributes" t
                                          "attributeFilter" (array "data-k" "data-c" "data-ply"))))
            (:catch (e) (ps:chain console (warn "chess2d observer" e))))
           (look)))))))

;;; Check made plain (public-18b), the page's first script in Parenscript.  The flat board's
;;; table says which king is in check and which pieces give it (data-check, data-checkers,
;;; data-status); the server paints those squares.  This script does the rest: on a new move
;;; that gives check it plays a short chime (a third, lower note for mate) through WebAudio,
;;; unless the viewer turned the speaker button off (kept in localStorage; on by default; the
;;; audio starts at the viewer's first tap or key, as browsers require); and on the 3D board the
;;; checked king turns red, pulsing for 1.5 s and then steady, the checking pieces faintly so.
;;; window.chessCue is its state, for probes.
(defparameter *cs-speaker-on*
  "<svg width=\"22\" height=\"22\" viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\"><path d=\"M11 5 6 9H2v6h4l5 4z\" fill=\"currentColor\"/><path d=\"M15.5 8.5a5 5 0 0 1 0 7\"/><path d=\"M19 5a10 10 0 0 1 0 14\"/></svg>"
  "The speaker button's icon with the sound on.")

(defparameter *cs-speaker-off*
  "<svg width=\"22\" height=\"22\" viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\"><path d=\"M11 5 6 9H2v6h4l5 4z\" fill=\"currentColor\"/><path d=\"m16 9 6 6\"/><path d=\"m22 9-6 6\"/></svg>"
  "The speaker button's icon with the sound off.")

(defparameter *cs-sky-thumbs* "sky-thumbs.jpg"
  "One strip of the skies' thumbnails (public-21), 160 x 100 px each in *cs-skies* order (the
passthrough choice has none), for the menu's sky tiles; shown at 96 x 60.")

(defparameter *cs-menu-icon*
  "<svg width=\"24\" height=\"24\" viewBox=\"0 0 24 24\" aria-hidden=\"true\"><g fill=\"currentColor\"><rect x=\"3\" y=\"5\" width=\"4.5\" height=\"3\"/><rect x=\"12\" y=\"5\" width=\"4.5\" height=\"3\"/><rect x=\"7.5\" y=\"10.5\" width=\"4.5\" height=\"3\"/><rect x=\"16.5\" y=\"10.5\" width=\"4.5\" height=\"3\"/><rect x=\"3\" y=\"16\" width=\"4.5\" height=\"3\"/><rect x=\"12\" y=\"16\" width=\"4.5\" height=\"3\"/></g><g fill=\"none\" stroke=\"currentColor\" stroke-width=\"1\"><rect x=\"3\" y=\"5\" width=\"18\" height=\"3\"/><rect x=\"3\" y=\"10.5\" width=\"18\" height=\"3\"/><rect x=\"3\" y=\"16\" width=\"18\" height=\"3\"/></g></svg>"
  "The menu button's icon (public-21): three ranks of a board, which also read as a menu's bars.")

(defparameter *cs-layout-css*
  ":root{--sq:min(11.5vw,max(64px,calc((100vh - 150px)/8.4)))}
@media (min-width:900px){:root{--sq:max(64px,min(calc((100vw - 420px)/8.6),calc((100vh - 150px)/8.4)))}.chess-wrap{max-width:max(64rem,calc(var(--sq)*8.6 + 360px)) !important}}
.chess-g{display:block;width:var(--sq);height:var(--sq);margin:0 auto;overflow:visible}
.chess-g.w{--pf:#fff;--po:#111;--pl:#111;--pw:.9px;--plw:.9px}
.chess-g.b{--pf:#2b2b2b;--po:#111;--pl:#e8e8e8;--pw:.9px;--plw:.72px}
#chess-bar{display:flex;align-items:center;gap:8px;padding:8px;background:#fff;border:1px solid #e5e7eb;border-radius:12px;margin:8px 0;position:sticky;top:0;z-index:30}
.chess-icon{width:44px;height:44px;border:1px solid #d1d5db;border-radius:10px;background:#fff;color:#374151;display:inline-flex;align-items:center;justify-content:center;cursor:pointer;padding:0;flex:none}
#chess-status{flex:1;min-width:0;line-height:1.3}
#chess-status .chess-status-main{font-weight:700;margin-right:6px}
#chess-status .chess-status-sub{color:#4b5563;margin-right:6px}
.chess-check-note{display:inline-block;background:#dc2626;color:#fff;font-weight:700;padding:1px 10px;border-radius:999px;font-size:14px;line-height:1.5}
.chess-seg{display:inline-flex;border:1px solid #d1d5db;border-radius:10px;overflow:hidden;flex:none}
.chess-seg button{min-height:44px;min-width:52px;border:0;background:#fff;font:inherit;cursor:pointer;padding:0 10px}
.chess-seg button.on,.chess-row button.on{background:#1f2937;color:#fff}
.chess-offscreen{position:absolute;left:-10000px;top:auto;width:1px;height:1px;overflow:hidden}
#chess-layout{display:grid;grid-template-columns:minmax(0,1fr);gap:12px}
#chess-main{min-width:0}
#chess-menu{position:fixed;top:0;bottom:0;left:0;width:min(86vw,360px);background:#fff;z-index:50;transform:translateX(-105%);transition:transform .2s;overflow:auto;padding:10px;box-shadow:4px 0 20px rgba(0,0,0,.15)}
body.chess-menu-open #chess-menu{transform:none}
#chess-scrim{display:none;position:fixed;inset:0;background:rgba(0,0,0,.35);z-index:40}
body.chess-menu-open #chess-scrim{display:block}
@media (min-width:900px){#chess-layout{grid-template-columns:minmax(0,1fr) 320px;align-items:start}#chess-menu{position:sticky;top:76px;transform:none;width:auto;box-shadow:none;border:1px solid #e5e7eb;border-radius:12px;max-height:calc(100vh - 88px);z-index:1}#chess-menu-btn{display:none}#chess-scrim{display:none !important}}
.chess-group{border-bottom:1px solid #e5e7eb;padding:4px 0}
.chess-group>summary{min-height:44px;display:flex;align-items:center;font-weight:600;cursor:pointer}
.chess-row{display:flex;flex-wrap:wrap;gap:6px;margin:4px 0 8px}
.chess-row button{min-height:44px;padding:0 12px;border-radius:10px;border:1px solid #d1d5db;background:#fff;font:inherit;cursor:pointer}
.chess-label{font-size:12px;color:#6b7280;text-transform:uppercase;letter-spacing:.04em;margin:8px 0 2px}
.chess-tiles{display:grid;grid-template-columns:repeat(auto-fill,96px);gap:6px;margin:4px 0 8px}
.chess-tiles button{width:96px;height:60px;border-radius:8px;border:2px solid transparent;position:relative;cursor:pointer;padding:0;color:#fff;font-size:12px;text-align:left;background-size:1248px 60px;background-repeat:no-repeat}
.chess-tiles button span{position:absolute;left:4px;right:2px;bottom:2px;text-shadow:0 0 3px #000,0 0 2px #000;line-height:1.1}
.chess-tiles button.on{border-color:#2563eb;box-shadow:0 0 0 2px #2563eb}
.chess-moves-list td{padding:1px 10px 1px 0;font:13px ui-monospace,monospace}.chess-mn{color:#6b7280}
.chess-under p{margin:4px 0}
.chess-note{font-size:13px;color:#6b7280}
body:not(.chess-at) .chess-at-table{display:none}
body:not(.chess-3don) .chess-3d-only{display:none}"
  "The page's layout (public-21): the bar, the board column and the menu, a drawer under 900 px.
public-29: the board grows to fit the window, for everyone (the player's list, item 6: \"Board
larger\"): --sq, the square's side, from the window's width and height together, never under
today's 64 px where it was 64 px; the squares, the drawings, the slide and drag copies, the labels
and the 3D view's height follow it, and the page widens to hold the board beside the menu.")

;;; public-21: the menu, the bar and their buttons, in Parenscript.  Buttons with data-pick-for
;;; set the (hidden) menu they name and send its change, as a person choosing would; data-pick-
;;; check sets the 3D switch.  Every 400 ms the page's state shows on them (aria-pressed), and the
;;; body's classes say whether it is at a table (chess-at) and whether 3D is on (chess-3don).
;;; New game asks once: the first press arms it for 4 s.
(defparameter *cs-menu-js*
  (ps:ps*
   '((lambda ()
       (defun q (s) (ps:chain document (query-selector s)))
       (defun qa (s) (ps:chain document (query-selector-all s)))
       (defun cb3d () (q "#chess-3d-opts input[type=checkbox]"))
       (defun is-open () (ps:chain document body class-list (contains "chess-menu-open")))
       (defun set-open (on)
         (ps:chain document body class-list (toggle "chess-menu-open" on))
         (let ((b (q "#chess-menu-btn")))
           (when b (ps:chain b (set-attribute "aria-expanded" (if on "true" "false"))))))
       (defun press (b on)
         (ps:chain b class-list (toggle "on" on))
         (ps:chain b (set-attribute "aria-pressed" (if on "true" "false"))))
       (ps:chain document
                 (add-event-listener
                  "click"
                  (lambda (e)
                    (let ((el (ps:@ e target)))
                      (when (and el (ps:@ el closest))
                        (let ((mb (ps:chain el (closest "#chess-menu-btn")))
                              (sc (ps:chain el (closest "#chess-scrim")))
                              (pk (ps:chain el (closest "[data-pick-for]")))
                              (pc (ps:chain el (closest "[data-pick-check]"))))
                          (cond (mb (set-open (not (is-open))))
                                (sc (set-open false))
                                (pk (let ((s (q (ps:chain pk (get-attribute "data-pick-for"))))
                                          (v (ps:chain pk (get-attribute "data-pick-value"))))
                                      (when (and s (not (= (ps:@ s value) v)))
                                        (setf (ps:@ s value) v)
                                        (ps:chain s (dispatch-event (ps:new (-event "change" (ps:create :bubbles t))))))))
                                (pc (let ((c (cb3d)) (want (= (ps:chain pc (get-attribute "data-pick-check")) "1")))
                                      (when (and c (not (= (ps:@ c checked) want)))
                                        (ps:chain c (click))))))))))))
       (ps:chain document
                 (add-event-listener "keydown"
                                     (lambda (e) (when (and (= (ps:@ e key) "Escape") (is-open)) (set-open false)))))
       (defun sync ()
         (let ((c (cb3d)) (h (q "#chess-3d-size")))
           (ps:chain document body class-list (toggle "chess-at" (not (not (q "table.chess-board")))))
           (ps:chain document body class-list (toggle "chess-3don" (not (not (and c (ps:@ c checked))))))
           (ps:chain (qa "[data-pick-for]")
                     (for-each (lambda (b)
                                 (let ((s (q (ps:chain b (get-attribute "data-pick-for")))))
                                   (press b (not (not (and s (= (ps:@ s value) (ps:chain b (get-attribute "data-pick-value")))))))))))
           (ps:chain (qa "[data-pick-check]")
                     (for-each (lambda (b)
                                 (press b (not (not (and c (= (ps:@ c checked) (= (ps:chain b (get-attribute "data-pick-check")) "1")))))))))
           (let ((bt (q "[data-beat]")) (hl (q "#chess-heals")))
             (when (and bt hl) (setf (ps:@ hl text-content) (ps:chain bt (get-attribute "data-heals")))))
           (let ((cam (if h (ps:chain h (get-attribute "data-camera")) "")))
             (ps:chain (qa "button[data-camera]")
                       (for-each (lambda (b) (press b (= (ps:chain b (get-attribute "data-camera")) cam))))))))
       (sync)
       (set-interval sync 400)
       ;; Copy the table link: the table's own share link, as the waiting player's box gives it
       (setf (ps:@ window chess-copy-link)
             (lambda (btn)
               (let* ((tb (q "table.chess-board"))
                      (tn (and tb (ps:chain tb (get-attribute "data-table"))))
                      (l (and tn (ps:@ window chess-link-for) (ps:chain window (chess-link-for tn)))))
                 (when l
                   (ps:try (ps:chain navigator clipboard (write-text l)) (:catch (x) nil))
                   (when btn
                     (let ((old (ps:@ btn text-content)))
                       (setf (ps:@ btn text-content) "Copied")
                       (set-timeout (lambda () (setf (ps:@ btn text-content) old)) 2000)))))))
       ;; Start page: the app's own address, not this table (and not back here on return)
       (setf (ps:@ window chess-home)
             (lambda ()
               (ps:try (ps:chain local-storage (remove-item "chess-table")) (:catch (x) nil))
               (let ((l (if (ps:@ window chess-link-for) (ps:chain window (chess-link-for "x")) "")))
                 (setf (ps:@ location href) (ps:chain l (replace (ps:regex "/[?&]table=x$/") ""))))))
       ;; the first press arms a button (New game) for 4 s; the second goes ahead
       (setf (ps:@ window chess-arm)
             (lambda (btn label)
               (if (= (ps:@ btn dataset armed) "1")
                   (progn (setf (ps:@ btn dataset armed) "") t)
                   (let ((old (ps:@ btn text-content)))
                     (setf (ps:@ btn dataset armed) "1" (ps:@ btn text-content) label)
                     (set-timeout (lambda () (setf (ps:@ btn dataset armed) "" (ps:@ btn text-content) old)) 4000)
                     false)))))))
  "The menu, the bar and their buttons (public-21), written in Parenscript.")

(defparameter *cs-cue-js*
  (ps:ps*
   '((lambda ()
       (let ((store-key "chess-sound") (on t) (ctx nil) (last-key nil) (t0 0) (steady t)
             (marked (array)) (marked-nodes (array))
             (cue (ps:create :on t :check "" :checkers "" :ply "" :chimes 0 :marked 0)))
         (setf (ps:@ window chess-cue) cue)
         ;; public-28: whether the cue holds material M (the 3D opponent-move pulse leaves it alone)
         (setf (ps:@ cue holds) (lambda (m) (ps:chain marked (some (lambda (x) (= (ps:@ x m) m))))))
         (defun col (r g b) (ps:new ((ps:@ -x3-d -s-f-color) r g b)))
         ;; the speaker button
         (defun stored-on ()
           (ps:try (not (= (ps:chain local-storage (get-item store-key)) "off"))
                   (:catch (e) t)))
         (defun paint ()
           (let ((b (ps:chain document (get-element-by-id "chess-sound"))))
             (setf (ps:@ cue on) on)
             (when b
               (ps:chain b (set-attribute "data-sound" (if on "1" "0")))
               (ps:chain b (set-attribute "aria-pressed" (if on "true" "false")))
               (setf (ps:@ b title) (if on "Sound on" "Sound off")))))
         ;; the chime
         (defun audio ()
           (unless ctx
             (let ((ac (or (ps:@ window -audio-context) (ps:@ window webkit-audio-context))))
               (when ac (ps:try (setf ctx (ps:new (ac))) (:catch (e) (setf ctx nil))))))
           (when (and ctx (= (ps:@ ctx state) "suspended"))
             (ps:try (ps:chain ctx (resume)) (:catch (e) nil)))
           ctx)
         (defun tone (f at len)
           (let ((o (ps:chain ctx (create-oscillator)))
                 (g (ps:chain ctx (create-gain)))
                 (s (+ (ps:@ ctx current-time) at)))
             (setf (ps:@ o type) "triangle")
             (ps:chain o frequency (set-value-at-time f s))
             (ps:chain g gain (set-value-at-time 0.0001 s))
             (ps:chain g gain (exponential-ramp-to-value-at-time 0.25 (+ s 0.015)))
             (ps:chain g gain (exponential-ramp-to-value-at-time 0.0001 (+ s len)))
             (ps:chain o (connect g))
             (ps:chain g (connect (ps:@ ctx destination)))
             (ps:chain o (start s))
             (ps:chain o (stop (+ s len 0.05)))))
         (defun chime (mate)
           (when (and on (audio))
             (incf (ps:@ cue chimes))
             (setf (ps:@ cue audio) (ps:@ ctx state))
             (tone 784 0 0.18)
             (tone 1047 0.12 0.3)
             (when mate (tone 523 0.34 0.7))))
         ;; the 3D king and checkers: every Shape under the piece's node, its colors kept
         (defun attr (el n) (or (and el (ps:chain el (get-attribute n))) ""))
         (defun shapes (n out)
           (let ((ty (ps:chain n (get-node-type-name))))
             (cond ((= ty "Shape") (ps:chain out (push n)))
                   ((or (= ty "Transform") (= ty "Group"))
                    (dotimes (i (ps:@ n children length))
                      (shapes (aref (ps:@ n children) i) out)))))
           out)
         (defun unmark ()
           (ps:chain marked
                     (for-each (lambda (x)
                                 ;; public-24: a textured piece's base color is its material's chessBase
                                 ;; (white, or the cut's shade), set by the piece-texture script, perhaps
                                 ;; after this mark was made
                                 (ps:try (progn (setf (ps:@ x m diffuse-color)
                                                      (let ((b (ps:@ x m chess-base)))
                                                        (if b
                                                            (col (aref b 0) (aref b 1) (aref b 2))
                                                            (col (ps:@ x r) (ps:@ x g) (ps:@ x b)))))
                                                (setf (ps:@ x m emissive-color) (col 0 0 0)))
                                         (:catch (e) nil)))))
           (setf marked (array) marked-nodes (array)))
         (defun mark (n w)
           (ps:chain (shapes n (array))
                     (for-each (lambda (s)
                                 (let* ((m (ps:@ s appearance material)) (d (ps:@ m diffuse-color))
                                        (b (or (ps:@ m chess-base) (array (ps:@ d r) (ps:@ d g) (ps:@ d b)))))
                                   (ps:chain marked (push (ps:create :m m :r (aref b 0) :g (aref b 1) :b (aref b 2) :w w))))))))
         (defun glow (a)
           (ps:chain marked
                     (for-each (lambda (x)
                                 (let ((k (* a (ps:@ x w))) (j (- 1 (* a (ps:@ x w)))))
                                   (setf (ps:@ x m diffuse-color)
                                         (col (+ (* (ps:@ x r) j) (* 0.95 k)) (+ (* (ps:@ x g) j) (* 0.08 k)) (+ (* (ps:@ x b) j) (* 0.06 k))))
                                   (setf (ps:@ x m emissive-color) (col (* 0.6 k) 0 0)))))))
         (defun wanted ()
           (let ((st (ps:@ window chess3d)) (out (array)))
             (when (and st (ps:@ st node) (ps:@ cue check))
               (let ((k (ps:chain st (node (parse-int (ps:@ cue check) 10)))))
                 (when k (ps:chain out (push (ps:create :n k :w 1)))))
               (ps:chain (ps:@ cue checkers) (split " ")
                         (for-each (lambda (q)
                                     (when q
                                       (let ((n (ps:chain st (node (parse-int q 10)))))
                                         (when n (ps:chain out (push (ps:create :n n :w 0.4))))))))))
             out))
         (defun same (w)
           (and (= (ps:@ w length) (ps:@ marked-nodes length))
                (ps:chain w (every (lambda (x i) (= (ps:@ x n) (aref marked-nodes i)))))))
         ;; every 60 ms: a new position (chime when it is a later move giving check), then the marks
         (defun tick ()
           (let ((tb (ps:chain document (query-selector "table.chess-board"))))
             (if (not tb)
                 (setf last-key nil)
                 (let* ((ply (attr tb "data-ply")) (chk (attr tb "data-check"))
                        (cks (attr tb "data-checkers")) (key (+ ply "|" chk "|" cks)))
                   (unless (= key last-key)
                     (when (and last-key chk (> (parse-int ply 10) (parse-int (ps:@ cue ply) 10)))
                       (chime (= (attr tb "data-status") "mate")))
                     (setf last-key key t0 (ps:chain -date (now)) steady nil)
                     (setf (ps:@ cue ply) ply (ps:@ cue check) chk (ps:@ cue checkers) cks)))))
           (let ((w (wanted)))
             (unless (same w)
               (unmark)
               (ps:chain w (for-each (lambda (x) (mark (ps:@ x n) (ps:@ x w)) (ps:chain marked-nodes (push (ps:@ x n))))))
               (setf steady nil)))
           (setf (ps:@ cue marked) (ps:@ marked length))
           (when (> (ps:@ marked length) 0)
             (let ((age (/ (- (ps:chain -date (now)) t0) 1000)))
               (cond ((< age 1.5) (glow (+ 0.6 (* 0.4 (ps:chain -math (sin (* age 4 (ps:@ -math -p-i))))))))
                     ((not steady) (glow 0.6) (setf steady t))))))
         (setf on (stored-on))
         (paint)
         (ps:chain document
                   (add-event-listener "click"
                                       (lambda (e)
                                         (let ((b (and (ps:@ e target closest) (ps:chain e target (closest "#chess-sound")))))
                                           (when b
                                             (setf on (not on))
                                             (ps:try (ps:chain local-storage (set-item store-key (if on "on" "off")))
                                                     (:catch (x) nil))
                                             (paint)
                                             (when on (audio)))))))
         (ps:chain (array "pointerdown" "keydown")
                   (for-each (lambda (ty)
                               (ps:chain document (add-event-listener ty (lambda () (when on (audio))) t)))))
         (set-interval tick 60)))))
  "The check cue and the speaker button (public-18b), written in Parenscript.")

;;; The 3D park board in the browser.  Each piece node carries its own TouchSensor and
;;; PlaneSensor, made once per scene and only enabled or disabled after that; markers, the
;;; yellow pad, the lit square and the ghost are made once per scene under Switches.  Nothing
;;; is added to or removed from the scene while a press is handled.  A headset gets touch
;;; sensors only: click a piece, then click a marker.  A move is played by clicking the 2D
;;; board's hidden button, exactly as the 2D board does.
(defparameter *cs-3d-js*
  ;; public-26 (Parenscript stage 2): the whole script is Parenscript, in eight sections and the
  ;; furniture (public-25), compiled into one closure.  Only the closure's opening and closing
  ;; stay strings: the sections share its names, so they are compiled one by one and the closure
  ;; is wrapped round them here
  (concatenate
   'string
   "(function(){"
   ;; section 1: the state, the red error line, the WebXR wrappers, the headset frame rate
   (cs-ps
    '(progn
 (ps:var *sq* 600)
 ;; public-28: the knight's jump, 1.5 times the tallest piece (the king, 1,256 mm at park size)
 (ps:var *jump* 1884)
 (ps:var *key* "chess3d")
 (ps:var *vpid* nil)
 (ps:var st (setf (ps:@ window chess3d)
                  (ps:create proxies (array) selected nil markers (array) hover nil drag nil anim false
                             redraws 0 ghost false ghost-kinds 0
                             last-error "" earlier-error (or (ps:chain session-storage (get-item "chess-3d-error")) ""))))
 ;; public-15c: the red line shows this page's errors only.  One kept from an earlier page of the
 ;; same tab (sessionStorage) is shown in the diagnostics as that; on the Quest 3 a public-14
 ;; error, kept that way, read as public-15's own
 (defun show-err ()
   (let ((e (ps:chain document (get-element-by-id "chess-3d-error"))))
     (when e
       (if (ps:@ st last-error)
           (setf (ps:@ e text-content) (+ "Last 3D error: " (ps:@ st last-error))
                 (ps:@ e style display) "")
           (setf (ps:@ e text-content) ""
                 (ps:@ e style display) "none")))))
 (defun rec (x)
   (let ((m (if (and x (ps:@ x message)) (ps:@ x message) (-string x)))
         (sk (if (and x (ps:@ x stack)) (-string (ps:@ x stack)) "")))
     ;; X_ITE's own resize handler throws while a redrawn scene replaces the old canvas; the new
     ;; scene comes up regardless, so that one is not shown to the player (in-house, P4b)
     (if (and (ps:chain (ps:regex "/limitFramebufferSize/") (test sk)) (ps:chain (ps:regex "/x_ite/") (test sk)))
         (setf (ps:@ st xite-resize-errors) (+ (or (ps:@ st xite-resize-errors) 0) 1))
         (progn
           (setf (ps:@ st last-error) m
                 (ps:@ st last-stack) (ps:chain sk (slice 0 600)))
           ;; how often, and when (public-15: on a Quest 2 the frame-rate line kept a second with no frame)
           (setf (ps:@ st errors) (+ (or (ps:@ st errors) 0) 1)
                 (ps:@ st error-times) (or (ps:@ st error-times) (array)))
           (when (< (ps:@ st error-times length) 20)
             (ps:chain st error-times (push (/ (ps:chain -math (round (/ (ps:chain performance (now)) 100))) 10))))
           (ps:try (ps:chain session-storage (set-item "chess-3d-error" m))
                   (:catch (e)))
           (show-err)))))
 (ps:chain window (add-event-listener "error" (lambda (ev) (rec (or (ps:@ ev error) (ps:@ ev message))))))
 (ps:chain window (add-event-listener "unhandledrejection" (lambda (ev) (rec (ps:@ ev reason)))))
 (when (and (ps:@ window -x-r-session) (ps:@ -x-r-session prototype request-animation-frame)
            (not (ps:@ -x-r-session prototype chess3d-wrapped)))
   (ps:var raf-x (ps:@ -x-r-session prototype request-animation-frame))
   (setf (ps:@ -x-r-session prototype request-animation-frame)
         (lambda (cb)
           (let ((sess this))
             (ps:chain raf-x (call this (lambda (tt f)
                                          (ps:try (progn (xr-frame sess tt f) (cb tt f))
                                                  (:catch (e) (rec e) (throw e)))))))))
   (setf (ps:@ -x-r-session prototype chess3d-wrapped) t))
 ;; the reference space the session's last request resolved to; 'local' is tried as 'local-floor' first
 (ps:var *rs* nil)
 (ps:var floor false)
 (setf (ps:@ st floor) false (ps:@ st teleports) 0 (ps:@ st aim) nil (ps:@ st ring) false)
 (defun rs-got (s fl)
   (setf *rs* s floor fl (ps:@ st floor) fl)
   (ps:try (seat-tick) (:catch (e) (rec e)))
   s)
 (when (and (ps:@ navigator xr) (ps:@ navigator xr request-session) (not (ps:@ navigator xr chess3d-floor)))
   (ps:var rqs (ps:@ navigator xr request-session))
   (setf (ps:@ navigator xr request-session)
         (lambda (mode opts)
           (let ((self this) (o (ps:create)))
             (setf opts (or opts (ps:create)))
             (ps:for-in (k opts) (setf (aref o k) (aref opts k)))
             (let ((of (ps:chain (or (ps:@ o optional-features) (array)) (slice))))
               (when (< (ps:chain of (index-of "local-floor")) 0) (ps:chain of (push "local-floor")))
               (setf (ps:@ o optional-features) of))
             (ps:chain rqs (call self mode o)))))
   (setf (ps:@ navigator xr chess3d-floor) t))
 ;; fixed foveation on the session's layer (public-14): the Quest browser draws the edges of each
 ;; eye at lower resolution, its cheapest GPU saving; where the layer has no such field, nothing
 (setf (ps:@ st foveation) nil)
 (when (and (ps:@ window -x-r-web-g-l-layer) (not (ps:@ window -x-r-web-g-l-layer chess3d-fov)))
   (ps:var -x-l (ps:@ window -x-r-web-g-l-layer))
   (ps:var -x-w (lambda (s gl o)
                  (let ((l (ps:new (-x-l s gl o))))
                    (ps:try (if (ps:in "fixedFoveation" l)
                                (setf (ps:@ l fixed-foveation) 1
                                      (ps:@ st foveation) (ps:@ l fixed-foveation))
                                (setf (ps:@ st foveation) "none"))
                            (:catch (e) (setf (ps:@ st foveation) "error")))
                    l)))
   (setf (ps:@ -x-w prototype) (ps:@ -x-l prototype)
         (ps:@ -x-w chess3d-fov) t)
   (ps:try (setf (ps:@ -x-w get-native-framebuffer-scale-factor) (ps:@ -x-l get-native-framebuffer-scale-factor))
           (:catch (e)))
   (ps:try (setf (ps:@ window -x-r-web-g-l-layer) -x-w)
           (:catch (e))))
 (when (and (ps:@ window -x-r-session) (ps:@ -x-r-session prototype request-reference-space)
            (not (ps:@ -x-r-session prototype chess3d-r-s)))
   (ps:var rrs (ps:@ -x-r-session prototype request-reference-space))
   (setf (ps:@ -x-r-session prototype request-reference-space)
         (lambda (type)
           (let ((sess this) (args arguments))
             (if (eql type "local")
                 (ps:chain rrs (call sess "local-floor")
                           (then (lambda (s) (rs-got s t))
                                 (lambda ()
                                   (setf floor false (ps:@ st floor) false)
                                   (ps:chain rrs (apply sess args) (then (lambda (s) (rs-got s false)))))))
                 (ps:chain rrs (apply sess args) (then (lambda (s) (rs-got s floor))))))))
   (setf (ps:@ -x-r-session prototype chess3d-r-s) t))
 (if (eql (ps:@ document ready-state) "loading")
     (ps:chain document (add-event-listener "DOMContentLoaded" show-err))
     (show-err))
 ;; headset frame rate: whole seconds counted while a session stands, its first two skipped
 (ps:var *fps* nil)
 (ps:var was-x-r false)
 (setf (ps:@ st fps) nil)
 (defun show-fps (m)
   (let ((e (ps:chain document (get-element-by-id "chess-3d-fps"))))
     (when e
       (if m
           (setf (ps:@ e text-content) m (ps:@ e style display) "")
           (setf (ps:@ e text-content) "" (ps:@ e style display) "none")))))
 (defun show-fps-saved ()
   (let ((m ""))
     (ps:try (setf m (or (ps:chain session-storage (get-item "chess-3d-fps")) ""))
             (:catch (e)))
     (show-fps m)))
 (if (eql (ps:@ document ready-state) "loading")
     (ps:chain document (add-event-listener "DOMContentLoaded" show-fps-saved))
     (show-fps-saved))
 (defun fps-count (sess tt)
   (when (or (not *fps*) (not (eql (ps:@ *fps* sess) sess)))
     (setf *fps* (ps:create sess sess t0 tt sec nil n 0 counts (array))))
   (let ((u (- tt (ps:@ *fps* t0) 2000)))
     ;; an early return, so the test reads u<0 as the string's did (unless would emit u>=0)
     (when (< u 0) (return-from fps-count))
     (let ((s (floor (/ u 1000))))
       (when (eql (ps:@ *fps* sec) nil)
         (setf (ps:@ *fps* sec) s (ps:@ *fps* n) 0))
       (unless (eql s (ps:@ *fps* sec))
         (ps:chain *fps* counts (push (ps:@ *fps* n)))
         (do ((k (+ (ps:@ *fps* sec) 1) (+ k 1))) ((>= k s))
           (ps:chain *fps* counts (push 0)))
         (setf (ps:@ *fps* sec) s (ps:@ *fps* n) 0))
       (incf (ps:@ *fps* n)))))
 (defun fps-end ()
   (let ((f *fps*))
     (setf *fps* nil)
     (unless (or (not f) (< (ps:@ f counts length) 3))
       (let ((c (ps:@ f counts)) (sum 0) (w -infinity))
         (ps:chain c (for-each (lambda (x) (incf sum x) (when (< x w) (setf w x)))))
         (let ((a (ps:chain -math (round (/ sum (ps:@ c length)))))
               (ww (ps:chain -math (round w))))
           (setf (ps:@ st fps) (ps:create avg a worst ww secs (ps:@ c length)))
           (let ((m (+ "Headset frame rate: average " a ", worst second " ww ", over " (ps:@ c length)
                       " s (" (if (is-table) "table-top" "park") ")")))
             (ps:try (ps:chain session-storage (set-item "chess-3d-fps" m))
                     (:catch (e)))
             (show-fps m)))))))
 (defun fps-tick ()
   (let ((on (xr-on)))
     (when (and was-x-r (not on)) (fps-end))
     (setf was-x-r on)))
 (defun xr-on ()
   (let ((g (ps:@ window -g-w-l_-x-i-t-e)))
     (if (and g (ps:@ g active)) t false)))
 ))
   ;; section 2: the piece state, the board from the page, reconcile and the slide
   (cs-ps
    '(progn
 ;; per scene: the piece entries {n,k,c,out,ts,ps}, the Switch-held UI, the press in hand
 (ps:var entries (array))
 (ps:var *ui* nil)
 (ps:var press nil)
 (ps:var dragged false)
 (ps:var pending-gone (array))
 (ps:var *vs* nil)
 (ps:var *pm* nil)
 (ps:var *ps* nil)
 (ps:var *pd* nil)
 (ps:var *pw* nil)
 (ps:var -p-cont nil)
 (ps:var kept (array))
 (ps:var anim-job nil)
 (ps:var asked false)
 (ps:var last-ply nil)
 (setf (ps:@ st anim-ms) 0)
 (defun ch-of (e)
   (if e (if (eql (ps:@ e c) "w") (ps:@ e k) (ps:chain e k (to-lower-case))) "."))
 (setf (ps:@ st pieces)
       (lambda ()
         (let ((s ""))
           (dotimes (i 64) (setf s (+ s (ch-of (and *pm* (aref *pm* i))))))
           s)))
 (defun wanted ()
   (let ((o (array)))
     (dotimes (i 64) (ps:chain o (push ".")))
     (ps:chain document (query-selector-all ".chess-board td[data-sq]")
               (for-each (lambda (td)
                           (let ((i (parse-int (ps:chain td (get-attribute "data-sq")) 10))
                                 (k (or (ps:chain td (get-attribute "data-k")) ""))
                                 (c (or (ps:chain td (get-attribute "data-c")) "")))
                             (when (and (>= i 0) (< i 64) k c)
                               (setf (aref o i) (if (eql c "w") (ps:chain k (to-upper-case)) (ps:chain k (to-lower-case)))))))))
     (ps:chain o (join ""))))
 (defun info ()
   (let ((o (ps:create)))
     (ps:chain document (query-selector-all ".chess-board td[data-sq]")
               (for-each (lambda (td)
                           (let ((i (parse-int (ps:chain td (get-attribute "data-sq")) 10))
                                 (d (ps:chain td (get-attribute "data-dests"))))
                             (setf (aref o i)
                                   (ps:create dests (if d (ps:chain d (split " ") (filter -boolean) (map -number)) (array))
                                              piece (if (ps:chain td (get-attribute "data-p")) t false)))))))
     o))
 (defun sq-x (i) (* (- (rem i 8) 3.5) *sq*))
 (defun sq-y (i) (* (- (floor (/ i 8)) 3.5) *sq*))
 (defun sq-at (x y)
   (let ((f (floor (+ (/ x *sq*) 4))) (r (floor (+ (/ y *sq*) 4))))
     (if (and (>= f 0) (< f 8) (>= r 0) (< r 8)) (+ (* r 8) f) nil)))
 (defun vec (x y z) (ps:new (ps:chain -x3-d (-s-f-vec3f x y z))))
 (defun col (r g b) (ps:new (ps:chain -x3-d (-s-f-color r g b))))
 (defun place (e i) (setf (ps:@ e n translation) (vec (sq-x i) (sq-y i) 0)))
 (defun set-sw (s on)
   (let ((w (if on 0 -1)))
     (unless (eql (ps:@ s which-choice) w) (setf (ps:@ s which-choice) w))))
 (defun unhook (e)
   (ps:try (let ((c (ps:@ -p-cont children)))
             (do ((j (- (ps:@ c length) 1) (- j 1))) ((< j 0))
               (when (eql (aref c j) (ps:@ e n))
                 (ps:chain c (splice j 1))
                 (break))))
           (:catch (x) (rec x)))
   (setf (ps:@ e out) t))
 (defun take-out (e) (unhook e) (ps:chain kept (push e)))
 (defun finish ()
   (when anim-job
     (let ((a anim-job))
       (setf anim-job nil (ps:@ st anim) false)
       (ps:chain a moves (for-each (lambda (m) (place (ps:@ m e) (ps:@ m to)))))
       (ps:chain a gone (for-each (lambda (e) (if press (ps:chain pending-gone (push e)) (take-out e))))))))
 ;; public-28b: the next frame, from the headset session while one runs (the Quest does not call
 ;; the window's animation frames during a session, so a slide stood still there and the piece
 ;; appeared at the end), else the window's; xr-frame runs the queue with the session frame's time
 (ps:var frame-q (array))
 ;; for probes: the slide's steps run and its last u; callbacks the session's frames ran, and their last time
 (setf (ps:@ st knight-jump) nil (ps:@ st anim-steps) 0 (ps:@ st anim-z) 0 (ps:@ st anim-u) 0 (ps:@ st frame-q-runs) 0 (ps:@ st frame-tm) nil)
 (defun next-frame (g)
   (if (and lm-sess (xr-on)) (ps:chain frame-q (push g)) (request-animation-frame g)))
 ;; public-28c (Dave: "if there are no pieces for the knight to jump over, it shouldn't jump - it
 ;; can just slide"): a knight's slide goes straight from its square to its landing square, over two
 ;; squares -- the one next to its start along the long leg, and the one beside that on the landing
 ;; square's file or rank (g1-f3: g2 and f2).  It jumps when either holds a piece, else it slides
 (defun knight-route (f tt)
   (let* ((ff (rem f 8)) (fr (floor (/ f 8))) (tf (rem tt 8)) (tr (floor (/ tt 8)))
          (dx (- tf ff)) (dy (- tr fr)))
     (if (eql (abs dx) 2)
         (let ((x (+ ff (/ dx 2)))) (array (+ (* fr 8) x) (+ (* tr 8) x)))
         (let ((y (+ fr (/ dy 2)))) (array (+ (* y 8) ff) (+ (* y 8) tf))))))
 (defun route-blocked (f tt)
   (ps:chain (knight-route f tt) (some (lambda (q) (if (and *pm* (aref *pm* q)) t false)))))
 (defun animate (moves gone ms)
   (let ((job (ps:create moves moves gone gone)) (t0 nil))
     (setf anim-job job (ps:@ st anim) t (ps:@ st anim-ms) ms)
     (defun step (ts)
       (when (eql anim-job job)
         (when (eql t0 nil) (setf t0 ts))
         (incf (ps:@ st anim-steps))
         (setf (ps:@ st anim-u) (/ (- ts t0) ms))
         (let ((u (min 1 (/ (- ts t0) ms))))
           (ps:chain moves (for-each (lambda (m)
                                       (let ((fx (sq-x (ps:@ m from))) (fy (sq-y (ps:@ m from)))
                                             (tx (sq-x (ps:@ m to))) (ty (sq-y (ps:@ m to))))
                                         ;; public-28: the knight jumps -- up fast, across, down -- clearing the
                                         ;; tallest piece (*jump*); the others slide along the board
                                         (setf (ps:@ m e n translation)
                                               (if (ps:@ m jump)
                                                   (let ((s (* u u (- 3 (* 2 u)))) (z (* *jump* (sin (* pi u)))))
                                                     ;; for probes: the highest the jump set
                                                     (when (> z (ps:@ st anim-z)) (setf (ps:@ st anim-z) z))
                                                     (vec (+ fx (* (- tx fx) s)) (+ fy (* (- ty fy) s)) z))
                                                   (vec (+ fx (* (- tx fx) u)) (+ fy (* (- ty fy) u)) 0)))))))
           (if (< u 1) (next-frame step) (finish)))))
     (next-frame step)
     (set-timeout (lambda () (when (eql anim-job job) (finish))) (+ ms 300))))
 (defun reconcile (w may-anim)
   (finish)
   (let ((movers (array)) (needs (array)) (moves (array)))
     (dotimes (i 64)
       (let ((e (aref *pm* i)))
         (unless (and e (eql (ch-of e) (aref w i)))
           (when e
             (ps:chain movers (push (ps:create e e from i)))
             (setf (aref *pm* i) nil))
           (unless (eql (aref w i) ".") (ps:chain needs (push i))))))
     (setf needs (ps:chain needs
                           (filter (lambda (tt)
                                     (let ((best -1) (bd 1000000000))
                                       (dotimes (j (ps:@ movers length))
                                         (when (eql (ch-of (ps:@ (aref movers j) e)) (aref w tt))
                                           (let* ((f (ps:@ (aref movers j) from))
                                                  (d (+ (abs (- (rem f 8) (rem tt 8))) (abs (- (floor (/ f 8)) (floor (/ tt 8)))))))
                                             (when (< d bd) (setf bd d best j)))))
                                       (if (< best 0)
                                           t
                                           (let ((m (aref (ps:chain movers (splice best 1)) 0)))
                                             (setf (aref *pm* tt) (ps:@ m e))
                                             (ps:chain moves (push (ps:create e (ps:@ m e) from (ps:@ m from) to tt)))
                                             false)))))))
     (let* ((gone (ps:chain movers (map (lambda (m) (ps:@ m e)))))
            (anim (and may-anim (>= (ps:@ moves length) 1) (<= (ps:@ moves length) 2)
                       (not (and (ps:@ window match-media)
                                 (ps:@ (ps:chain window (match-media "(prefers-reduced-motion: reduce)")) matches))))))
       (unless anim
         (ps:chain moves (for-each (lambda (m) (place (ps:@ m e) (ps:@ m to)))))
         (ps:chain gone (for-each take-out)))
       ;; a piece wanted and not moved there: one kept from earlier (taken, or undone), else a new one
       (setf needs (ps:chain needs
                             (filter (lambda (tt)
                                       (let ((e nil))
                                         (dotimes (j (ps:@ kept length))
                                           (when (eql (ch-of (aref kept j)) (aref w tt))
                                             (setf e (aref (ps:chain kept (splice j 1)) 0))
                                             (break)))
                                         (unless e
                                           (let* ((q (aref w tt)) (kk (ps:chain q (to-upper-case))))
                                             (setf e (build *ps* kk (if (eql q kk) "w" "b")))))
                                         (if (not e)
                                             t
                                             (progn
                                               (place e tt)
                                               (ps:try (ps:chain -p-cont children (push (ps:@ e n)))
                                                       (:catch (x) (rec x)))
                                               (setf (ps:@ e out) false (aref *pm* tt) e)
                                               false)))))))
       (when anim
         (let* ((tbp (ps:chain document (query-selector "table.chess-board")))
                (own (and tbp (eql (parse-int (ps:chain tbp (get-attribute "data-ply")) 10) (ps:@ window chess-own-ply)))))
           ;; public-28c: a knight jumps only when its straight route is blocked (knight-route)
           (ps:chain moves (for-each (lambda (m)
                                       (setf (ps:@ m jump) (and (eql (ps:@ m e k) "N") (route-blocked (ps:@ m from) (ps:@ m to))))
                                       (when (eql (ps:@ m e k) "N") (setf (ps:@ st knight-jump) (ps:@ m jump))))))
           ;; public-28: one's own knight jumps in 0.8 s (a 1.9 m arc in 0.4 s is a blink); a slide 0.4 s
           (animate moves gone (cond ((not own) 1500)
                                     ((ps:chain moves (some (lambda (m) (ps:@ m jump)))) 800)
                                     (t 400)))))
       (setf (ps:@ st unbuilt) (ps:@ needs length)))))
 ))
   ;; section 3: the pieces built from the mesh files, the probes, a move from the board, the drag
   (cs-ps
    '(progn
 ;; public-18: the page builds the pieces.  The size heading's data-pieces holds the addresses of
 ;; the fine and the coarse meshes (cs-piece-json: per kind, its groups' points, normals and
 ;; triangles, White's way, at park size), data-detail which one; fetched once 3D is shown, then
 ;; every piece is made here, with nodes of its own (X_ITE's pointer sensors do not answer for a
 ;; USE of another piece's geometry), Black's turned half a turn.  The pool keeps taken and undone
 ;; pieces, so nothing asks the server for the scene again
 (ps:var *mesh* (ps:create))
 (ps:var *pmesh* nil)
 (setf (ps:@ st meshes) "" (ps:@ st built) 0 (ps:@ st unbuilt) 0)
 (defun piece-src ()
   (let ((h (ps:chain document (get-element-by-id "chess-3d-size"))))
     (if (not h)
         nil
         (let ((a (ps:chain (or (ps:chain h (get-attribute "data-pieces")) "") (split " ") (filter -boolean))))
           (if (not (eql (ps:@ a length) 2))
               nil
               (let ((d (if (eql (ps:chain h (get-attribute "data-detail")) "coarse") 1 0)))
                 (ps:create detail (if d "coarse" "fine") url (aref a d))))))))
 (defun meshes (src)
   (let ((m (aref *mesh* (ps:@ src url))))
     (cond ((and m (ps:@ m j)) m)
           ((and m (or (ps:@ m asking) (< (- (ps:chain -date (now)) (ps:@ m failed)) 10000))) nil)
           (t
            (setf m (setf (aref *mesh* (ps:@ src url)) (ps:create asking t failed 0 j nil kinds (ps:create)))
                  (ps:@ st meshes) (+ "asked " (ps:@ src detail)))
            (ps:chain (fetch (ps:@ src url) (ps:create credentials "same-origin"))
                      (then (lambda (r)
                              (unless (ps:@ r ok)
                                (throw (ps:new (-error (+ "3D pieces: " (ps:@ r status) " for " (ps:@ src detail))))))
                              (ps:chain r (json))))
                      (then (lambda (j)
                              (setf (ps:@ m j) j (ps:@ m asking) false (ps:@ st meshes) (+ "loaded " (ps:@ src detail)))
                              (set-timeout tick 0))
                            (lambda (e)
                              (setf (ps:@ m asking) false (ps:@ m failed) (ps:chain -date (now))
                                    (ps:@ st meshes) (+ "failed " (ps:@ src detail)))
                              (rec e))))
            nil))))
 (defun kind-data (m k)
   (defun v3 (a f)
     (let ((o (ps:new (ps:chain -x3-d (-m-f-vec3f)))))
       (do ((i 0 (+ i 3))) ((not (< (+ i 2) (ps:@ a length))))
         (ps:chain o (push (ps:new (ps:chain -x3-d (-s-f-vec3f (* (aref a i) f) (* (aref a (+ i 1)) f) (* (aref a (+ i 2)) f)))))))
       o))
   (defun ix (a)
     (let ((o (ps:new (ps:chain -x3-d (-m-f-int32)))))
       (dotimes (i (ps:@ a length)) (ps:chain o (push (aref a i))))
       o))
   ;; t: each vertex's (u v), kept for the pieces' textures (public-24 binds them)
   (defun mesh (g sh)
     (ps:create name (ps:@ g name) pivot (or (ps:@ g pivot) (array 0 0 0)) shade sh
                "P" (v3 (ps:@ g p) 1) "N" (v3 (ps:@ g n) 0.01) "I" (ix (ps:@ g i)) "t" (or (aref g "t") nil)))
   (if (aref (ps:@ m kinds) k)
       (aref (ps:@ m kinds) k)
       (let ((s (and (ps:@ m j) (ps:@ m j kinds) (aref (ps:@ m j kinds) k))))
         (if (not s)
             nil
             (let ((kk (ps:create groups (ps:chain s groups (map (lambda (g) (mesh g 1))))
                                  shaded (ps:chain (or (ps:@ s shaded) (array)) (map (lambda (g) (mesh g (ps:@ g shade))))))))
               (setf (aref (ps:@ m kinds) k) kk)
               kk)))))
 (defun build (scene k c)
   (let ((m *pmesh*) (kk nil) (rgb nil) (n nil))
     (defun shp (g)
                   (let ((s (ps:chain scene (create-node "Shape"))) (a (ps:chain scene (create-node "Appearance")))
                         (mm (ps:chain scene (create-node "Material")))
                         (tt (ps:chain scene (create-node "IndexedTriangleSet")))
                         (co (ps:chain scene (create-node "Coordinate"))) (no (ps:chain scene (create-node "Normal"))))
                     (setf (ps:@ mm diffuse-color) (col (* (aref rgb 0) (ps:@ g shade)) (* (aref rgb 1) (ps:@ g shade)) (* (aref rgb 2) (ps:@ g shade)))
                           (ps:@ a material) mm
                           (ps:@ co point) (ps:@ g -p) (ps:@ no vector) (ps:@ g -n)
                           (ps:@ tt solid) false (ps:@ tt normal-per-vertex) t (ps:@ tt index) (ps:@ g -i)
                           (ps:@ tt coord) co (ps:@ tt normal) no
                           (ps:@ s appearance) a (ps:@ s geometry) tt)
                     s))
     (when (and m scene)
       (setf kk (kind-data m k)))
     (if (not kk)
         nil
         (progn
                 (setf rgb (or (and (ps:@ m j colors) (aref (ps:@ m j colors) c)) (array 0.7 0.7 0.7))
                       n (ps:chain scene (create-node "Transform")))
                 (when (eql c "b") (setf (ps:@ n rotation) (ps:new (ps:chain -x3-d (-s-f-rotation 0 0 1 pi)))))
                 (ps:chain kk groups
                           (for-each (lambda (g i)
                                       (if (eql i 0)
                                           (ps:chain n children (push (shp g)))
                                           ;; a movable part, in a Transform at its pivot, named by a MetadataString
                                           (let ((tf (ps:chain scene (create-node "Transform")))
                                                 (md (ps:chain scene (create-node "MetadataString"))))
                                             (setf (ps:@ tf translation) (vec (aref (ps:@ g pivot) 0) (aref (ps:@ g pivot) 1) (aref (ps:@ g pivot) 2))
                                                   (ps:@ md name) "part"
                                                   (ps:@ md value) (ps:new (ps:chain -x3-d (-m-f-string (-string (ps:@ g name)))))
                                                   (ps:@ tf metadata) md)
                                             (ps:chain tf children (push (shp g)))
                                             (ps:chain n children (push tf)))))))
                 (ps:chain kk shaded (for-each (lambda (g) (ps:chain n children (push (shp g))))))
                 (let ((e (ps:create n n k k c c out t
                                     ts (ps:chain scene (create-node "TouchSensor"))
                                     ps (ps:chain scene (create-node "PlaneSensor"))
                                     en false pen false)))
                   (ps:try (setf (ps:@ e ps auto-offset) false) (:catch (x)))
                   (setf (ps:@ e ts enabled) false (ps:@ e ps enabled) false)
                   (ps:chain n children (push (ps:@ e ts)))
                   (ps:chain n children (push (ps:@ e ps)))
                   (wire e cb hov)
                   (ps:chain entries (push e))
                   (incf (ps:@ st built))
                   e)))))
 (defun cb (node field fn) (ps:chain node (add-field-callback *key* field fn)))
 (defun hov (ts kind f)
   (cb ts "isOver" (lambda (o)
                     (let ((q (f)))
                       (if o
                           (setf (ps:@ st hover) (ps:create kind kind sq q))
                           (when (and (ps:@ st hover) (eql (ps:@ st hover kind) kind) (eql (ps:@ st hover sq) q))
                             (setf (ps:@ st hover) nil)))))))
 (defun nobody ()
   (setf *pm* (array))
   (dotimes (i 64) (ps:chain *pm* (push nil))))
 ;; for probes: the piece node on square i, and its Shapes' (u v) lists in the order built
 (setf (ps:@ st node) (lambda (i) (let ((e (and *pm* (aref *pm* i)))) (if e (ps:@ e n) nil))))
 (setf (ps:@ st uv-of)
       (lambda (i)
         (let ((e (and *pm* (aref *pm* i))))
           (if (or (not e) (not *pmesh*))
               nil
               (let ((kk (kind-data *pmesh* (ps:@ e k))))
                 (if kk
                     (ps:chain kk groups (map (lambda (g) (aref g "t")))
                               (concat (ps:chain kk shaded (map (lambda (g) (aref g "t"))))))
                     nil))))))
 ;; public-24, for the pieces' textures: the piece's side ('w' or 'b'), and each Shape's shade in
 ;; the same order (1 for a group, a cut's own shade), from the build itself, not from a material
 ;; the check cue may have tinted
 (setf (ps:@ st side-of) (lambda (i) (let ((e (and *pm* (aref *pm* i)))) (if e (ps:@ e c) nil))))
 (setf (ps:@ st shade-of)
       (lambda (i)
         (let ((e (and *pm* (aref *pm* i))))
           (if (or (not e) (not *pmesh*))
               nil
               (let ((kk (kind-data *pmesh* (ps:@ e k))))
                 (if kk
                     (ps:chain kk groups (map (lambda () 1))
                               (concat (ps:chain kk shaded (map (lambda (g) (or (ps:@ g shade) 1))))))
                     nil))))))
 (defun go (f tt)
   (let ((bs (ps:chain document (query-selector-all ".chess-moves button"))) (b nil))
     (dotimes (i (ps:@ bs length))
       (when (eql (ps:chain (aref bs i) (get-attribute "data-mv")) (+ f "-" tt))
         (setf b (aref bs i))
         (break)))
     (if (not b)
         false
         (progn
           (ps:chain document (query-selector-all ".chess-board td[data-dests]")
                     (for-each (lambda (td) (ps:chain td (remove-attribute "data-dests")))))
           (setf (ps:@ st selected) nil (ps:@ st hover) nil)
           (refresh)
           (let ((tb (ps:chain document (query-selector "table.chess-board"))))
             (setf (ps:@ window chess-own-ply)
                   (+ (if tb (parse-int (ps:chain tb (get-attribute "data-ply")) 10) -na-n) 1)))
           (ps:chain b (click))
           (set-timeout tick 0)
           t))))
 (defun select (i) (setf (ps:@ st selected) i) (refresh))
 (defun drag-at (x y)
   (let ((p press))
     (setf (ps:@ p moved) t dragged t)
     (let ((over (sq-at x y)))
       (setf (ps:@ p last) over
             (ps:@ st drag) (ps:create from (ps:@ p from) over over)
             (ps:@ *ui* ghost tf translation) (vec x y 150))
       (let ((gi (aref (ps:@ *ui* ghost idx) (ch-of (ps:@ p e)))))
         (unless (eql gi undefined)
           (unless (eql (ps:@ *ui* ghost sw which-choice) gi) (setf (ps:@ *ui* ghost sw which-choice) gi))
           (setf (ps:@ st ghost) t)))
       (if (eql over nil)
           (set-sw (ps:@ *ui* lit sw) false)
           (let* ((inf (info))
                  (ok (and (not (eql over (ps:@ p from))) (aref inf (ps:@ p from))
                           (>= (ps:chain (aref inf (ps:@ p from)) dests (index-of over)) 0)))
                  (c (if ok (col 0.2 1 0.2) (col 1 0.15 0.1))))
             (setf (ps:@ *ui* lit mat diffuse-color) c (ps:@ *ui* lit mat emissive-color) c
                   (ps:@ *ui* lit tf translation) (vec (sq-x over) (sq-y over) 28))
             (set-sw (ps:@ *ui* lit sw) t))))))
 (defun end-drag ()
   (when *ui*
     (unless (eql (ps:@ *ui* ghost sw which-choice) -1) (setf (ps:@ *ui* ghost sw which-choice) -1))
     (set-sw (ps:@ *ui* lit sw) false))
   (setf (ps:@ st ghost) false (ps:@ st drag) nil))
 (defun wire (e cb hov)
   (defun sq-of () (if (and *pm* (not (ps:@ e out))) (ps:chain *pm* (index-of e)) -1))
   (hov (ps:@ e ts) "piece" sq-of)
   (cb (ps:@ e ps) "isActive"
       (lambda (a)
         (if a
             (let ((i (sq-of)))
               ;; if (i<0) as the string had it: unless would emit i>=0
               (if (< i 0)
                   nil
                   (setf press (ps:create e e from i x (sq-x i) y (sq-y i) moved false t0 nil last nil)
                         dragged false)))
             (let ((p press))
               (setf press nil)
               (end-drag)
               (ps:chain pending-gone (for-each take-out))
               (setf pending-gone (array))
               (when (and p (ps:@ p moved))
                 (set-timeout (lambda () (setf dragged false)) 100)
                 (let ((inf (info)) (d (ps:@ p last)))
                   (when (and (not (eql d nil)) (not (eql d (ps:@ p from))) (aref inf (ps:@ p from))
                              (>= (ps:chain (aref inf (ps:@ p from)) dests (index-of d)) 0))
                     (go (ps:@ p from) d))))))))
   (cb (ps:@ e ps) "trackPoint_changed"
       (lambda (tt)
         (when (and press (eql (ps:@ press e) e))
           (let ((ee (eye)))
             (when ee
               (block track
                 (unless (ps:@ press moved)
                   (unless (ps:@ press t0)
                     (setf (ps:@ press t0) (ps:create x (ps:@ tt x) y (ps:@ tt y)))
                     (return-from track))
                   (let ((mx (- (ps:@ tt x) (ps:@ press t0 x))) (my (- (ps:@ tt y) (ps:@ press t0 y))))
                     (when (<= (+ (* mx mx) (* my my)) (* 100 100)) (return-from track))))
                 (let ((px (+ (ps:@ press x) (ps:@ tt x))) (py (+ (ps:@ press y) (ps:@ tt y))) (pz (ps:@ tt z)))
                   ;; an early return, so a NaN depth still drags as the string's did
                   (when (<= (- (ps:@ ee z) pz) 0.000001) (return-from track))
                   (let ((s (/ (ps:@ ee z) (- (ps:@ ee z) pz))))
                     (drag-at (+ (ps:@ ee x) (* (- px (ps:@ ee x)) s)) (+ (ps:@ ee y) (* (- py (ps:@ ee y)) s)))))))))))
   (cb (ps:@ e ps) "translation_changed"
       (lambda (p)
         (when (and press (eql (ps:@ press e) e) (not (eye)))
           (unless (and (not (ps:@ press moved)) (<= (+ (* (ps:@ p x) (ps:@ p x)) (* (ps:@ p y) (ps:@ p y))) (* 100 100)))
             (drag-at (+ (ps:@ press x) (ps:@ p x)) (+ (ps:@ press y) (ps:@ p y)))))))
   (cb (ps:@ e ts) "touchTime"
       (lambda ()
         (unless dragged
           (let ((i (sq-of)))
             (when (>= i 0)
               (let ((inf (info)))
                 (when (and (aref inf i) (ps:@ (aref inf i) dests length))
                   (select i)))))))))
 ))
   ;; section 4: setup: the pads, the markers, the ghost, the handle, the aim marker, the ring and the sky panel
   (cs-ps
    '(progn
 (defun setup (scene cont)
   (defun mk (n) (ps:chain scene (create-node n)))
   (defun tf (x y z) (let ((tq (mk "Transform"))) (setf (ps:@ tq translation) (vec x y z)) tq))
   (defun shape (w l h rgb tr)
     (let ((s (mk "Shape")) (a (mk "Appearance")) (m (mk "Material")) (b (mk "Box")))
       (setf (ps:@ m diffuse-color) (col (aref rgb 0) (aref rgb 1) (aref rgb 2))
             (ps:@ m emissive-color) (col (aref rgb 0) (aref rgb 1) (aref rgb 2))
             (ps:@ m transparency) tr
             (ps:@ a material) m (ps:@ b size) (vec w l h) (ps:@ s appearance) a (ps:@ s geometry) b)
       s))
   (defun sw (child)
     (let ((s (mk "Switch")))
       (setf (ps:@ s which-choice) -1)
       (ps:chain s children (push child))
       (ps:chain cont children (push s))
       s))
   (setf *ui* (ps:create markers (array) pads (array)))
   ;; headset: the teleport marker and the comfort ring, root Transforms in the scene's own frame (metres)
   (ps:try
    (let ((at (mk "Transform")) (asw (mk "Switch")) (as (mk "Shape")) (aa (mk "Appearance"))
          (am (mk "Material")) (ab (mk "Box")))
      (setf (ps:@ asw which-choice) -1
            (ps:@ am diffuse-color) (col 0.55 0.8 1) (ps:@ am emissive-color) (col 0.3 0.5 0.7)
            (ps:@ aa material) am (ps:@ ab size) (vec 0.5 0.02 0.5) (ps:@ as appearance) aa (ps:@ as geometry) ab)
      (ps:chain asw children (push as))
      (ps:chain at children (push asw))
      (ps:chain scene root-nodes (push at))
      (setf (ps:@ *ui* aim) (ps:create sw asw tf at)))
    (:catch (x) (rec x)))
   (ps:try
    (let ((rt (mk "Transform")) (rsw (mk "Switch")) (rsh (mk "Shape")) (ra (mk "Appearance")) (rm (mk "Material"))
          (rf (mk "IndexedFaceSet")) (rc (mk "Coordinate"))
          (*rp* (ps:new (ps:chain -x3-d (-m-f-vec3f)))) (*ri* (ps:new (ps:chain -x3-d (-m-f-int32)))) (*rn* 24))
      (setf (ps:@ rsw which-choice) -1 (ps:@ rm diffuse-color) (col 0 0 0) (ps:@ ra material) rm)
      (dotimes (q *rn*)
        (let* ((an (/ (* 2 pi q) *rn*)) (ca (cos an)) (sa (sin an)))
          (ps:chain *rp* (push (vec (* 0.45 ca) (* 0.45 sa) -0.5)))
          (ps:chain *rp* (push (vec (* 2 ca) (* 2 sa) -0.5)))))
      (dotimes (q *rn*)
        (let ((q1 (rem (+ q 1) *rn*)))
          (ps:chain (array (* 2 q) (+ (* 2 q) 1) (+ (* 2 q1) 1) (* 2 q1) -1)
                    (for-each (lambda (n) (ps:chain *ri* (push n)))))))
      (setf (ps:@ rc point) *rp* (ps:@ rf coord) rc (ps:@ rf coord-index) *ri* (ps:@ rf solid) false
            (ps:@ rsh appearance) ra (ps:@ rsh geometry) rf)
      (ps:chain rsw children (push rsh))
      (ps:chain rt children (push rsw))
      (ps:chain scene root-nodes (push rt))
      (setf (ps:@ *ui* ring) (ps:create sw rsw tf rt)))
    (:catch (x) (rec x)))
   ;; public-22: the in-world sky panel, a root Transform in metres like the ring.  Its tiles come from
   ;; the page's own menu tiles (keys in the sprite's order, the sprite's address): one quad a sky, its
   ;; texture coordinates the sky's slice of the strip, each with its own TouchSensor; a blue frame
   ;; behind the chosen one; a Loading line above.  The passthrough choice is not on it
   (ps:try
    (let ((keys (array)) (src ""))
      (ps:chain document (query-selector-all ".chess-tiles button[data-pick-value]")
                (for-each (lambda (b)
                            (let ((bg (or (ps:@ b style background-image) "")))
                              (when (>= (ps:chain bg (index-of "url(")) 0)
                                (ps:chain keys (push (ps:chain b (get-attribute "data-pick-value"))))
                                (unless src
                                  (let ((mm (ps:chain bg (match (ps:regex "url[(]['\"]?([^'\")]+)")))))
                                    (when mm (setf src (aref mm 1))))))))))
      (let* ((pt (mk "Transform")) (psw (mk "Switch")) (pg (mk "Transform")) (tex (mk "ImageTexture"))
             (*n* (ps:@ keys length)) (*cols* 4) (*tw* 0.16) (*th* 0.1) (*g* 0.02))
        (setf (ps:@ psw which-choice) -1 (ps:@ tex url) (ps:new (ps:chain -x3-d (-m-f-string src)))
              (ps:@ tex repeat-s) false (ps:@ tex repeat-t) false)
        (let* ((rows (ps:chain -math (ceil (/ *n* *cols*))))
               (*w* (+ (* *cols* *tw*) (* (- *cols* 1) *g*)))
               (*h* (+ (* rows *th*) (* (- rows 1) *g*)))
               (tiles (array))
               (frame (tf 0 0 -0.004)) (fs (mk "Shape")) (fa (mk "Appearance")) (fm (mk "Material")) (fb (mk "Box")))
          (setf (ps:@ fm diffuse-color) (col 0.15 0.39 0.92) (ps:@ fm emissive-color) (col 0.15 0.39 0.92)
                (ps:@ fa material) fm (ps:@ fb size) (vec (+ *tw* 0.016) (+ *th* 0.016) 0.002)
                (ps:@ fs appearance) fa (ps:@ fs geometry) fb)
          (ps:chain frame children (push fs))
          (ps:chain pg children (push frame))
          (let ((back (tf 0 0 -0.008)) (bs (mk "Shape")) (ba (mk "Appearance")) (bm (mk "Material")) (bb (mk "Box")))
            (setf (ps:@ bm diffuse-color) (col 0.07 0.09 0.12) (ps:@ bm emissive-color) (col 0.07 0.09 0.12)
                  (ps:@ bm transparency) 0.15 (ps:@ ba material) bm (ps:@ bb size) (vec (+ *w* 0.06) (+ *h* 0.1) 0.004)
                  (ps:@ bs appearance) ba (ps:@ bs geometry) bb)
            (ps:chain back children (push bs))
            (ps:chain pg children (push back)))
          (ps:chain keys
                    (for-each
                     (lambda (k i)
                       (let* ((c (rem i *cols*)) (r (floor (/ i *cols*)))
                              (x (+ (/ (- *w*) 2) (/ *tw* 2) (* c (+ *tw* *g*))))
                              (y (- (/ *h* 2) (/ *th* 2) (* r (+ *th* *g*))))
                              (tq (tf x y 0)) (sh (mk "Shape")) (ap (mk "Appearance")) (um (mk "UnlitMaterial"))
                              (fs2 (mk "IndexedFaceSet")) (co (mk "Coordinate")) (tc (mk "TextureCoordinate"))
                              (ts (mk "TouchSensor")))
                         (setf (ps:@ co point) (ps:new (ps:chain -x3-d (-m-f-vec3f (vec (/ (- *tw*) 2) (/ (- *th*) 2) 0)
                                                                                 (vec (/ *tw* 2) (/ (- *th*) 2) 0)
                                                                                 (vec (/ *tw* 2) (/ *th* 2) 0)
                                                                                 (vec (/ (- *tw*) 2) (/ *th* 2) 0))))
                               (ps:@ tc point) (ps:new (ps:chain -x3-d (-m-f-vec2f (ps:new (ps:chain -x3-d (-s-f-vec2f (/ i *n*) 0)))
                                                                                 (ps:new (ps:chain -x3-d (-s-f-vec2f (/ (+ i 1) *n*) 0)))
                                                                                 (ps:new (ps:chain -x3-d (-s-f-vec2f (/ (+ i 1) *n*) 1)))
                                                                                 (ps:new (ps:chain -x3-d (-s-f-vec2f (/ i *n*) 1))))))
                               (ps:@ fs2 coord) co (ps:@ fs2 tex-coord) tc
                               (ps:@ fs2 coord-index) (ps:new (ps:chain -x3-d (-m-f-int32 0 1 2 3 -1)))
                               (ps:@ fs2 solid) false (ps:@ um emissive-color) (col 1 1 1)
                               (ps:@ ap material) um (ps:@ ap texture) tex (ps:@ sh appearance) ap (ps:@ sh geometry) fs2)
                         (ps:chain tq children (push sh))
                         (ps:chain tq children (push ts))
                         (ps:chain pg children (push tq))
                         (cb ts "touchTime" (lambda () (panel-pick k)))
                         (ps:chain tiles (push (ps:create key k x x y y)))))))
          ;; public-22b: the Loading line is made later (panelCue): X_ITE knows Text and FontStyle only once
          ;; its Text component has loaded, and a scene built before that threw here, losing the panel
          (let ((cue (tf 0 (+ (/ *h* 2) 0.05) 0)))
            (ps:chain pg children (push cue))
            (ps:chain psw children (push pg))
            (ps:chain pt children (push psw))
            (ps:chain scene root-nodes (push pt))
            (setf (ps:@ *ui* panel) (ps:create sw psw tf pt tiles tiles frame frame cue nil cue-tf cue
                                               scene scene on false waiting nil)
                  (ps:@ st panel-tiles) *n*)))))
    (:catch (x) (rec x)))
   (dotimes (d 64)
     ((lambda (d)
        (let ((pt (tf (sq-x d) (sq-y d) 3)) (pts (mk "TouchSensor")) (pb (mk "Shape")) (pa (mk "Appearance"))
              (pm (mk "Material")) (bx (mk "Box")))
          (setf (ps:@ pm transparency) 1 (ps:@ pa material) pm (ps:@ bx size) (vec 590 590 6)
                (ps:@ pb appearance) pa (ps:@ pb geometry) bx (ps:@ pts enabled) false)
          (ps:chain pt children (push pts))
          (ps:chain pt children (push pb))
          (let ((psw (sw pt)))
            (cb pts "touchTime"
                (lambda ()
                  (cond (dragged nil)
                        ((and (not (eql (ps:@ st selected) nil)) (>= (ps:chain st markers (index-of d)) 0))
                         (go (ps:@ st selected) d))
                        (t (let ((inf (info)))
                             (when (and (aref inf d) (ps:@ (aref inf d) dests length)) (select d)))))))
            (hov pts "square" (lambda () d))
            (ps:chain *ui* pads (push (ps:create ts pts sw psw on false)))))
        (let ((tq (tf (sq-x d) (sq-y d) 0)) (ts (mk "TouchSensor")))
          (let ((low (tf 0 0 15)))
            (ps:chain low children (push (shape 480 480 20 (array 0.1 0.8 0.2) 0)))
            (let ((post (tf 0 0 750)))
              (ps:chain post children (push (shape 60 60 1500 (array 0.1 0.8 0.2) 0.4)))
              (ps:chain tq children (push ts))
              (ps:chain tq children (push low))
              (ps:chain tq children (push post))))
          (cb ts "touchTime" (lambda ()
                               (when (and (not (eql (ps:@ st selected) nil)) (>= (ps:chain st markers (index-of d)) 0))
                                 (go (ps:@ st selected) d))))
          (hov ts "marker" (lambda () d))
          (ps:chain *ui* markers (push (ps:create sw (sw tq) on false)))))
      d))
   (let ((y (tf 0 0 12)))
     (ps:chain y children (push (shape 560 560 20 (array 1 0.9 0.1) 0)))
     (setf (ps:@ *ui* yellow) (ps:create sw (sw y) tf y at nil)))
   (let ((ls (shape 580 580 12 (array 0.2 1 0.2) 0.15)) (l (tf 0 0 28)))
     (ps:chain l children (push ls))
     (setf (ps:@ *ui* lit) (ps:create sw (sw l) tf l mat (ps:@ ls appearance material))))
   (let ((g (tf 0 0 150)) (gs (mk "Switch")))
     (setf (ps:@ gs which-choice) -1)
     (ps:chain g children (push gs))
     (ps:chain cont children (push g))
     (setf (ps:@ *ui* ghost) (ps:create sw gs tf g idx (ps:create) n 0)
           (ps:@ st ghost-kinds) 0))
   ;; the table-top handle along the viewer's near edge, shown only in a table-top session
   (let* ((tb0 (ps:chain document (query-selector ".chess-board")))
          (side (if (and tb0 (eql (ps:chain tb0 (get-attribute "data-side")) "black")) -1 1))
          (ht (tf 0 (* side -2850) 75)) (hts (mk "TouchSensor")) (hs (shape 4800 300 150 (array 0.45 0.45 0.45) 0)))
     (setf (ps:@ hts enabled) false)
     (ps:chain ht children (push hts))
     (ps:chain ht children (push hs))
     (setf (ps:@ *ui* handle) (ps:create sw (sw ht) ts hts mat (ps:@ hs appearance material) on false))
     (cb hts "isOver" (lambda (o)
                        (let ((c (if o 0.8 0.45)))
                          (setf (ps:@ *ui* handle mat diffuse-color) (col c c c)
                                (ps:@ *ui* handle mat emissive-color) (col c c c))
                          (if o
                              (setf (ps:@ st hover) (ps:create kind "handle" sq nil))
                              (when (and (ps:@ st hover) (eql (ps:@ st hover kind) "handle"))
                                (setf (ps:@ st hover) nil))))))
     (cb hts "isActive" (lambda (a)
                          (if a
                              (setf held (ps:create last nil) (ps:@ st handle) t)
                              (progn
                                (setf held nil (ps:@ st handle) false)
                                (ps:try
                                 (let* ((v (vp))
                                        (w (ps:@ (ps:chain v browser current-scene (get-named-node (ps:@ v opts world-def))) translation)))
                                   (setf (ps:@ v opts xr-translation) (array (ps:@ w x) (ps:@ w y) (ps:@ w z))))
                                 (:catch (x) (rec x)))))))
     nil))))
   ;; section 5: the ghosts, refresh, the viewpoint, pieceTick, the console log and diagnostics, navTick, the seat
   (cs-ps
    '(progn
 ;; a translucent copy of a piece node: Transforms and Groups become Transforms, Shapes share
 ;; their geometry with a new half-transparent Material; sensors and anything else are skipped
 (defun copy-node (scene n root)
   (let ((ty ""))
     (ps:try (setf ty (ps:chain n (get-node-type-name)))
             (:catch (x) (return-from copy-node nil)))
     (when (or (eql ty "Transform") (eql ty "Group"))
       (let ((o (ps:chain scene (create-node "Transform"))))
         (when (eql ty "Transform")
           (let ((a (ps:@ n translation)) (r (ps:@ n rotation)) (s (ps:@ n scale)) (c (ps:@ n center)))
             (unless root (setf (ps:@ o translation) (vec (ps:@ a x) (ps:@ a y) (ps:@ a z))))
             (setf (ps:@ o rotation) (ps:new (ps:chain -x3-d (-s-f-rotation (ps:@ r x) (ps:@ r y) (ps:@ r z) (ps:@ r angle))))
                   (ps:@ o scale) (vec (ps:@ s x) (ps:@ s y) (ps:@ s z))
                   (ps:@ o center) (vec (ps:@ c x) (ps:@ c y) (ps:@ c z)))))
         (let ((ch (ps:@ n children)))
           (dotimes (i (ps:@ ch length))
             (let ((k (copy-node scene (aref ch i) false)))
               (when k (ps:chain o children (push k))))))
         (return-from copy-node o)))
     (when (eql ty "Shape")
       (let ((sh (ps:chain scene (create-node "Shape"))) (ap (ps:chain scene (create-node "Appearance")))
             (m (ps:chain scene (create-node "Material"))) (dc nil))
         (ps:try (setf dc (ps:@ n appearance material diffuse-color)) (:catch (x)))
         (when dc (setf (ps:@ m diffuse-color) (col (ps:@ dc r) (ps:@ dc g) (ps:@ dc b))))
         (setf (ps:@ m transparency) 0.5 (ps:@ ap material) m (ps:@ sh appearance) ap (ps:@ sh geometry) (ps:@ n geometry))
         (return-from copy-node sh)))
     nil))
 (defun ghosts (scene)
   (when (or (not *ui*) press) (return-from ghosts))
   (let ((*g* (ps:@ *ui* ghost)))
     (ps:chain entries
               (for-each (lambda (e)
                           (when (ps:@ e k)
                             (let ((k (ch-of e)))
                               (when (eql (aref (ps:@ *g* idx) k) undefined)
                                 (let ((o (copy-node scene (ps:@ e n) t)))
                                   (when o
                                     (setf (aref (ps:@ *g* idx) k) (ps:@ *g* n))
                                     (incf (ps:@ *g* n))
                                     (ps:chain *g* sw children (push o))))))))))
     (setf (ps:@ st ghost-kinds) (ps:@ *g* n))))
 (defun refresh ()
   (when (or (not *ui*) (not *pm*)) (return-from refresh))
   (let* ((inf (info)) (act (xr-on)) (prox (array)) (mks (array)) (tt (and act (is-table))))
     (unless (eql (ps:@ *ui* handle on) tt)
       (set-sw (ps:@ *ui* handle sw) tt)
       (setf (ps:@ *ui* handle ts enabled) tt (ps:@ *ui* handle on) tt))
     (when (and (not tt) held) (setf held nil (ps:@ st handle) false))
     (when (and (not (eql (ps:@ st selected) nil))
                (not (and (aref inf (ps:@ st selected)) (ps:@ (aref inf (ps:@ st selected)) dests length))))
       (setf (ps:@ st selected) nil))
     (ps:chain entries
               (for-each (lambda (e)
                           (let* ((i (if (ps:@ e out) -1 (ps:chain *pm* (index-of e))))
                                  (on (and (>= i 0) (if (aref inf i) t false) (> (ps:@ (aref inf i) dests length) 0)))
                                  (pon (and on (not act))))
                             (unless (eql (ps:@ e en) on)
                               (setf (ps:@ e ts enabled) on (ps:@ e en) on))
                             (when (and (not (eql (ps:@ e pen) pon)) (not (and press (eql (ps:@ press e) e))))
                               (setf (ps:@ e ps enabled) pon (ps:@ e pen) pon))
                             (when on (ps:chain prox (push i)))))))
     (setf (ps:@ st proxies) (ps:chain prox (sort (lambda (a b) (- a b)))))
     (let ((ds (if (not (eql (ps:@ st selected) nil)) (ps:@ (aref inf (ps:@ st selected)) dests) (array))))
       (dotimes (d 64)
         (let ((on (>= (ps:chain ds (index-of d)) 0)))
           (unless (eql (ps:@ (aref (ps:@ *ui* markers) d) on) on)
             (set-sw (ps:@ (aref (ps:@ *ui* markers) d) sw) on)
             (setf (ps:@ (aref (ps:@ *ui* markers) d) on) on))
           (when on (ps:chain mks (push d))))))
     (setf (ps:@ st markers) mks)
     (let ((pads (array)))
       (dotimes (d 64)
         (let ((po (or (and (if (aref inf d) t false) (> (ps:@ (aref inf d) dests length) 0))
                       (>= (ps:chain mks (index-of d)) 0))))
           (unless (eql (ps:@ (aref (ps:@ *ui* pads) d) on) po)
             (set-sw (ps:@ (aref (ps:@ *ui* pads) d) sw) po)
             (setf (ps:@ (aref (ps:@ *ui* pads) d) ts enabled) po (ps:@ (aref (ps:@ *ui* pads) d) on) po))
           (when po (ps:chain pads (push d)))))
       (setf (ps:@ st pads) pads)
       (when (and (ps:@ st hover) (eql (ps:@ st hover kind) "square") (< (ps:chain pads (index-of (ps:@ st hover sq))) 0))
         (setf (ps:@ st hover) nil))
       (when (and (ps:@ st hover) (eql (ps:@ st hover kind) "marker") (< (ps:chain mks (index-of (ps:@ st hover sq))) 0))
         (setf (ps:@ st hover) nil)))
     (let ((s (ps:@ st selected)))
       (if (not (eql s nil))
           (progn
             (unless (eql (ps:@ *ui* yellow at) s)
               (setf (ps:@ *ui* yellow tf translation) (vec (sq-x s) (sq-y s) 12) (ps:@ *ui* yellow at) s))
             (set-sw (ps:@ *ui* yellow sw) t))
           (set-sw (ps:@ *ui* yellow sw) false)))))
 (defun viewpoint (scene v)
   (ps:try
    (let ((g (ps:@ window *gwl_xite*)))
      (when (and (ps:@ v opts) (eql (ps:@ v opts view-all) t) g (not (ps:@ g active)))
        (let ((vpt (ps:chain scene (create-node "Viewpoint"))))
          (setf (ps:@ vpt position) (vec 0 4500 5400)
                (ps:@ vpt orientation) (ps:new (ps:chain -x3-d (-s-f-rotation 1 0 0 -0.6947)))
                (ps:@ vpt center-of-rotation) (vec 0 0 0) (ps:@ vpt description) "Your side")
          (ps:chain scene root-nodes (push vpt))
          (setf (ps:@ vpt set_bind) t))))
    (:catch (e) (ps:chain console (warn "chess3d viewpoint" e)))))
 (defun piece-tick ()
   (when press (return-from piece-tick))
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from piece-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from piece-tick))
       (unless (eql scene *vs*) (setf *vs* scene) (viewpoint scene v))
       (let ((wd (and (ps:@ v opts) (ps:@ v opts world-def))) (world nil))
         (unless wd (return-from piece-tick))
         (ps:try (setf world (ps:chain scene (get-named-node wd))) (:catch (e)))
         (unless world (return-from piece-tick))
         (let ((tb (ps:chain document (query-selector "table.chess-board"))))
           (unless tb (return-from piece-tick))
           ;; nothing fetched or built until the 3D board is shown; no pieces for a watcher past the cap
           (unless (shown3d) (return-from piece-tick))
           (let ((src (piece-src)))
             (unless src (return-from piece-tick))
             (let ((*m* (meshes src)))
               (unless *m* (return-from piece-tick))
               (let ((w (wanted)) (ply (ps:chain tb (get-attribute "data-ply"))))
                 (unless (eql scene *ps*)
                   ;; a new scene: the board's 66 boxes (the lawn, the border, the squares), then the pieces made here
                   (let ((cont nil))
                     (ps:try (setf cont (aref (ps:@ (aref (ps:@ world children) 1) children) 0)) (:catch (e)))
                     (when (or (not cont) (< (ps:@ cont children length) 66)) (return-from piece-tick))
                     (setf anim-job nil (ps:@ st anim) false dragged false)
                     (end-drag)
                     (setf -p-cont cont entries (array) kept (array) pending-gone (array))
                     (nobody)
                     (setf *pmesh* *m*)
                     (setup scene cont)
                     (setf *ps* scene (ps:@ st detail) (ps:@ src detail))
                     (reconcile w false)
                     (ghosts scene)
                     (setf *pw* w last-ply ply)
                     (refresh)
                     (return-from piece-tick)))
                 (unless (eql *m* *pmesh*)
                   ;; the detail menu changed: every piece made again from the other meshes, the ghosts too
                   (finish)
                   (ps:chain entries (for-each (lambda (e) (unless (ps:@ e out) (unhook e)))))
                   (ps:try
                    (let ((*g* (ps:@ *ui* ghost)))
                      (setf (ps:@ *g* sw which-choice) -1)
                      (ps:chain *g* sw children (splice 0 (ps:@ *g* sw children length)))
                      (setf (ps:@ *g* idx) (ps:create) (ps:@ *g* n) 0))
                    (:catch (x) (rec x)))
                   (setf entries (array) kept (array) pending-gone (array))
                   (nobody)
                   (setf *pmesh* *m* (ps:@ st detail) (ps:@ src detail))
                   (reconcile w false)
                   (ghosts scene)
                   (setf *pw* w last-ply ply)
                   (refresh)
                   (return-from piece-tick))
                 (unless (eql w *pw*)
                   (let ((ok (and (eql (ps:chain st (pieces)) *pw*) (not (eql last-ply nil)) (not (eql ply nil))
                                  (eql (parse-int ply 10) (+ (parse-int last-ply 10) 1)))))
                     (reconcile w ok)
                     (ghosts scene)
                     (setf *pw* w)
                     (refresh)))
                 (setf last-ply ply)))))))))
 ;; the console's warnings and errors, the last 12 (X_ITE reports a shader it could not build there),
 ;; and the 3D diagnostics readout under the pane, filled only while it is open (public-14)
 (setf (ps:@ st log) (array))
 ((lambda ()
    (let ((keep (lambda (kind)
                  (let ((f (aref console kind)))
                    (unless (or (not f) (ps:@ f chess3d))
                      (let ((g (lambda ()
                                 (ps:try
                                  (let ((s (ps:chain (array) map
                                                     (call arguments (lambda (a) (if (and a (ps:@ a message)) (ps:@ a message) (-string a))))
                                                     (join " "))))
                                    (when (< (ps:chain s (index-of "does not match component")) 0)
                                      (ps:chain st log (push (+ kind ": " (ps:chain s (slice 0 240)))))
                                      (when (> (ps:@ st log length) 12) (ps:chain st log (shift)))))
                                  (:catch (e)))
                                 (ps:chain f (apply console arguments)))))
                        (setf (ps:@ g chess3d) t (aref console kind) g)))))))
      (funcall keep "warn")
      (funcall keep "error"))))
 (defun diag-tick ()
   (let ((d (ps:chain document (get-element-by-id "chess-3d-diag"))))
     (when (or (not d) (not (ps:@ d open))) (return-from diag-tick))
     (let ((o (ps:chain document (get-element-by-id "chess-3d-diag-out"))))
       (unless o (return-from diag-tick))
       (let* ((v (vp)) (b (and v (ps:@ v browser))) (gl nil) (ren "?") (ver "?") (sh "?") (xv "?"))
         (ps:try (setf gl (if (and b (ps:@ b get-context)) (ps:chain b (get-context)) nil)) (:catch (e)))
         (ps:try
          (when gl
            (setf ver (ps:chain gl (get-parameter (ps:@ gl *version*))))
            (let ((x (ps:chain gl (get-extension "WEBGL_debug_renderer_info"))))
              (setf ren (if x
                            (ps:chain gl (get-parameter (ps:@ x *unmasked_renderer_webgl*)))
                            (ps:chain gl (get-parameter (ps:@ gl *renderer*)))))))
          (:catch (e)))
         (ps:try (setf sh (ps:chain b (get-browser-option "Shading"))) (:catch (e)))
         (ps:try (setf xv (or (and (ps:@ window -x3-d)
                                   (or (ps:@ -x3-d *version*)
                                       (and (ps:@ -x3-d get-browser) (ps:@ (ps:chain -x3-d (get-browser)) version))))
                              "?"))
                 (:catch (e)))
         (let* ((ua (ps:chain (or (ps:@ navigator user-agent) "")
                              (match (ps:regex "OculusBrowser[/][0-9.]+|Edg[/][0-9.]+|Chrome[/][0-9.]+|Firefox[/][0-9.]+|Version[/][0-9.]+ Safari"))))
                (lines (ps:chain
                        (array (+ "device: " (if ua (aref ua 0) "?")
                                  (if (ps:chain (ps:regex "Quest") (test (or (ps:@ navigator user-agent) ""))) " (Quest)" ""))
                               (+ "WebGL: " ver " on " ren)
                               (+ "X_ITE: " xv ", shading " sh)
                               (+ "lighting: " (ps:@ st light-mode) ", " (ps:@ st lights-on) " of " (ps:@ st lights)
                                  " lights on, headlight " (if (ps:@ st headlight) "on" "off")
                                  ", texture guard " (ps:@ st tex-gen-guard) " (" (ps:@ st tex-gen-skips) " skipped)")
                               (+ "sky: " (if (ps:@ st sky) (ps:chain st sky (split "/") (pop)) "none")
                                  ", Backgrounds turned off " (or (ps:@ st sky-backgrounds-off) 0)
                                  ", foveation " (ps:@ st foveation))
                               (+ "last 3D error on this page: " (or (ps:@ st last-error) "none")
                                  (if (ps:@ st errors)
                                      (+ " (" (ps:@ st errors) " times, at "
                                         (ps:chain (or (ps:@ st error-times) (array)) (slice 0 6) (join ", ")) " s after load)")
                                      ""))
                               (+ "its stack: " (if (ps:@ st last-stack)
                                                    (ps:chain st last-stack (split (ps:chain -string (from-char-code 10))) (slice 0 8) (join " / "))
                                                    "none"))
                               (+ "an earlier page of this tab kept: " (or (ps:@ st earlier-error) "nothing"))
                               (+ "console (" (ps:@ st log length) "):"))
                        (concat (if (ps:@ st log length) (ps:@ st log) (array "(nothing)")))))
                (tx (ps:chain lines (join (ps:chain -string (from-char-code 10))))))
           (unless (eql (ps:@ o text-content) tx) (setf (ps:@ o text-content) tx)))))))
 (defun nav-tick ()
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from nav-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from nav-tick))
       (let ((nd (and (ps:@ v opts) (ps:@ v opts nav-def))) (ni nil))
         (unless nd (return-from nav-tick))
         (ps:try (setf ni (ps:chain scene (get-named-node nd))) (:catch (e)))
         (unless ni (return-from nav-tick))
         (let* ((want (if (xr-on) (array 0.25 1.6 0.75) (array 250 1600 750)))
                (cur (ps:@ ni avatar-size))
                (same (and (if cur t false) (eql (ps:@ cur length) 3))))
           (when same
             (dotimes (i 3)
               (when (> (abs (- (aref cur i) (aref want i))) 1d-6) (setf same false) (break))))
           (unless same
             (setf (ps:@ ni avatar-size) (ps:new (ps:chain -x3-d (-m-f-float (aref want 0) (aref want 1) (aref want 2))))))
           (let ((hl (or (eql (light-mode) "headlight") (eql (light-mode) "both"))))
             (unless (eql (ps:@ ni headlight) hl) (setf (ps:@ ni headlight) hl))
             (setf (ps:@ st headlight) hl)))))))
 (ps:var seat-key nil)
 (ps:var seat-opts nil)
 (ps:var seat-scene nil)
 (ps:var xr-world nil)
 (ps:var seat-on false)
 (ps:var seat-y 0)
 (ps:var seat-s nil)
 (setf (ps:@ st seat) "")
 ;; the headset seat, from the size heading's data-xr: S Y Z EYE
 (defun seat-tick ()
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (not (ps:@ v opts)) (eql (typeof -x3-d) "undefined")) (return-from seat-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from seat-tick))
       (let* ((h (ps:chain document (get-element-by-id "chess-3d-size")))
              (txt (if h (or (ps:chain h (get-attribute "data-xr")) "") ""))
              (a (ps:chain txt (split " ") (filter -boolean) (map -number))))
         (when (or (not (eql (ps:@ a length) 4)) (ps:chain a (some is-na-n))) (return-from seat-tick))
         (let ((*s* (aref a 0)) (*y* (aref a 1)) (*z* (aref a 2)) (*eye* (aref a 3)) (on (xr-on)) (world nil)
               (wd (ps:@ v opts world-def)))
           (when wd (ps:try (setf world (ps:chain scene (get-named-node wd))) (:catch (e))))
           (unless on
             (setf xr-world nil)
             (when seat-on (setf floor false (ps:@ st floor) false)))
           (setf seat-on on)
           (let ((sd (ps:@ v opts seat-def)) (seat nil))
             (when sd
               (ps:try (setf seat (ps:chain scene (get-named-node sd))) (:catch (e)))
               (unless seat (return-from seat-tick)))
             (let ((sy (if (and on floor) 0 *eye*)))
               (setf seat-y sy (ps:@ st seat-y) sy)
               (when seat
                 (let ((sp (ps:@ seat position)))
                   (when (or (not sp) (> (abs (- (ps:@ sp y) sy)) 1d-9))
                     (setf (ps:@ seat position) (vec 0 sy 0)))))
               (when (or (not (eql txt seat-key)) (not (eql (ps:@ v opts) seat-opts)) (not (eql scene seat-scene)))
                 ;; public-28b: a new size seats the player at that size's own place (a walked or
                 ;; teleported place is kept only while the size stays); a passthrough turn is squared
                 (when (and xr-world (not (eql *s* seat-s)))
                   (setf xr-world nil)
                   (when (and on world (ps:@ *tn* base))
                     (setf (ps:@ world rotation) (ps:new (ps:chain -x3-d (-s-f-rotation (aref (ps:@ *tn* base) 0) (aref (ps:@ *tn* base) 1)
                                                                                       (aref (ps:@ *tn* base) 2) (aref (ps:@ *tn* base) 3))))
                           (ps:@ *tn* base) nil (ps:@ st turned) 0)))
                 (setf seat-s *s*)
                 (setf (ps:@ v opts xr-scale) *s*
                       (ps:@ v opts xr-translation) (if (and on xr-world) (ps:chain xr-world (slice)) (array 0 *y* *z*)))
                 (when seat
                   (setf (ps:@ seat position) (vec 0 sy 0)
                         (ps:@ seat orientation) (ps:new (ps:chain -x3-d (-s-f-rotation 0 0 1 0)))))
                 (when (and on world)
                   (setf (ps:@ world scale) (vec *s* *s* *s*))
                   (let ((tq (or xr-world (array 0 *y* *z*))))
                     (setf (ps:@ world translation) (vec (aref tq 0) (aref tq 1) (aref tq 2)))))
                 (setf seat-key txt seat-opts (ps:@ v opts) seat-scene scene (ps:@ st seat) txt))
               (when (and on world)
                 (let ((w (ps:@ world translation)))
                   (setf xr-world (array (ps:@ w x) (ps:@ w y) (ps:@ w z))))))))))))))
   ;; section 6: each headset frame: foveation, the walk, the handle, the sky panel, the turn, the bound, the reseat, the teleport, the ring
   (cs-ps
    '(progn
 ;; each headset frame: park size walks by thumbstick, table-top moves by the handle
 (ps:var xr-bad nil)
 (ps:var last-t nil)
 (ps:var held nil)
 (setf (ps:@ st walked) 0 (ps:@ st handle) false)
 (defun is-table ()
   (let ((h (ps:chain document (get-element-by-id "chess-3d-size"))))
     (and (if h t false) (eql (ps:chain (or (ps:chain h (get-attribute "data-xr")) "") (index-of "0.0001")) 0))))
 (defun xr-frame (sess tm f)
   (setf lm-sess sess)
   (when (> (ps:@ frame-q length) 0)
     (let ((q frame-q))
       (setf frame-q (array))
       (incf (ps:@ st frame-q-runs) (ps:@ q length))
       (setf (ps:@ st frame-tm) tm)
       (dolist (g q) (ps:try (funcall g tm) (:catch (e) (rec e))))))
   (ps:try (fps-count sess tm) (:catch (e) (rec e)))
   ;; foveation on the layer the session actually draws into (public-15: the layer's constructor,
   ;; wrapped, was never called on the Quest; foveation read null)
   (ps:try
    (let ((rs (or (ps:@ sess render-state) (ps:create))) (all (array)))
      (when (ps:@ rs base-layer) (ps:chain all (push (array "baseLayer" (ps:@ rs base-layer)))))
      (ps:chain (or (ps:@ rs layers) (array)) (for-each (lambda (l i) (ps:chain all (push (array (+ "layers[" i "]") l))))))
      (when (or (not (ps:@ sess chess3d-fov)) (not (eql (ps:@ sess chess3d-fov) (ps:@ all length))))
        (setf (ps:@ sess chess3d-fov) (ps:@ all length))
        (let ((seen (array)))
          (ps:chain all
                    (for-each (lambda (p)
                                (let* ((l (aref p 1))
                                       (n (or (and l (ps:@ l constructor) (ps:@ l constructor name)) "?")))
                                  (if (and l (ps:in "fixedFoveation" l))
                                      (progn
                                        (ps:try (setf (ps:@ l fixed-foveation) 1) (:catch (e)))
                                        (ps:chain seen (push (+ (aref p 0) " " n " " (ps:@ l fixed-foveation)))))
                                      (ps:chain seen (push (+ (aref p 0) " " n " no field"))))))))
          (setf (ps:@ st foveation) (if (ps:@ seen length) (ps:chain seen (join "; ")) "no layer")))))
    (:catch (e) (setf (ps:@ st foveation) (+ "error: " (and e (ps:@ e message))))))
   (when (eql xr-bad sess) (return-from xr-frame))
   (ps:try (xr-step sess tm f) (:catch (e) (setf xr-bad sess) (rec e))))
 (defun xr-step (sess tm f)
   (when (or (not (xr-on)) (not *rs*))
     (setf last-t nil)
     (hide-x-r)
     (return-from xr-step))
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (not (ps:@ v opts))) (return-from xr-step))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from xr-step))
       (let ((world nil))
         (ps:try (setf world (ps:chain scene (get-named-node (ps:@ v opts world-def)))) (:catch (e)))
         (unless world (return-from xr-step))
         (unless (ps:chain document (get-element-by-id "chess-3d-size")) (return-from xr-step))
         ;; a dropped frame never becomes a long step (public-15b)
         (let ((dt (if (eql last-t nil) 0 (min 0.05 (max 0 (/ (- tm last-t) 1000))))))
           (setf last-t tm)
           (panel-step sess f)
           (if (is-table)
               (progn (hide-x-r) (handle-step sess world))
               (progn
                 (when (walk-step sess f world dt) (setf last-walk tm))
                 ;; passthrough (public-20): the grip turns the board (no teleport into a real room), and the
                 ;; walking bound is off (it would drag the board after a person walking about the room)
                 (if (ps:@ st ar) (turn-step sess world) (tele-step sess f world tm))
                 (seat-step sess world)
                 (unless (ps:@ st ar) (bound-step f world))
                 (ring-step f tm))))))))
 ;; public-22: B or Y (button 5) opens the sky panel 0.9 m ahead at chest height, facing the player,
 ;; or closes it; not in passthrough.  A tile's pick sets the page's Sky menu (as the menu does) and
 ;; shows Loading until the new sky is bound, then the panel closes
 (ps:var panel-down false)
 (setf (ps:@ st panel-opens) 0 (ps:@ st panel-picks) 0)
 (defun panel-step (sess f)
   (when (or (not *ui*) (not (ps:@ *ui* panel))) (return-from panel-step))
   (let ((ss (or (ps:@ sess input-sources) (array))) (on false))
     (dotimes (i (ps:@ ss length))
       (let ((b (and (ps:@ (aref ss i) gamepad) (ps:@ (aref ss i) gamepad buttons))))
         (when (and b (aref b 5) (ps:@ (aref b 5) pressed)) (setf on t))))
     (when (and on (not panel-down))
       (cond ((ps:@ *ui* panel on) (panel-show false))
             ((not (ps:@ st ar))
              (let ((pose (ps:chain f (get-viewer-pose *rs*))))
                (when pose
                  (let* ((p (ps:@ pose transform position)) (m (ps:@ pose transform matrix))
                         (fx (- (aref m 8))) (fz (- (aref m 10))) (l (or (sqrt (+ (* fx fx) (* fz fz))) 1)))
                    (setf fx (/ fx l) fz (/ fz l))
                    (setf (ps:@ *ui* panel tf translation) (vec (+ (ps:@ p x) (* fx 0.9)) (- (+ (ps:@ p y) seat-y) 0.2) (+ (ps:@ p z) (* fz 0.9)))
                          (ps:@ *ui* panel tf rotation) (ps:new (ps:chain -x3-d (-s-f-rotation 0 1 0 (ps:chain -math (atan2 (- fx) (- fz)))))))
                    (panel-show t)
                    (incf (ps:@ st panel-opens))))))))
     (setf panel-down on)))
 (defun panel-show (on)
   (when (or (not *ui*) (not (ps:@ *ui* panel))) (return-from panel-show))
   (setf (ps:@ *ui* panel on) on (ps:@ st panel-on) on)
   (set-sw (ps:@ *ui* panel sw) on)
   (if (not on)
       (progn
         (setf (ps:@ *ui* panel waiting) nil)
         (when (ps:@ *ui* panel cue) (set-sw (ps:@ *ui* panel cue) false)))
       (progn (panel-cue) (panel-mark))))
 ;; the panel's Loading line, made once X_ITE's Text component is in (coordTick asks for it)
 (defun panel-cue ()
   (let ((*p* (and *ui* (ps:@ *ui* panel))))
     (unless *p* (return-from panel-cue nil))
     (when (or (ps:@ *p* cue) (not (eql (ps:@ *co* text) "loaded"))) (return-from panel-cue (ps:@ *p* cue)))
     (ps:try
      (let* ((s (ps:@ *p* scene)) (csw (ps:chain s (create-node "Switch"))) (csh (ps:chain s (create-node "Shape")))
             (cap (ps:chain s (create-node "Appearance"))) (cum (ps:chain s (create-node "UnlitMaterial")))
             (ctx (ps:chain s (create-node "Text"))) (cfs (ps:chain s (create-node "FontStyle"))))
        (setf (ps:@ cfs size) 0.035
              (ps:@ cfs justify) (ps:new (ps:chain -x3-d (-m-f-string "MIDDLE" "MIDDLE")))
              (ps:@ ctx string) (ps:new (ps:chain -x3-d (-m-f-string "Loading...")))
              (ps:@ ctx font-style) cfs (ps:@ cum emissive-color) (col 1 1 1)
              (ps:@ cap material) cum (ps:@ csh appearance) cap (ps:@ csh geometry) ctx (ps:@ csw which-choice) -1)
        (ps:chain csw children (push csh))
        (ps:chain *p* cue-tf children (push csw))
        (setf (ps:@ *p* cue) csw (ps:@ st panel-cue) t))
      (:catch (x) (rec x)))
     (ps:@ *p* cue)))
 (defun panel-mark ()
   (let* ((s (ps:chain document (query-selector "#chess-sky-field select"))) (k (if s (ps:@ s value) ""))
          (tl (aref (ps:chain *ui* panel tiles (filter (lambda (x) (eql (ps:@ x key) k)))) 0)))
     (when tl (setf (ps:@ *ui* panel frame translation) (vec (ps:@ tl x) (ps:@ tl y) -0.004)))))
 (defun panel-pick (k)
   (let ((s (ps:chain document (query-selector "#chess-sky-field select"))))
     (when (or (not s) (not *ui*) (not (ps:@ *ui* panel))) (return-from panel-pick))
     (incf (ps:@ st panel-picks))
     (if (not (eql (ps:@ s value) k))
         (progn
           (setf (ps:@ s value) k)
           (ps:chain s (dispatch-event (ps:new (-event "change" (ps:create bubbles t)))))
           (setf (ps:@ *ui* panel waiting) k)
           (let ((c (panel-cue))) (when c (set-sw c t))))
         (panel-show false))
     (panel-mark)))
 (defun panel-wait ()
   (when (and *ui* (ps:@ *ui* panel) (ps:@ *ui* panel waiting)
              (>= (ps:chain (or (ps:@ st sky) "") (index-of (+ (ps:@ *ui* panel waiting) "-sky"))) 0))
     (panel-show false)))
 (setf (ps:@ st panel-pick) (lambda (k) (panel-pick k)))
 ;; the grip held: the controller's turn about the vertical turns the board about its center
 (ps:var *tn* (ps:create last nil base nil))
 (setf (ps:@ st turned) 0)
 (defun q-of (x y z a) (let ((s (sin (/ a 2)))) (array (* x s) (* y s) (* z s) (cos (/ a 2)))))
 (defun turn-step (sess world)
   (let ((ss (or (ps:@ sess input-sources) (array))) (src nil))
     (dotimes (i (ps:@ ss length))
       (let ((b (and (ps:@ (aref ss i) gamepad) (ps:@ (aref ss i) gamepad buttons) (aref (ps:@ (aref ss i) gamepad buttons) 1))))
         (when (and b (ps:@ b pressed) (or (eql (ps:@ b value) undefined) (>= (ps:@ b value) 0.6)))
           (setf src (aref ss i))
           (break))))
     (let ((m (and src (ps:@ src matrix))))
       (unless m (setf (ps:@ *tn* last) nil) (return-from turn-step))
       (let ((yaw (ps:chain -math (atan2 (- (aref m 8)) (- (aref m 10))))))
         (unless (eql (ps:@ *tn* last) nil)
           (let ((d (- yaw (ps:@ *tn* last))))
             (when (> d pi) (decf d (* 2 pi)))
             (when (< d (- pi)) (incf d (* 2 pi)))
             (when (> (abs d) 0.0005)
               (let ((r (ps:@ world rotation)))
                 (when (eql (ps:@ *tn* base) nil)
                   (setf (ps:@ *tn* base) (array (ps:@ r x) (ps:@ r y) (ps:@ r z) (ps:@ r angle))))
                 (let* ((p (q-of 0 1 0 d)) (q (q-of (ps:@ r x) (ps:@ r y) (ps:@ r z) (ps:@ r angle)))
                        (w (- (* (aref p 3) (aref q 3)) (* (aref p 0) (aref q 0)) (* (aref p 1) (aref q 1)) (* (aref p 2) (aref q 2))))
                        (x (- (+ (* (aref p 3) (aref q 0)) (* (aref p 0) (aref q 3)) (* (aref p 1) (aref q 2))) (* (aref p 2) (aref q 1))))
                        (y (+ (- (* (aref p 3) (aref q 1)) (* (aref p 0) (aref q 2))) (* (aref p 1) (aref q 3)) (* (aref p 2) (aref q 0))))
                        (z (+ (- (+ (* (aref p 3) (aref q 2)) (* (aref p 0) (aref q 1))) (* (aref p 1) (aref q 0))) (* (aref p 2) (aref q 3))))
                        (ang (* 2 (ps:chain -math (acos (max -1 (min 1 w))))))
                        (sn (sqrt (max 0 (- 1 (* w w))))))
                   (setf (ps:@ world rotation)
                         (if (< sn 1d-9)
                             (ps:new (ps:chain -x3-d (-s-f-rotation 0 0 1 0)))
                             (ps:new (ps:chain -x3-d (-s-f-rotation (/ x sn) (/ y sn) (/ z sn) ang)))))
                   (incf (ps:@ st turned) d))))))
         (setf (ps:@ *tn* last) yaw)))))
 ;; public-15b, after Dave on the Quest 3: 'Park-sized board jumps around easily if you touch the
 ;; controllers ... it can jump into the distance or behind me'.  A grip brushed while holding the
 ;; controller aimed a teleport up to 20 m away, behind included, and its release jumped there.
 ;; Now: a teleport only after the grip has been held firmly for 0.3 s with its marker shown, its
 ;; aim kept within 3 m of the board's edge, and the player kept there too; A or X, or a press of
 ;; the thumbstick, takes the player back to the seat
 (ps:var *tele_hold* 300)
 (ps:var *edge* 3)
 (defun bound (*s*) (+ (* *s* 2550) *edge*))
 (defun world-scale (world) (let ((s (ps:@ world scale))) (if s (ps:@ s x) 0.001)))
 (defun clamp-to-board (p world)
   (let ((w (ps:@ world translation)) (*r* (bound (world-scale world))))
     (array (max (- (ps:@ w x) *r*) (min (+ (ps:@ w x) *r*) (aref p 0)))
            (max (- (ps:@ w z) *r*) (min (+ (ps:@ w z) *r*) (aref p 1))))))
 (defun bound-step (f world)
   (let ((pose (ps:chain f (get-viewer-pose *rs*))))
     (unless pose (return-from bound-step))
     (let ((h (ps:@ pose transform position)) (w (ps:@ world translation)) (*r* (bound (world-scale world))) (dx 0) (dz 0))
       (cond ((> (- (ps:@ h x) (ps:@ w x)) *r*) (setf dx (- (ps:@ h x) (ps:@ w x) *r*)))
             ((< (- (ps:@ h x) (ps:@ w x)) (- *r*)) (setf dx (+ (- (ps:@ h x) (ps:@ w x)) *r*))))
       (cond ((> (- (ps:@ h z) (ps:@ w z)) *r*) (setf dz (- (ps:@ h z) (ps:@ w z) *r*)))
             ((< (- (ps:@ h z) (ps:@ w z)) (- *r*)) (setf dz (+ (- (ps:@ h z) (ps:@ w z)) *r*))))
       (when (or dx dz)
         (setf (ps:@ world translation) (vec (+ (ps:@ w x) dx) (ps:@ w y) (+ (ps:@ w z) dz))
               (ps:@ st bounded) (+ (or (ps:@ st bounded) 0) 1))))))
 (ps:var seat-down false)
 (setf (ps:@ st reseats) 0)
 (defun seat-step (sess world)
   (let ((ss (or (ps:@ sess input-sources) (array))) (on false))
     (dotimes (i (ps:@ ss length))
       (let ((b (and (ps:@ (aref ss i) gamepad) (ps:@ (aref ss i) gamepad buttons))))
         (when (and b (or (and (aref b 4) (ps:@ (aref b 4) pressed)) (and (aref b 3) (ps:@ (aref b 3) pressed))))
           (setf on t))))
     (when (and on (not seat-down))
       (let* ((h (ps:chain document (get-element-by-id "chess-3d-size")))
              (a (ps:chain (if h (or (ps:chain h (get-attribute "data-xr")) "") "") (split " ") (filter -boolean) (map -number))))
         (when (eql (ps:@ a length) 4)
           (setf (ps:@ world translation) (vec 0 (aref a 1) (aref a 2)))
           (incf (ps:@ st reseats))
           (setf tele false aim nil)
           (when (ps:@ *tn* base)
             (setf (ps:@ world rotation) (ps:new (ps:chain -x3-d (-s-f-rotation (aref (ps:@ *tn* base) 0) (aref (ps:@ *tn* base) 1)
                                                                               (aref (ps:@ *tn* base) 2) (aref (ps:@ *tn* base) 3))))
                   (ps:@ *tn* base) nil (ps:@ st turned) 0)))))
     (setf seat-down on)))
 (defun walk-step (sess f world dt)
   (when (<= dt 0) (return-from walk-step))
   (let ((ss (or (ps:@ sess input-sources) (array))) (src nil))
     (dotimes (i (ps:@ ss length))
       (let* ((g (ps:@ (aref ss i) gamepad)) (ax (and g (ps:@ g axes))))
         (when (and ax (or (> (abs (or (aref ax 2) 0)) 0.25) (> (abs (or (aref ax 3) 0)) 0.25)))
           (setf src (aref ss i))
           (break))))
     (unless src (return-from walk-step))
     (let ((pose (ps:chain f (get-viewer-pose *rs*))))
       (unless pose (return-from walk-step))
       (let* ((m (ps:@ pose transform matrix))
              (fx (- (aref m 8))) (fz (- (aref m 10))) (fl (sqrt (+ (* fx fx) (* fz fz))))
              (rx (aref m 0)) (rz (aref m 2)) (rl (sqrt (+ (* rx rx) (* rz rz)))))
         (when (or (< fl 1d-6) (< rl 1d-6)) (return-from walk-step))
         (setf fx (/ fx fl) fz (/ fz fl) rx (/ rx rl) rz (/ rz rl))
         (let* ((dz (lambda (a) (if (< (abs a) 0.25) 0 a)))
                (a2 (funcall dz (or (aref (ps:@ src gamepad axes) 2) 0)))
                (a3 (funcall dz (or (aref (ps:@ src gamepad axes) 3) 0)))
                (k (* 1.2 dt))
                (sx (* (+ (* fx (- a3)) (* rx a2)) k))
                (sz (* (+ (* fz (- a3)) (* rz a2)) k))
                (w (ps:@ world translation)))
           (setf (ps:@ world translation) (vec (- (ps:@ w x) sx) (ps:@ w y) (- (ps:@ w z) sz)))
           (incf (ps:@ st walked) (sqrt (+ (* sx sx) (* sz sz))))
           t)))))
 (defun handle-step (sess world)
   (unless held (return-from handle-step))
   (let ((ss (or (ps:@ sess input-sources) (array))) (src nil))
     (dotimes (i (ps:@ ss length))
       (let ((g (ps:@ (aref ss i) gamepad)))
         (when (and g (ps:@ g buttons) (aref (ps:@ g buttons) 0) (ps:@ (aref (ps:@ g buttons) 0) pressed))
           (setf src (aref ss i))
           (break))))
     (let ((m (and src (ps:@ src matrix))))
       (unless m (setf (ps:@ held last) nil) (return-from handle-step))
       (let ((p (array (aref m 12) (aref m 13) (aref m 14))))
         (when (ps:@ held last)
           (let ((w (ps:@ world translation)))
             (setf (ps:@ world translation) (vec (- (+ (ps:@ w x) (aref p 0)) (aref (ps:@ held last) 0))
                                                 (- (+ (ps:@ w y) (aref p 1)) (aref (ps:@ held last) 1))
                                                 (- (+ (ps:@ w z) (aref p 2)) (aref (ps:@ held last) 2))))))
         (setf (ps:@ held last) p)))))
 ;; park size: grip (button 1) aims a teleport at the floor, release jumps there; a comfort ring while walking
 (ps:var tele false)
 (ps:var aim nil)
 (ps:var last-walk nil)
 (defun hide-x-r ()
   (setf tele false aim nil last-walk nil (ps:@ st aim) nil (ps:@ st ring) false)
   (when (and *ui* (ps:@ *ui* aim)) (set-sw (ps:@ *ui* aim sw) false))
   (when (and *ui* (ps:@ *ui* ring)) (set-sw (ps:@ *ui* ring sw) false)))
 (ps:var tele-t0 nil)
 (setf (ps:@ st tele-cancels) 0)
 (defun tele-step (sess f world tm)
   (let ((ss (or (ps:@ sess input-sources) (array))) (src nil))
     (dotimes (i (ps:@ ss length))
       (let* ((g (ps:@ (aref ss i) gamepad)) (b (and g (ps:@ g buttons) (aref (ps:@ g buttons) 1))))
         (when (and b (ps:@ b pressed) (or (eql (ps:@ b value) undefined) (>= (ps:@ b value) 0.6)))
           (setf src (aref ss i))
           (break))))
     (cond (src
            (unless tele (setf tele-t0 tm))
            (setf tele t aim nil)
            (let ((m (ps:@ src matrix)))
              (when (and m (>= (- tm tele-t0) (* *tele_hold* 0.5)))
                (let ((oy (+ (aref m 13) seat-y)) (dy (- (aref m 9))))
                  (when (< dy 0)
                    (let ((tt (/ (- oy) dy)))
                      (when (and (>= tt 0) (< tt 20))
                        (setf aim (clamp-to-board (array (- (aref m 12) (* (aref m 8) tt)) (- (aref m 14) (* (aref m 10) tt))) world)))))))))
           (tele
            (setf tele false)
            (let ((p aim) (hd (- tm (or tele-t0 tm))))
              (setf aim nil tele-t0 nil)
              (when (and p (< hd *tele_hold*)) (setf p nil) (incf (ps:@ st tele-cancels)))
              (when p
                (let ((pose (ps:chain f (get-viewer-pose *rs*))))
                  (when pose
                    (let ((h (ps:@ pose transform position)) (w (ps:@ world translation)))
                      (setf (ps:@ world translation) (vec (- (ps:@ w x) (- (aref p 0) (ps:@ h x))) (ps:@ w y) (- (ps:@ w z) (- (aref p 1) (ps:@ h z)))))
                      (incf (ps:@ st teleports)))))))))
     (when (and *ui* (ps:@ *ui* aim))
       (when aim (setf (ps:@ *ui* aim tf translation) (vec (aref aim 0) 0.03 (aref aim 1))))
       (set-sw (ps:@ *ui* aim sw) (if aim t false)))
     (setf (ps:@ st aim) (if aim (array (aref aim 0) (aref aim 1)) nil))))
 (defun ring-step (f tm)
   (when (or (not *ui*) (not (ps:@ *ui* ring))) (return-from ring-step))
   (let* ((on (and (not (eql last-walk nil)) (< (- tm last-walk) 300)))
          (pose (if on (ps:chain f (get-viewer-pose *rs*)) nil)))
     (if pose
         (let* ((p (ps:@ pose transform position)) (q (ps:@ pose transform orientation))
                (qw (max -1 (min 1 (ps:@ q w)))) (s (sqrt (- 1 (* qw qw)))) (a (* 2 (ps:chain -math (acos qw)))))
           (setf (ps:@ *ui* ring tf translation) (vec (ps:@ p x) (+ (ps:@ p y) seat-y) (ps:@ p z))
                 (ps:@ *ui* ring tf rotation) (if (< s 1d-6)
                                                  (ps:new (ps:chain -x3-d (-s-f-rotation 0 0 1 0)))
                                                  (ps:new (ps:chain -x3-d (-s-f-rotation (/ (ps:@ q x) s) (/ (ps:@ q y) s) (/ (ps:@ q z) s) a))))))
         (setf on false))
     (set-sw (ps:@ *ui* ring sw) on)
     (setf (ps:@ st ring) on)))))
   ;; section 7: the sky's faces, the 3D-or-flat default, the coordinates, the wood board
   (cs-ps
    '(progn
 ;; the sky: the size heading's data-sky (the set's atlas, then the ground's r g b): the atlas
 ;; is cut into its six faces once (3 x 2: front back left, right top bottom; kept as blob
 ;; addresses), bound as a Background in the scene's y-up root, the ground recolored; with
 ;; none, or while the 3D board is hidden (nothing fetched), the scene's own white and green
 (ps:var *sky* (ps:create scene nil key nil node nil mat nil orig nil cut (ps:create)))
 (ps:var *faces* (array "front" "back" "left" "right" "top" "bottom"))
 (setf (ps:@ st sky) "")
 (defun sky-cut (src done)
   (let ((c (aref (ps:@ *sky* cut) src)))
     (when (and c (ps:@ c urls)) (funcall done (ps:@ c urls)) (return-from sky-cut))
     (when c (ps:chain c wait (push done)) (return-from sky-cut))
     (setf c (setf (aref (ps:@ *sky* cut) src) (ps:create urls nil wait (array done))))
     (let ((fin (lambda (u)
                  (if (not u) (delete (aref (ps:@ *sky* cut) src)) (setf (ps:@ c urls) u))
                  (ps:chain c wait (for-each (lambda (f) (funcall f u))))
                  (setf (ps:@ c wait) (array))))
           (img (ps:new (-image))))
       (setf (ps:@ img onerror) (lambda () (funcall fin nil)))
       (setf (ps:@ img onload)
             (lambda ()
               (ps:try
                (let ((w (floor (/ (ps:@ img natural-width) 3))) (h (floor (/ (ps:@ img natural-height) 2)))
                      (out (array)) (left 6))
                  (dotimes (i 6)
                    ((lambda (i)
                       (let ((cv (ps:chain document (create-element "canvas"))))
                         (setf (ps:@ cv width) w (ps:@ cv height) h)
                         (ps:chain cv (get-context "2d") (draw-image img (* (rem i 3) w) (* (floor (/ i 3)) h) w h 0 0 w h))
                         (ps:chain cv (to-blob (lambda (b)
                                                 (setf (aref out i) (if b (ps:chain *url* (create-object-u-r-l b)) nil))
                                                 (when (eql (decf left) 0)
                                                   (funcall fin (if (ps:chain out (every -boolean)) out nil))))
                                               "image/jpeg" 0.95))))
                     i)))
                (:catch (e) (rec e) (funcall fin nil)))))
       (setf (ps:@ img src) src))))
 (defun sky-mat (n d)
   (when (or (not n) (> d 5)) (return-from sky-mat nil))
   (ps:try (when (eql (ps:chain n (get-node-type-name)) "Material") (return-from sky-mat n))
           (:catch (e) (return-from sky-mat nil)))
   (let ((ks (array "children" "appearance" "material")))
     (dotimes (i (ps:@ ks length))
       (let ((c nil))
         (ps:try (setf c (aref n (aref ks i))) (:catch (e)))
         (unless c (continue))
         (if (eql (aref ks i) "children")
             (dotimes (j (ps:@ c length))
               (let ((m (sky-mat (aref c j) (+ d 1))))
                 (when m (return-from sky-mat m))))
             (let ((m2 (sky-mat c (+ d 1))))
               (when m2 (return-from sky-mat m2))))))
     nil))
 ;; public-14: the sky is GEOMETRY, six unlit textured quads inside the world 40 m out, not an X3D
 ;; Background.  On a Quest 2 in a headset session X_ITE 16.2.0's Background drawing (drawSphere
 ;; and drawCube) threw 'Cannot read properties of undefined (reading mode)' every so often, and
 ;; the board came back unlit; the quads are drawn by the ordinary Shape path, as the pieces are.
 ;; The box is built once a scene (bboxSize small, so viewAll and the reset do not fit it), white
 ;; with no sky; once it stands, every Background's transparency is 1, so X_ITE never draws one.
 (ps:var *skyg* (ps:create scene nil tf nil aps (array) tex (array)))
 ;; light from above in the scene's own y-up frame (X_ITE's headlight is switched off in navTick):
 ;; added to whatever scene X_ITE holds, by a tick of its own -- not only once the pieces are set
 ;; up, so no scene is ever drawn unlit (public-14: black after a headset session on a Quest 2,
 ;; and black on the unseated landing)
 ;;
 ;; public-16: the 3D board is the default view at a table, on a screen 700 px wide or more with
 ;; WebGL; the flat board stays one click away and is the default on a phone.  The visitor's own
 ;; choice, made with the switch, is kept in this browser (localStorage).  3D that cannot start
 ;; (no X_ITE browser 15 s after it was shown) falls back to the flat board, with a note
 (ps:var *viewk* "chess-view")
 (ps:var view-done false)
 (ps:var view-on-at nil)
 (setf (ps:@ st view-auto) "" (ps:@ st view-fallback) false)
 (defun view-pref ()
   (let ((p nil))
     (ps:try (setf p (ps:chain local-storage (get-item *viewk*))) (:catch (e)))
     (when (or (eql p "3d") (eql p "2d")) (return-from view-pref p))
     (let ((gl false))
       (ps:try
        (let ((c (ps:chain document (create-element "canvas"))))
          (setf gl (if (or (ps:chain c (get-context "webgl2")) (ps:chain c (get-context "webgl"))) t false)))
        (:catch (e)))
       (if (and gl (>= (ps:@ window inner-width) 700)) "3d" "2d"))))
 (defun view-note (m)
   (let ((e (ps:chain document (get-element-by-id "chess-view-note"))))
     (when e (setf (ps:@ e text-content) (or m "") (ps:@ e style display) (if m "" "none")))))
 (defun view-tick ()
   (let ((cb (ps:chain document (query-selector "#chess-3d-opts input[type=checkbox]"))))
     (unless cb (return-from view-tick))
     (unless (ps:@ cb chess3d-pref)
       (setf (ps:@ cb chess3d-pref) t)
       (ps:chain cb (add-event-listener "change"
                                        (lambda ()
                                          (if (ps:@ cb chess3d-auto)
                                              (setf (ps:@ cb chess3d-auto) false)
                                              (progn
                                                (ps:try (ps:chain local-storage (set-item *viewk* (if (ps:@ cb checked) "3d" "2d")))
                                                        (:catch (e)))
                                                (view-note "")))))))
     (let ((at-table (if (ps:chain document (query-selector "table.chess-board")) t false)))
       ;; a watcher starts on the flat board (public-17: each 3D watcher is a 3D page on the server);
       ;; their own saved choice is left as it is, and the switch is one click away
       (when (and (not view-done) at-table)
         (setf view-done t)
         (let* ((tw (ps:chain document (query-selector "table.chess-board")))
                (watcher (and (if tw t false) (eql (ps:chain tw (get-attribute "data-watcher")) "1")))
                (p (if watcher "2d" (view-pref))))
           (setf (ps:@ st view-auto) p)
           (when (and (eql p "3d") (not (ps:@ cb checked)))
             (setf (ps:@ cb chess3d-auto) t)
             (ps:chain cb (click))
             (setf view-on-at (ps:chain performance (now))))))
       (when (and (ps:@ cb checked) (not (eql view-on-at nil)))
         (let ((v (vp)))
           (cond ((and v (ps:@ v browser) (ps:@ v browser current-scene)) (setf view-on-at nil))
                 ((> (- (ps:chain performance (now)) view-on-at) 15000)
                  (setf view-on-at nil (ps:@ st view-fallback) t (ps:@ cb chess3d-auto) t)
                  (ps:chain cb (click))
                  (view-note "The 3D board could not start in this browser; here is the flat board."))))))))
 ;; the board's coordinates on the 3D board's border, a to h and 1 to 8 as the player sees them:
 ;; the viewer is always on the world's -Y side (the model turns for Black), so only the order flips
 (ps:var *co* (ps:create scene nil side nil tf nil))
 ;; shown3d: the 3D board is on.  The coordinates' fonts and the board's textures are fetched only
 ;; then, never for a visitor who keeps the flat board
 (defun shown3d ()
   (let ((cb (ps:chain document (query-selector "#chess-3d-opts input[type=checkbox]"))))
     (if (and cb (ps:@ cb checked)) t false)))
 (defun coord-tick ()
   (unless (shown3d) (return-from coord-tick))
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from coord-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from coord-tick))
       (let* ((tb (ps:chain document (query-selector "table.chess-board")))
              (side (if tb (or (ps:chain tb (get-attribute "data-side")) "white") "white")))
         (when (and (eql (ps:@ *co* scene) scene) (eql (ps:@ *co* side) side)) (return-from coord-tick))
         (let ((world nil))
           (ps:try (setf world (ps:chain scene (get-named-node (ps:@ v opts world-def)))) (:catch (e)))
           (unless world (return-from coord-tick))
           ;; X_ITE loads its Text component on request (FontStyle and Text are unknown until then)
           (unless (eql (ps:@ *co* text) "loaded")
             (unless (ps:@ *co* text)
               (setf (ps:@ *co* text) "asked")
               (ps:try
                (ps:chain v browser (load-components (ps:chain v browser (get-component "Text" 1)))
                          (then (lambda () (setf (ps:@ *co* text) "loaded"))
                                (lambda (e) (setf (ps:@ *co* text) "failed") (rec e))))
                (:catch (e) (setf (ps:@ *co* text) "failed") (rec e))))
             (return-from coord-tick))
           (ps:try
            (progn
              (when (and (eql (ps:@ *co* scene) scene) (ps:@ *co* tf))
                (let ((c (ps:@ world children)))
                  (do ((i (- (ps:@ c length) 1) (- i 1))) ((< i 0))
                    (when (eql (aref c i) (ps:@ *co* tf)) (ps:chain c (splice i 1)) (break)))))
              (let ((tf (ps:chain scene (create-node "Transform"))))
                (setf (ps:@ tf bbox-center) (vec 0 0 0) (ps:@ tf bbox-size) (vec 1 1 1))
                (let ((fs (ps:chain scene (create-node "FontStyle"))))
                  (setf (ps:@ fs family) (ps:new (ps:chain -x3-d (-m-f-string "SANS"))) (ps:@ fs size) 150
                        (ps:@ fs justify) (ps:new (ps:chain -x3-d (-m-f-string "MIDDLE" "MIDDLE"))))
                  (let ((mat (ps:chain scene (create-node "UnlitMaterial"))))
                    (setf (ps:@ mat emissive-color) (col 0.95 0.9 0.78))
                    (let ((ap (ps:chain scene (create-node "Appearance"))))
                      (setf (ps:@ ap material) mat)
                      (let* ((black (eql side "black")) (*e* 2475)
                             (put (lambda (txt x y)
                                    (let ((tq (ps:chain scene (create-node "Transform"))))
                                      (setf (ps:@ tq translation) (vec x y 4))
                                      (let ((sh (ps:chain scene (create-node "Shape"))) (tx (ps:chain scene (create-node "Text"))))
                                        (setf (ps:@ tx string) (ps:new (ps:chain -x3-d (-m-f-string txt))) (ps:@ tx font-style) fs
                                              (ps:@ sh appearance) ap (ps:@ sh geometry) tx)
                                        (ps:chain tq children (push sh))
                                        (ps:chain tf children (push tq)))))))
                        (dotimes (k 8)
                          (let ((f (if black (- 7 k) k)) (r (if black (- 7 k) k)))
                            (funcall put (ps:chain "abcdefgh" (char-at f)) (* (- k 3.5) 600) (- *e*))
                            (funcall put (-string (+ r 1)) (- *e*) (* (- k 3.5) 600))))
                        (ps:chain world children (push tf))
                        (setf (ps:@ *co* scene) scene (ps:@ *co* side) side (ps:@ *co* tf) tf (ps:@ st coords) 16)))))))
            (:catch (e) (rec e))))))))
 ;; public-16: the 3D board in wood -- maple and walnut squares, a mahogany border, green baize on
 ;; the ground at table-top size (the lawn, colored by the sky, at park size).  The size heading's
 ;; data-board holds the four textures' addresses; they go onto the board's own boxes here, each
 ;; square with its own offset and half-turn of the grain (fixed by the square, so both players
 ;; see the same board), lit like the rest (Material, white under the texture)
 (ps:var *bd* (ps:create scene nil tex nil mats (array) ground nil baize nil table nil))
 (setf (ps:@ st board) "")
 (defun bd-ap (n d)
   (when (or (not n) (> d 4)) (return-from bd-ap nil))
   (let ((ty ""))
     (ps:try (setf ty (ps:chain n (get-node-type-name))) (:catch (e) (return-from bd-ap nil)))
     (when (eql ty "Appearance") (return-from bd-ap n))
     (when (eql ty "Shape") (ps:try (return-from bd-ap (ps:@ n appearance)) (:catch (e) (return-from bd-ap nil))))
     (let ((c nil))
       (ps:try (setf c (ps:@ n children)) (:catch (e)))
       (when c
         (dotimes (j (ps:@ c length))
           (let ((a (bd-ap (aref c j) (+ d 1))))
             (when a (return-from bd-ap a)))))
       nil)))
 (defun board-tick ()
   (unless (shown3d) (return-from board-tick))
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from board-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from board-tick))
       (let ((h (ps:chain document (get-element-by-id "chess-3d-size"))))
         (unless h (return-from board-tick))
         (let ((a (ps:chain (or (ps:chain h (get-attribute "data-board")) "") (split " ") (filter -boolean))))
           (unless (eql (ps:@ a length) 4) (return-from board-tick))
           (let ((world nil))
             (ps:try (setf world (ps:chain scene (get-named-node (ps:@ v opts world-def)))) (:catch (e)))
             (unless world (return-from board-tick))
             (let ((cont nil))
               (ps:try (setf cont (aref (ps:@ (aref (ps:@ world children) 1) children) 0)) (:catch (e)))
               (when (or (not cont) (< (ps:@ cont children length) 66)) (return-from board-tick))
               (unless (eql (ps:@ *bd* scene) scene)
                 (ps:try
                  (let* ((mk (lambda (u s)
                               (let ((tq (ps:chain scene (create-node "ImageTexture"))))
                                 (setf (ps:@ tq url) (ps:new (ps:chain -x3-d (-m-f-string u))))
                                 tq)))
                         (*t* (ps:create light (funcall mk (aref a 0)) dark (funcall mk (aref a 1))
                                         border (funcall mk (aref a 2)) baize (funcall mk (aref a 3))))
                         (white (lambda (ap)
                                  (ps:try (when (ps:@ ap material) (setf (ps:@ ap material diffuse-color) (col 1 1 1)))
                                          (:catch (e))))))
                    (dotimes (i 64)
                      (let ((ap (bd-ap (aref (ps:@ cont children) (+ 2 i)) 0)))
                        (unless ap (continue))
                        (let* ((f (rem i 8)) (r (floor (/ i 8))) (lt (eql (rem (+ f r) 2) 1))
                               (tt (ps:chain scene (create-node "TextureTransform"))))
                          (setf (ps:@ tt translation) (ps:new (ps:chain -x3-d (-s-f-vec2f (/ (rem (* i 37) 101) 101) (/ (rem (* i 61) 103) 103))))
                                (ps:@ tt rotation) (if (rem (* i 13) 2) pi 0)
                                (ps:@ ap texture) (if lt (ps:@ *t* light) (ps:@ *t* dark))
                                (ps:@ ap texture-transform) tt)
                          (funcall white ap))))
                    (let ((bap (bd-ap (aref (ps:@ cont children) 1) 0)))
                      (when bap
                        (let ((bt (ps:chain scene (create-node "TextureTransform"))))
                          (setf (ps:@ bt scale) (ps:new (ps:chain -x3-d (-s-f-vec2f 3 3)))
                                (ps:@ bap texture) (ps:@ *t* border) (ps:@ bap texture-transform) bt)
                          (funcall white bap))))
                    (setf (ps:@ *bd* ground) (bd-ap (aref (ps:@ cont children) 0) 0) (ps:@ *bd* baize) (ps:@ *t* baize)
                          (ps:@ *bd* scene) scene (ps:@ *bd* table) nil (ps:@ st board) "wood"))
                  (:catch (e) (rec e) (return-from board-tick))))
               (let ((tbl (is-table)))
                 ;; public-25: at table-top size the board stands on the park table, so the ground is no longer
                 ;; the baize at table height: the lawn (colored by the sky) goes down to the floor, 7,580 units
                 ;; below the board's top, and six times wider.  Set only when the size changes
                 (when (and (ps:@ *bd* ground) (not (eql tbl (ps:@ *bd* table))))
                   (setf (ps:@ *bd* table) tbl)
                   (ps:try
                    (progn
                      (setf (ps:@ *bd* ground texture) nil (ps:@ *sky* key) nil)
                      (let ((gt (aref (ps:@ cont children) 0)))
                        ;; the lawn's own place kept as numbers: a field read back is the live field, which the
                        ;; first set would change under it
                        (when (and gt (ps:@ gt translation))
                          (unless (eql (ps:@ *bd* gt-scene) scene)
                            (let ((t0 (ps:@ gt translation)) (s0 (ps:@ gt scale)))
                              (setf (ps:@ *bd* gt-scene) scene
                                    (ps:@ *bd* gt0) (array (ps:@ t0 x) (ps:@ t0 y) (ps:@ t0 z) (ps:@ s0 x) (ps:@ s0 y) (ps:@ s0 z)))))
                          (let ((g0 (ps:@ *bd* gt0)))
                            (if tbl
                                (setf (ps:@ gt translation) (vec 0 0 -7590) (ps:@ gt scale) (vec 6 6 1))
                                (setf (ps:@ gt translation) (vec (aref g0 0) (aref g0 1) (aref g0 2))
                                      (ps:@ gt scale) (vec (aref g0 3) (aref g0 4) (aref g0 5))))))))
                    (:catch (e) (rec e)))
                   (setf (ps:@ st board) (if tbl "wood, table" "wood, lawn")))))))))))
 (ps:var *lt* (ps:create scene nil nodes (array)))
 (setf (ps:@ st lights) 0 (ps:@ st light-mode) "" (ps:@ st headlight) nil)))
   ;; section 8: the lighting, the texture guard, the sky box, the platform, skyTick, tick and its observer, vp and eye
   (cs-ps
    '(progn
 ;; the lighting (public-14): the size heading's data-light, 'auto' unless the page's Lighting menu
 ;; says otherwise.  Auto is the sun and fill on a desktop, and the sun ALONE, with some ambient,
 ;; in the Quest browser: there the board and pieces came out black under the sun and fill
 ;; (public-13), the headlight lit the pieces but grazed the board dark at a level gaze in a
 ;; headset (public-14), and the Adreno GPU may mishandle more than one light.  Both at once
 ;; washes a desktop out, so it is only a setting to try
 (defun light-mode ()
   (let* ((h (ps:chain document (get-element-by-id "chess-3d-size")))
          (m (if h (or (ps:chain h (get-attribute "data-light")) "auto") "auto")))
     (when (eql m "auto")
       (setf m (if (ps:chain (ps:regex "/OculusBrowser|Quest/i") (test (or (ps:@ navigator user-agent) ""))) "sun1" "sun")))
     (setf (ps:@ st light-mode) m)
     m))
 ;; X_ITE 16.2.0 sets x3d_TextureCoordinateGenerator[i].mode for every textured Shape
 ;; (X3DSingleTextureCoordinateNode.setShaderUniforms); on the Quest's Adreno GPU the shader in use
 ;; has no such uniform (a compiler drops uniforms a shader does not use), and the read threw
 ;; 'Cannot read properties of undefined (reading mode)'.  Guarded once a page: where the uniform is
 ;; missing the shader does not use it, so the call is skipped (public-15)
 (setf (ps:@ st tex-gen-guard) "" (ps:@ st tex-gen-skips) 0)
 (defun tex-gen-guard (scene)
   (when (ps:@ st tex-gen-guard) (return-from tex-gen-guard))
   (ps:try
    (let* ((n (ps:chain scene (create-node "TextureCoordinate")))
           (o (if (and n (ps:@ n get-value)) (ps:chain n (get-value)) nil))
           (p o))
      (ps:while (and p (not (ps:chain -object prototype has-own-property (call p "setShaderUniforms"))))
        (setf p (ps:chain -object (get-prototype-of p))))
      (unless p (setf (ps:@ st tex-gen-guard) "not found") (return-from tex-gen-guard))
      (let ((f (ps:@ p set-shader-uniforms)))
        (setf (ps:@ p set-shader-uniforms)
              (lambda (gl shader i)
                (block guard
                  (let ((a (and shader (ps:@ shader x3d_-texture-coordinate-generator))))
                    (when (or (not a) (not (aref a (or i 0))))
                      (incf (ps:@ st tex-gen-skips))
                      (return-from guard))
                    (ps:chain f (apply this arguments))))))
        (setf (ps:@ st tex-gen-guard) "on")))
    (:catch (e) (setf (ps:@ st tex-gen-guard) (+ "error: " (and e (ps:@ e message)))))))
 (defun light-tick ()
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from light-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from light-tick))
       (unless (eql (ps:@ *lt* scene) scene)
         (let ((nl 0))
           (setf (ps:@ *lt* nodes) (array))
           (ps:chain (array (array (array -0.35 -1 -0.45) 0.95) (array (array 0.5 -0.25 0.8) 0.45))
                     (for-each (lambda (*l*)
                                 (ps:try
                                  (let ((dl (ps:chain scene (create-node "DirectionalLight"))))
                                    (setf (ps:@ dl direction) (vec (aref (aref *l* 0) 0) (aref (aref *l* 0) 1) (aref (aref *l* 0) 2))
                                          (ps:@ dl intensity) (aref *l* 1) (ps:@ dl global) t)
                                    (ps:chain scene root-nodes (push dl))
                                    (ps:chain *lt* nodes (push dl))
                                    (incf nl))
                                  (:catch (x) (rec x))))))
           (setf (ps:@ *lt* scene) scene (ps:@ st lights) nl)))
       ;; the modes: sun (the sun and fill, Gouraud), sun1 (the sun alone with some ambient: one light, for
       ;; a GPU that mishandles more than one; Automatic in the Quest browser), phong (the sun and fill,
       ;; lit per pixel), headlight, both
       (tex-gen-guard scene)
       (let* ((m (light-mode)) (two (or (eql m "sun") (eql m "phong") (eql m "both"))) (one (eql m "sun1")))
         (ps:chain *lt* nodes
                   (for-each (lambda (dl i)
                               (let ((on (or two (and one (eql i 0)))))
                                 (ps:try (unless (eql (ps:@ dl on) on) (setf (ps:@ dl on) on)) (:catch (e)))
                                 (let ((amb (if (and one (eql i 0)) 0.35 0)))
                                   (ps:try (unless (eql (ps:@ dl ambient-intensity) amb) (setf (ps:@ dl ambient-intensity) amb))
                                           (:catch (e))))))))
         (setf (ps:@ st lights-on) (if two 2 (if one 1 0)))
         (let ((shade (if (eql m "phong") "PHONG" "GOURAUD")))
           (ps:try (unless (eql (ps:chain v browser (get-browser-option "Shading")) shade)
                     (ps:chain v browser (set-browser-option "Shading" shade)))
                   (:catch (e))))))))
 (defun sky-box (scene world)
   (when (and (eql (ps:@ *skyg* scene) scene) (ps:@ *skyg* tf)) (return-from sky-box *skyg*))
   (let* ((*h* 40000)
          (*l* (lambda (p) (vec (* (aref p 0) *h*) (* (- (aref p 2)) *h*) (* (aref p 1) *h*))))
          ;; corners in the scene's y-up root frame (front is -Z, toward Black), texture (0,0)(1,0)(1,1)(0,1);
          ;; the world turns them z-up: (x,y,z) is (x,-z,y) in it
          (*q* (array (array (array -1 -1 -1) (array 1 -1 -1) (array 1 1 -1) (array -1 1 -1))
                      (array (array 1 -1 1) (array -1 -1 1) (array -1 1 1) (array 1 1 1))
                      (array (array -1 -1 1) (array -1 -1 -1) (array -1 1 -1) (array -1 1 1))
                      (array (array 1 -1 -1) (array 1 -1 1) (array 1 1 1) (array 1 1 -1))
                      (array (array -1 1 -1) (array 1 1 -1) (array 1 1 1) (array -1 1 1))
                      (array (array -1 -1 1) (array 1 -1 1) (array 1 -1 -1) (array -1 -1 -1))))
          (tf (ps:chain scene (create-node "Transform"))))
     (setf (ps:@ tf translation) (vec 0 0 1600) (ps:@ tf bbox-center) (vec 0 0 0) (ps:@ tf bbox-size) (vec 1 1 1))
     (let ((aps (array)) (tex (array)))
       (ps:chain *q*
                 (for-each (lambda (q)
                             (let ((sh (ps:chain scene (create-node "Shape"))) (ap (ps:chain scene (create-node "Appearance")))
                                   (m (ps:chain scene (create-node "UnlitMaterial"))) (tx (ps:chain scene (create-node "ImageTexture")))
                                   (fs (ps:chain scene (create-node "IndexedFaceSet"))) (co (ps:chain scene (create-node "Coordinate")))
                                   (tc (ps:chain scene (create-node "TextureCoordinate"))))
                               (setf (ps:@ co point) (ps:new (ps:chain -x3-d (-m-f-vec3f (funcall *l* (aref q 0)) (funcall *l* (aref q 1))
                                                                                       (funcall *l* (aref q 2)) (funcall *l* (aref q 3)))))
                                     (ps:@ tc point) (ps:new (ps:chain -x3-d (-m-f-vec2f (ps:new (ps:chain -x3-d (-s-f-vec2f 0 0)))
                                                                                       (ps:new (ps:chain -x3-d (-s-f-vec2f 1 0)))
                                                                                       (ps:new (ps:chain -x3-d (-s-f-vec2f 1 1)))
                                                                                       (ps:new (ps:chain -x3-d (-s-f-vec2f 0 1))))))
                                     (ps:@ fs coord) co (ps:@ fs tex-coord) tc
                                     (ps:@ fs coord-index) (ps:new (ps:chain -x3-d (-m-f-int32 0 1 2 3 -1))) (ps:@ fs solid) false
                                     (ps:@ tx repeat-s) false (ps:@ tx repeat-t) false (ps:@ m emissive-color) (col 1 1 1)
                                     (ps:@ ap material) m (ps:@ sh appearance) ap (ps:@ sh geometry) fs)
                               (ps:chain tf children (push sh))
                               (ps:chain aps (push ap))
                               (ps:chain tex (push tx))))))
       (ps:chain world children (push tf))
       (setf (ps:@ *skyg* scene) scene (ps:@ *skyg* tf) tf (ps:@ *skyg* aps) aps (ps:@ *skyg* tex) tex)
       *skyg*)))
 ;; every Background in the scene, wherever it stands (GWL's white one is not a root node), to a
 ;; depth of 6; kept per scene, so the walk is done once
 (ps:var *bgs* (ps:create scene nil list (array)))
 (defun sky-bgs-off (scene v)
   (unless (eql (ps:@ *bgs* scene) scene)
     (let ((all (array)))
       ;; walk calls itself, so it is bound before the function is made (a let's own init cannot see it)
       (let ((walk nil))
         (setf walk (lambda (n d)
                      (block wk
                        (when (or (not n) (> d 6)) (return-from wk))
                        (let ((ty ""))
                          (ps:try (setf ty (ps:chain n (get-node-type-name))) (:catch (e) (return-from wk)))
                          (when (or (eql ty "Background") (eql ty "TextureBackground"))
                            (when (< (ps:chain all (index-of n)) 0) (ps:chain all (push n)))
                            (return-from wk))
                          (let ((c nil))
                            (ps:try (setf c (ps:@ n children)) (:catch (e)))
                            (when c
                              (dotimes (j (ps:@ c length)) (funcall walk (aref c j) (+ d 1)))))))))
         (dotimes (i (ps:@ scene root-nodes length)) (funcall walk (aref (ps:@ scene root-nodes) i) 0)))
       (setf (ps:@ *bgs* scene) scene (ps:@ *bgs* list) all)))
   (let ((n 0))
     (ps:chain *bgs* list (for-each (lambda (b)
                                      (ps:try (progn (unless (eql (ps:@ b transparency) 1) (setf (ps:@ b transparency) 1))
                                                     (incf n))
                                              (:catch (e))))))
     n))
 ;; what stands under the board, by the sky's kind (data-sky's fifth word).  space (public-19): a
 ;; round stone platform 7.6 m across, its top flush with the squares' undersides, now a 64-sided
 ;; disc (public-20; the Cylinder was faceted); indoor (public-20): a round floor of the room's
 ;; color whose rim fades into the sky's own floor; ar (passthrough, public-20): nothing, the real
 ;; floor.  Each hides the lawn; at table-top size the baize stays, except in passthrough
 (ps:var *pf* (ps:create scene nil sw nil floor-col nil on nil rgb ""))
 (setf (ps:@ st platform) "")
 (defun disc (scene rings n z side)
   (let ((*p* (array)) (*i* (array)) (*a* (array)) (r nil))
     (ps:chain *p* (push (vec 0 0 z)))
     (ps:chain *a* (push (aref (aref rings 0) 1)))
     (ps:chain rings (for-each (lambda (rg)
                                 (dotimes (i n)
                                   (let ((a (/ (* 2 pi i) n)))
                                     (ps:chain *p* (push (vec (* (aref rg 0) (cos a)) (* (aref rg 0) (sin a)) z)))
                                     (ps:chain *a* (push (aref rg 1))))))))
     (dotimes (i n) (ps:chain *i* (push 0 (+ 1 i) (+ 1 (rem (+ i 1) n)) -1)))
     (do ((k 1 (+ k 1))) ((>= k (ps:@ rings length)))
       (let ((b0 (+ 1 (* (- k 1) n))) (b1 (+ 1 (* k n))))
         (dotimes (i n)
           (let ((j (rem (+ i 1) n)))
             (ps:chain *i* (push (+ b0 i) (+ b1 i) (+ b1 j) (+ b0 j) -1))))))
     (when side
       (let ((top (+ 1 (* (- (ps:@ rings length) 1) n))) (base (ps:@ *p* length)))
         (setf r (aref (aref rings (- (ps:@ rings length) 1)) 0))
         (dotimes (i n)
           (let ((a2 (/ (* 2 pi i) n)))
             (ps:chain *p* (push (vec (* r (cos a2)) (* r (sin a2)) (- z side))))
             (ps:chain *a* (push 1))))
         (dotimes (i n)
           (let ((j2 (rem (+ i 1) n)))
             (ps:chain *i* (push (+ top i) (+ base i) (+ base j2) (+ top j2) -1))))))
     (let ((fs (ps:chain scene (create-node "IndexedFaceSet"))) (co (ps:chain scene (create-node "Coordinate"))))
       (setf (ps:@ co point) (ps:chain -reflect (construct (ps:@ -x3-d -m-f-vec3f) *p*))
             (ps:@ fs coord) co
             (ps:@ fs coord-index) (ps:chain -reflect (construct (ps:@ -x3-d -m-f-int32) *i*))
             (ps:@ fs solid) false (ps:@ fs crease-angle) 0.5)
       (ps:create fs fs alpha *a*))))
 (defun disc-shape (scene d mat)
   (let ((sh (ps:chain scene (create-node "Shape"))) (ap (ps:chain scene (create-node "Appearance"))))
     (setf (ps:@ ap material) mat (ps:@ sh appearance) ap (ps:@ sh geometry) (ps:@ d fs))
     sh))
 (defun plat-step (scene world gnd k)
   (let* ((w (ps:chain k (split " ") (filter -boolean))) (kind (or (aref w 4) "")) (tbl (is-table))
          ;; public-25: at table-top size too, the platform or the floor stands under the table, moved down
          ;; to the floor and ten times wider (PF.tf), set only when the size changes
          (want (cond ((eql kind "ar") "ar") ((eql kind "space") "stone") ((eql kind "indoor") "floor") (t ""))))
     (when (and (ps:@ *pf* tf) (not (eql (ps:@ *pf* tbl) tbl)))
       (setf (ps:@ *pf* tbl) tbl)
       (ps:try (setf (ps:@ *pf* tf translation) (if tbl (vec 0 0 (+ -7580 600)) (vec 0 0 0))
                     (ps:@ *pf* tf scale) (if tbl (vec 10 10 10) (vec 1 1 1)))
               (:catch (e) (rec e))))
     (unless (eql (ps:@ *pf* scene) scene)
       (setf (ps:@ *pf* on) nil (ps:@ *pf* scene) scene (ps:@ *pf* sw) nil (ps:@ *pf* tf) nil (ps:@ *pf* floor-col) nil (ps:@ *pf* rgb) "")
       (ps:try
        (let ((sw (ps:chain scene (create-node "Switch"))))
          (setf (ps:@ sw which-choice) -1)
          (let ((sm (ps:chain scene (create-node "Material"))))
            (setf (ps:@ sm diffuse-color) (col 0.27 0.27 0.29) (ps:@ sm specular-color) (col 0.12 0.12 0.12))
            (ps:chain sw children (push (disc-shape scene (disc scene (array (array 3800 1)) 64 -60 40) sm)))
            (let ((fd (disc scene (array (array 3600 1) (array 6400 0)) 64 -58 0))
                  (cc (ps:chain scene (create-node "ColorRGBA"))) (fm (ps:chain scene (create-node "Material"))))
              (setf (ps:@ fd fs color) cc (ps:@ *pf* floor-col) (ps:create node cc alpha (ps:@ fd alpha)))
              (ps:chain sw children (push (disc-shape scene fd fm)))
              (let ((ptf (ps:chain scene (create-node "Transform"))))
                (ps:chain ptf children (push sw))
                (ps:chain world children (push ptf))
                (setf (ps:@ *pf* tf) ptf (ps:@ *pf* tbl) nil (ps:@ *pf* sw) sw)))))
        (:catch (e) (rec e))))
     (when (and (eql want "floor") (ps:@ *pf* floor-col))
       (let ((rgb (ps:chain w (slice 1 4) (join " "))))
         (unless (eql rgb (ps:@ *pf* rgb))
           (setf (ps:@ *pf* rgb) rgb)
           (ps:try
            (let ((c (ps:chain w (slice 1 4) (map -number))))
              (setf (ps:@ *pf* floor-col node color)
                    (ps:chain -reflect (construct (ps:@ -x3-d -m-f-color-r-g-b-a)
                                                  (ps:chain *pf* floor-col alpha
                                                            (map (lambda (al) (ps:new (ps:chain -x3-d (-s-f-color-r-g-b-a (aref c 0) (aref c 1) (aref c 2) al))))))))))
            (:catch (e) (rec e))))))
     (when (eql want (ps:@ *pf* on)) (return-from plat-step))
     (setf (ps:@ *pf* on) want (ps:@ st platform) want)
     (ps:try
      (progn
        (when (ps:@ *pf* sw)
          (setf (ps:@ *pf* sw which-choice) (if (eql want "stone") 0 (if (eql want "floor") 1 -1))))
        (let ((gm (sky-mat gnd 0)))
          (when gm (setf (ps:@ gm transparency) (if want 1 0)))))
      (:catch (e) (rec e)))))
 (defun sky-tick ()
   (let ((v (vp)))
     (when (or (not v) (not (ps:@ v browser)) (eql (typeof -x3-d) "undefined")) (return-from sky-tick))
     (let ((scene (ps:@ v browser current-scene)))
       (unless scene (return-from sky-tick))
       (let ((h (ps:chain document (get-element-by-id "chess-3d-size"))))
         (unless h (return-from sky-tick))
         (let* ((cb (ps:chain document (query-selector "#chess-3d-opts input[type=checkbox]")))
                (wd (and (ps:@ v opts) (ps:@ v opts world-def))) (world nil))
           (when wd (ps:try (setf world (ps:chain scene (get-named-node wd))) (:catch (e))))
           (let ((gnd nil))
             (ps:try (setf gnd (aref (ps:@ (aref (ps:@ (aref (ps:@ world children) 1) children) 0) children) 0)) (:catch (e)))
             (unless gnd (return-from sky-tick))
             (let ((*g* (sky-box scene world)))
               (setf (ps:@ st sky-backgrounds-off) (sky-bgs-off scene v))
               (let* ((k (if (and cb (ps:@ cb checked)) (or (ps:chain h (get-attribute "data-sky")) "") ""))
                      (ar (eql (aref (ps:chain k (split " ") (filter -boolean)) 4) "ar")))
                 ;; public-28b: passthrough chosen during a VR session waits for the next session (a VR
                 ;; session cannot turn into one): the sky, ground and table stay until then
                 (setf (ps:@ st ar-waiting) false)
                 (when (and ar (xr-on) (not (eql (ps:@ st xr-mode) "IMMERSIVE_AR")))
                   (setf k (or (ps:@ *sky* key) "") ar false (ps:@ st ar-waiting) t))
                 (setf (ps:@ st ar) ar)
                 ;; the textures' mode (stone or wood) waits with the sky: st.texLive is data-tex as it was
                 (unless (ps:@ st ar-waiting)
                   (setf (ps:@ st tex-live) (or (ps:chain h (get-attribute "data-tex")) "")))
                 (let ((nt (ps:chain document (get-element-by-id "chess-sky-wait"))))
                   (when nt
                     (let ((d (if (ps:@ st ar-waiting) "" "none")))
                       (unless (eql (ps:@ nt style display) d) (setf (ps:@ nt style display) d)))))
                 ;; passthrough (public-20): no sky at all, and the headset button asks for immersive-ar (X_ITE's
                 ;; XRSessionMode option); the mode changes only outside a headset session
                 (let* ((s (if ar 1d-6 (if (and (xr-on) (is-table)) 10 1))) (sc (ps:@ *g* tf scale)))
                   (when (or (not sc) (not (eql (ps:@ sc x) s))) (setf (ps:@ *g* tf scale) (vec s s s))))
                 (let ((mode (if ar "IMMERSIVE_AR" "IMMERSIVE_VR")))
                   (when (and (not (xr-on)) (not (eql (ps:@ st xr-mode) mode)))
                     (ps:try (progn (ps:chain v browser (set-browser-option "XRSessionMode" mode))
                                    (setf (ps:@ st xr-mode) mode))
                             (:catch (e) (rec e)))))
                 (plat-step scene world gnd k)
                 (when (and (eql scene (ps:@ *sky* scene)) (eql k (ps:@ *sky* key))) (return-from sky-tick))
                 (unless (eql scene (ps:@ *sky* scene))
                   (setf (ps:@ *sky* mat) (sky-mat gnd 0) (ps:@ *sky* orig) nil)
                   (when (ps:@ *sky* mat)
                     (let ((c (ps:@ *sky* mat diffuse-color)))
                       (setf (ps:@ *sky* orig) (array (ps:@ c r) (ps:@ c g) (ps:@ c b))))))
                 (let ((a (ps:chain k (split " ") (filter -boolean))))
                   (setf (ps:@ *sky* scene) scene (ps:@ *sky* key) k (ps:@ st sky) "")
                   (ps:chain *g* aps (for-each (lambda (ap) (setf (ps:@ ap texture) nil))))
                   (cond ((and (>= (ps:@ a length) 4) (not ar))
                          (when (ps:@ *sky* mat)
                            (setf (ps:@ *sky* mat diffuse-color) (ps:new (ps:chain -x3-d (-s-f-color (+ (aref a 1)) (+ (aref a 2)) (+ (aref a 3)))))))
                          (sky-cut (aref a 0)
                                   (lambda (u)
                                     (unless (or (not u) (not (eql (ps:@ *sky* scene) scene)) (not (eql (ps:@ *sky* key) k)))
                                       (ps:try
                                        (progn
                                          (dotimes (i 6)
                                            (setf (ps:@ (aref (ps:@ *g* tex) i) url) (ps:new (ps:chain -x3-d (-m-f-string (aref u i))))
                                                  (ps:@ (aref (ps:@ *g* aps) i) texture) (aref (ps:@ *g* tex) i)))
                                          (setf (ps:@ st sky) (aref a 0)))
                                        (:catch (e) (rec e)))))))
                         ((and (ps:@ *sky* mat) (ps:@ *sky* orig))
                          (setf (ps:@ *sky* mat diffuse-color)
                                (ps:new (ps:chain -x3-d (-s-f-color (aref (ps:@ *sky* orig) 0) (aref (ps:@ *sky* orig) 1) (aref (ps:@ *sky* orig) 2))))))))))))))))
 (defun tick ()
   (ps:try (unless (xr-on) (hide-x-r)) (:catch (e) (rec e)))
   (ps:try (fps-tick) (:catch (e) (rec e)))
   (ps:try (nav-tick) (:catch (e) (rec e)))
   (ps:try (light-tick) (:catch (e) (rec e)))
   (ps:try (view-tick) (:catch (e) (rec e)))
   (ps:try (coord-tick) (:catch (e) (rec e)))
   (ps:try (board-tick) (:catch (e) (rec e)))
   (ps:try (diag-tick) (:catch (e) (rec e)))
   (ps:try (seat-tick) (:catch (e) (rec e)))
   (ps:try (sky-tick) (:catch (e) (rec e)))
   (ps:try (panel-wait) (:catch (e) (rec e)))
   (ps:try (piece-tick) (:catch (e) (rec e)))
   (ps:try (lm-tick) (:catch (e) (rec e)))
   (ps:try (refresh) (:catch (e) (rec e))))
 (ps:var mo-q false)
 (ps:try
  (ps:chain (ps:new (-mutation-observer
                     (lambda (rs)
                       (unless (ps:chain rs (every (lambda (r)
                                                     (let ((tg (ps:@ r target)))
                                                       (and tg (ps:@ tg closest) (ps:chain tg (closest "#chess-3d-error,#chess-3d-fps")))))))
                         (unless mo-q
                           (setf mo-q t)
                           (set-timeout (lambda () (setf mo-q false) (tick)) 0))))))
            (observe (ps:@ document body)
                     (ps:create subtree t child-list t attributes t attribute-filter (array "data-dests" "data-k" "data-c"))))
  (:catch (e) (ps:chain console (warn "chess3d observer" e))))
 (defun vp ()
   (let ((g (ps:@ window *gwl_xite*)))
     (when (or (not g) (not (ps:@ g viewports))) (return-from vp nil))
     (let* ((v (ps:@ g viewports))
            (ks (if (ps:chain -array (is-array v)) nil (ps:chain -object (keys v))))
            (l (if ks (ps:chain ks (map (lambda (k) (aref v k)))) v)))
       (dotimes (i (ps:@ l length))
         (when (and (aref l i) (ps:@ (aref l i) browser))
           (setf *vpid* (if (not (eql (ps:@ (aref l i) id) undefined)) (ps:@ (aref l i) id) (if ks (aref ks i) i)))
           (return-from vp (aref l i))))
       nil)))
 (defun eye ()
   (let ((g (ps:@ window *gwl_xite*)))
     (when (or (not g) (not (eql (typeof (ps:@ g pose)) "function"))) (return-from eye nil))
     (let ((p nil))
       (ps:try (setf p (ps:chain g (pose *vpid*))) (:catch (e) (return-from eye nil)))
       (when (or (not p) (not (ps:@ p position))) (return-from eye nil))
       (let* ((q (ps:@ p position))
              (qx (if (not (eql (ps:@ q x) undefined)) (ps:@ q x) (aref q 0)))
              (qy (if (not (eql (ps:@ q y) undefined)) (ps:@ q y) (aref q 1)))
              (qz (if (not (eql (ps:@ q z) undefined)) (ps:@ q z) (aref q 2)))
              (*e* (ps:create x qx y (- qz) z qy))
              (tb (ps:chain document (query-selector ".chess-board"))))
         (when (and tb (eql (ps:chain tb (get-attribute "data-side")) "black"))
           (setf (ps:@ *e* x) (- (ps:@ *e* x)) (ps:@ *e* y) (- (ps:@ *e* y))))
         *e*))))))
   ;; section 9 (public-28): the last move's marks and the opponent's move made plain
   (cs-ps
    '(progn
 ;; The last move (the table's data-last, its from and to) marked on the board: two amber squares
 ;; under the selection's yellow.  An opponent's move -- any move, for a watcher -- comes in
 ;; bright and fades over 3 s to the quiet mark that stays until the next move; its piece pulses
 ;; twice over 1.2 s (emissive amber; a material the check cue holds is left to the cue); and in a
 ;; headset each controller gives a short buzz, unless the speaker button is off.  st.last,
 ;; st.lastBright, st.pulses, st.buzzes and st.buzzTries are for probes.
 (ps:var *lm* (ps:create scene nil marks nil key "" ply nil t0 0 bright false running false))
 (ps:var lm-sess nil)
 (ps:var lm-pulse nil)
 (setf (ps:@ st last) "" (ps:@ st last-bright) false (ps:@ st pulses) 0 (ps:@ st buzzes) 0 (ps:@ st buzz-tries) 0)
 (defun lm-mark (sc)
   (let ((sw (ps:chain sc (create-node "Switch"))) (tf (ps:chain sc (create-node "Transform")))
         (s (ps:chain sc (create-node "Shape"))) (a (ps:chain sc (create-node "Appearance")))
         (m (ps:chain sc (create-node "Material"))) (b (ps:chain sc (create-node "Box"))))
     (setf (ps:@ sw which-choice) -1
           (ps:@ m diffuse-color) (col 1 0.72 0.2) (ps:@ m transparency) 0.55
           (ps:@ a material) m (ps:@ b size) (vec 560 560 12) (ps:@ s appearance) a (ps:@ s geometry) b
           (ps:@ tf translation) (vec 0 0 8))
     (ps:chain tf children (push s))
     (ps:chain sw children (push tf))
     (ps:chain -p-cont children (push sw))
     (ps:create sw sw tf tf mat m)))
 (defun lm-marks ()
   ;; made once a scene, in the board's container beside the pieces
   (unless (and (ps:@ *lm* marks) (eql (ps:@ *lm* scene) *ps*))
     (setf (ps:@ *lm* marks) (array (lm-mark *ps*) (lm-mark *ps*))
           (ps:@ *lm* scene) *ps* (ps:@ *lm* key) "" (ps:@ *lm* ply) nil (ps:@ *lm* bright) false))
   (ps:@ *lm* marks))
 (defun lm-shade (k)
   ;; K 1 is the bright mark, 0 the quiet one
   (dolist (mk (ps:@ *lm* marks))
     (setf (ps:@ mk mat transparency) (- 0.55 (* 0.4 k))
           (ps:@ mk mat emissive-color) (col (* 0.6 k) (* 0.42 k) (* 0.1 k))))
   (setf (ps:@ st last-bright) (> k 0)))
 (defun lm-shapes (n out)
   (let ((ty (ps:chain n (get-node-type-name))))
     (cond ((eql ty "Shape") (ps:chain out (push n)))
           ((or (eql ty "Transform") (eql ty "Group"))
            (dotimes (i (ps:@ n children length)) (lm-shapes (aref (ps:@ n children) i) out)))))
   out)
 (defun lm-held (m)
   (let ((cue (ps:@ window chess-cue)))
     (if (and cue (ps:@ cue holds) (ps:chain cue (holds m))) t false)))
 (defun lm-pulse-start (sq)
   (let ((n (ps:chain st (node sq))))
     (when n
       (setf lm-pulse (ps:create mats (ps:chain (lm-shapes n (array)) (map (lambda (s) (ps:@ s appearance material))))
                                 t0 (ps:chain performance (now))))
       (incf (ps:@ st pulses)))))
 (defun lm-frame ()
   (let ((now (ps:chain performance (now))) (more false))
     (when lm-pulse
       (let ((u (/ (- now (ps:@ lm-pulse t0)) 1200)))
         (if (>= u 1)
             (progn
               (dolist (m (ps:@ lm-pulse mats)) (unless (lm-held m) (setf (ps:@ m emissive-color) (col 0 0 0))))
               (setf lm-pulse nil))
             ;; sin(2 pi u) squared: two pulses in the 1.2 s
             (let ((k (* 0.55 (expt (sin (* 2 pi u)) 2))))
               (dolist (m (ps:@ lm-pulse mats)) (unless (lm-held m) (setf (ps:@ m emissive-color) (col k (* 0.7 k) (* 0.18 k)))))
               (setf more t)))))
     (when (ps:@ *lm* bright)
       (let ((u (/ (- now (ps:@ *lm* t0)) 3000)))
         (if (>= u 1)
             (progn (lm-shade 0) (setf (ps:@ *lm* bright) false))
             (progn (lm-shade (- 1 u)) (setf more t)))))
     (if more (next-frame lm-frame) (setf (ps:@ *lm* running) false))))
 (defun lm-buzz ()
   (let ((cue (ps:@ window chess-cue)))
     (when (and lm-sess (xr-on) (not (and cue (eql (ps:@ cue on) false))))
       (let ((ss (or (ps:@ lm-sess input-sources) (array))))
         (dotimes (i (ps:@ ss length))
           (let* ((g (ps:@ (aref ss i) gamepad))
                  (h (and g (ps:@ g haptic-actuators) (aref (ps:@ g haptic-actuators) 0))))
             (incf (ps:@ st buzz-tries))
             (when (and h (ps:@ h pulse))
               (ps:try (progn (ps:chain h (pulse 0.4 60)) (incf (ps:@ st buzzes))) (:catch (e) nil)))))))))
 (defun lm-tick ()
   (unless (xr-on) (setf lm-sess nil))
   ;; public-28b: frames still asked of a session that has ended go to the window
   (when (and (not lm-sess) (> (ps:@ frame-q length) 0))
     (let ((q frame-q))
       (setf frame-q (array))
       (dolist (g q) (request-animation-frame g))))
   (let ((tb (ps:chain document (query-selector "table.chess-board"))))
     (when (and tb *ps* -p-cont (shown3d))
       (let* ((marks (lm-marks))
              (last (or (ps:chain tb (get-attribute "data-last")) ""))
              (ply (ps:chain tb (get-attribute "data-ply")))
              (key (+ ply "|" last)))
         (unless (eql key (ps:@ *lm* key))
           (let ((prev (ps:@ *lm* ply)) (a (ps:chain last (split " ") (filter -boolean))))
             (setf (ps:@ *lm* key) key (ps:@ *lm* ply) ply (ps:@ st last) last)
             (if (not (eql (ps:@ a length) 2))
                 (progn (dolist (mk marks) (set-sw (ps:@ mk sw) false))
                        (setf (ps:@ *lm* bright) false))
                 (let ((fresh (and (not (eql prev nil)) (eql (parse-int ply 10) (+ (parse-int prev 10) 1))))
                       (own (eql (parse-int ply 10) (ps:@ window chess-own-ply))))
                   (dotimes (j 2)
                     (let ((q (parse-int (aref a j) 10)))
                       (setf (ps:@ (aref marks j) tf translation) (vec (sq-x q) (sq-y q) 8))
                       (set-sw (ps:@ (aref marks j) sw) t)))
                   (if (and fresh (not own))
                       (progn
                         (setf (ps:@ *lm* bright) t (ps:@ *lm* t0) (ps:chain performance (now)))
                         (lm-shade 1)
                         (lm-pulse-start (parse-int (aref a 1) 10))
                         (lm-buzz)
                         (unless (ps:@ *lm* running)
                           (setf (ps:@ *lm* running) t)
                           (next-frame lm-frame)))
                       (progn (setf (ps:@ *lm* bright) false) (lm-shade 0)))))))))))))
   ;; the furniture and the stone board (public-25)
   (cs-ps
    '(progn
 ;; public-25: outdoors the board is stone and, at table-top size, stands on a stone park table
 ;; with a stool at each side; indoors the board stays wood and the table and stools are walnut;
 ;; in passthrough there is no table (the player sets the board on a real one).  Both take the
 ;; piece-texture script's atlas nodes (window.chessTex.texture): a square or the border reads
 ;; its atlas's stone half through a TextureTransform (s across a third of the half, offset per
 ;; square; t inside the half), carrara light, nero lifted dark, the border nero at 0.55; the
 ;; furniture is the mesh files' kinds T and S, its (u v) laid like a piece's, a tile a third of
 ;; its height.  Everything is set when it changes, never per tick.  st.furniture and
 ;; st.stoneBoard say what stands, for probes.
 (ps:var *fu* (ps:create scene nil key nil sw nil on nil mesh nil bscene nil bkey nil orig nil))
 (setf (ps:@ st furniture) "" (ps:@ st stone-board) "")
 (defun fu-words (attr)
   (let ((h (ps:chain document (get-element-by-id "chess-3d-size"))))
     (if h (ps:chain (or (ps:chain h (get-attribute attr)) "") (split " ") (filter -boolean)) (array))))
 (defun fu-tt (sc ss ts base)
   (let* ((e (/ 4 2048)) (sp (- 0.5 (* 2 e))) (x (ps:chain sc (create-node "TextureTransform"))))
     (setf (ps:@ x scale) (ps:new (ps:chain -x3-d (-s-f-vec2f ss sp)))
           (ps:@ x translation) (ps:new (ps:chain -x3-d (-s-f-vec2f ts (/ (+ base e) sp)))))
     x))
 (defun stone-board (sc cont w b outdoor)
   ;; the wood is the 3D script's own (boardTick, once a scene): kept here to put back indoors
   (unless (eql (ps:@ *fu* bscene) sc)
     (let ((o (array)))
       (dotimes (i 65)
         (let ((ap (bd-ap (aref (ps:@ cont children) (+ 1 i)) 0)))
           (ps:chain o (push (if (and ap (ps:@ ap material))
                                 (ps:create ap ap tex (ps:@ ap texture) tt (ps:@ ap texture-transform)
                                            d (ps:chain -array (of (ps:@ ap material diffuse-color r)
                                                                   (ps:@ ap material diffuse-color g)
                                                                   (ps:@ ap material diffuse-color b))))
                                 nil)))))
       (setf (ps:@ *fu* bscene) sc (ps:@ *fu* orig) o (ps:@ *fu* bkey) nil)))
   (let ((key (if outdoor "stone" "wood")))
     (unless (eql (ps:@ *fu* bkey) key)
       (let ((tw (ps:chain window chess-tex (texture sc w))) (tb (ps:chain window chess-tex (texture sc b))))
         (dotimes (i 65)
           (let ((o (aref (ps:@ *fu* orig) i)))
             (when o
               (let ((ap (ps:@ o ap)))
                 (if outdoor
                     (if (eql i 0)
                         (setf (ps:@ ap texture) tb
                               (ps:@ ap texture-transform) (fu-tt sc 1 0 0)
                               (ps:@ ap material diffuse-color) (col 0.55 0.55 0.55))
                         (let* ((q (- i 1)) (f (rem q 8)) (r (floor (/ q 8))) (light (eql (rem (+ f r) 2) 1)))
                           (setf (ps:@ ap texture) (if light tw tb)
                                 (ps:@ ap texture-transform) (fu-tt sc (/ 1 3) (* 3 (/ (rem (* q 37) 101) 101)) 0)
                                 (ps:@ ap material diffuse-color) (col 1 1 1))))
                     (setf (ps:@ ap texture) (ps:@ o tex)
                           (ps:@ ap texture-transform) (ps:@ o tt)
                           (ps:@ ap material diffuse-color) (col (aref (ps:@ o d) 0) (aref (ps:@ o d) 1) (aref (ps:@ o d) 2)))))))))
       (setf (ps:@ *fu* bkey) key (ps:@ st stone-board) key))))
 (defun fu-shape (sc g tex base)
   (let ((s (ps:chain sc (create-node "Shape"))) (a (ps:chain sc (create-node "Appearance")))
         (m (ps:chain sc (create-node "Material"))) (ts (ps:chain sc (create-node "IndexedTriangleSet")))
         (co (ps:chain sc (create-node "Coordinate"))) (no (ps:chain sc (create-node "Normal")))
         (tc (ps:chain sc (create-node "TextureCoordinate")))
         (uv (aref g "t")) (um 0) (vm 0) (e (/ 4 2048)) (mf (ps:new (ps:chain -x3-d (-m-f-vec2f)))))
     (do ((i 0 (+ i 2))) ((>= i (ps:@ uv length)))
       (setf um (max um (aref uv i)) vm (max vm (aref uv (+ i 1)))))
     (let* ((sp (- 0.5 (* 2 e))) (tile (/ vm 3)) (ku (/ (/ (max 1 (ps:chain -math (round (/ um tile)))) um) 3)))
       (do ((i 0 (+ i 2))) ((>= i (ps:@ uv length)))
         (ps:chain mf (push (ps:new (ps:chain -x3-d (-s-f-vec2f (* (aref uv i) ku)
                                                              (+ base e (* sp (min 1 (/ (aref uv (+ i 1)) vm)))))))))))
     (setf (ps:@ co point) (ps:@ g -p) (ps:@ no vector) (ps:@ g -n) (ps:@ tc point) mf
           (ps:@ ts solid) false (ps:@ ts normal-per-vertex) t (ps:@ ts index) (ps:@ g -i)
           (ps:@ ts coord) co (ps:@ ts normal) no (ps:@ ts tex-coord) tc
           (ps:@ m diffuse-color) (col 1 1 1) (ps:@ a material) m (ps:@ a texture) tex
           (ps:@ s appearance) a (ps:@ s geometry) ts)
     s))
 (defun furniture (sc cont w b outdoor want)
   (let ((tk (and *pmesh* (kind-data *pmesh* "T"))) (sk (and *pmesh* (kind-data *pmesh* "S")))
         (key (if outdoor "stone" "wood")))
     (when (and want tk sk (not (and (eql (ps:@ *fu* scene) sc) (eql (ps:@ *fu* key) key) (eql (ps:@ *fu* mesh) *pmesh*))))
       ;; (re)built for this scene, these meshes and this material
       (when (and (ps:@ *fu* sw) (eql (ps:@ *fu* scene) sc))
         (let ((c (ps:@ cont children)))
           (do ((k (- (ps:@ c length) 1) (- k 1))) ((< k 0))
             (when (eql (aref c k) (ps:@ *fu* sw)) (ps:chain c (splice k 1))))))
       (let* ((sw (ps:chain sc (create-node "Switch"))) (g (ps:chain sc (create-node "Group")))
              (tex (ps:chain window chess-tex (texture sc w))) (base (if outdoor 0 0.5)))
         ;; outdoors carrara (the White atlas's lower half), indoors walnut (the Black atlas's upper)
         (unless outdoor (setf tex (ps:chain window chess-tex (texture sc b))))
         (setf (ps:@ sw which-choice) -1)
         (ps:chain sw children (push g))
         (ps:chain g children (push (fu-shape sc (aref (ps:@ tk groups) 0) tex base)))
         (dolist (y (array -6500 6500))
           (let ((tf (ps:chain sc (create-node "Transform"))))
             (setf (ps:@ tf translation) (vec 0 y 0))
             (ps:chain tf children (push (fu-shape sc (aref (ps:@ sk groups) 0) tex base)))
             (ps:chain g children (push tf))))
         (ps:chain cont children (push sw))
         (setf (ps:@ *fu* sw) sw (ps:@ *fu* scene) sc (ps:@ *fu* key) key (ps:@ *fu* mesh) *pmesh* (ps:@ *fu* on) nil)))
     (when (and (ps:@ *fu* sw) (eql (ps:@ *fu* scene) sc))
       (let ((on (and want t)))
         (unless (eql (ps:@ *fu* on) on)
           (setf (ps:@ *fu* on) on)
           (set-sw (ps:@ *fu* sw) on)
           (setf (ps:@ st furniture) (if on (+ key " table") "")))))))
 (defun fu-tick ()
   (when (shown3d)
     (let* ((v (vp)) (sc (and v (ps:@ v browser) (ps:@ v browser current-scene)))
            ;; public-28b: data-tex as the sky has it live (held while passthrough waits)
            (tx (if (eql (ps:@ st tex-live) undefined)
                    (fu-words "data-tex")
                    (ps:chain (ps:@ st tex-live) (split " ") (filter -boolean)))))
       (when (and sc (eql (ps:@ tx length) 3) (ps:@ window chess-tex) (ps:@ window chess-tex texture)
                  (eql (ps:@ *bd* scene) sc))
         (let* ((world (ps:chain sc (get-named-node (ps:@ v opts world-def))))
                (cont (aref (ps:@ (aref (ps:@ world children) 1) children) 0))
                (outdoor (eql (aref tx 2) "outdoor"))
                ;; public-28b: the live passthrough (sky-tick's st.ar), not only the choice
                (ar (if (ps:@ st ar) t false)))
           (when (and cont (>= (ps:@ cont children length) 66))
             (stone-board sc cont (aref tx 0) (aref tx 1) outdoor)
             (furniture sc cont (aref tx 0) (aref tx 1) outdoor (and (is-table) (not ar)))))))))
 (set-interval (lambda () (ps:try (fu-tick) (:catch (e) (rec e)))) 300)))
   ;; the page's own tick, every 300 ms
   (cs-ps '(set-interval tick 300))
   "})();"))

(defparameter *cs-page-body-js*
  (cs-ps
   '(progn
     (defun banner (m)
       (let ((b (ps:chain document (get-element-by-id "chess-net"))))
         (unless b
           (setf b (ps:chain document (create-element "div")))
           (setf (ps:@ b id) "chess-net"
                 (ps:@ b style css-text) "position:fixed;top:0;left:0;right:0;z-index:10000;background:#fbbf24;color:#1f2937;text-align:center;padding:8px 12px;font-weight:bold")
           (ps:chain document body (append-child b)))
         (setf (ps:@ b text-content) m)))
     (defun unbanner ()
       (let ((b (ps:chain document (get-element-by-id "chess-net"))))
         (when b (ps:chain b (remove)))))
     ;; why the page is incomplete, from the browser's own record of the ajax script requests
     (defun why ()
       (let ((w ""))
         (ps:try
          (ps:chain (or (ps:chain performance (get-entries-by-type "resource")) (array))
                    (for-each
                     (lambda (e)
                       (when (ps:chain (ps:regex "/gdlajax/i") (test (ps:@ e name)))
                         (let ((s (ps:@ e response-status)))
                           (setf w (if s
                                       (if (eql s 429)
                                           " (the server refused a script: too many requests from this address)"
                                           (+ " (a script came back " s ")"))
                                       " (a script did not arrive)")))))))
          (:catch (x)))
         (or w " (a script of the page did not load)")))
     (defun put (id v)
       (let ((e (ps:chain document (get-element-by-id id))))
         (when e
           (setf (ps:@ e value) v)
           (ps:chain e (dispatch-event (ps:new (-event "change")))))))
     (defun link-for (tt)
       (let ((q (ps:new (-u-r-l-search-params (ps:@ location search)))))
         (cond ((ps:chain q (get "d"))
                (+ (ps:@ location origin) "/prompt-lab/d/" (ps:chain q (get "d"))
                   "?d=" (ps:chain q (get "d")) "&table=" tt))
               ((ps:chain q (get "session"))
                (+ (ps:@ location origin) "/prompt-lab/app?session=" (ps:chain q (get "session"))
                   "&table=" tt))
               (t
                (+ (ps:@ location origin) "/chaturanga?"
                   (if (ps:chain q (get "backend"))
                       (+ "backend=" (encode-u-r-i-component (ps:chain q (get "backend"))) "&")
                       "")
                   "table=" tt)))))
     ;; public-19b: at a table the address bar shows the table's share link, never the page's
     ;; own session address (which acts as this page); a reload or a copied address opens a new
     ;; page for the same table, and the seat follows the browser's key
     (defun url ()
       (let* ((tb (ps:chain document (query-selector "table.chess-board")))
              (tt (and tb (ps:chain tb (get-attribute "data-table")))))
         (when (and tt (ps:@ history replace-state))
           (let ((l (link-for tt)))
             (unless (eql (ps:@ location href) l)
               (ps:try (ps:chain history (replace-state (ps:@ history state) "" l))
                       (:catch (x))))))))
     (defun fill ()
       (let ((e (ps:chain document (query-selector ".chess-link-box"))))
         (when e
           (let ((tt (ps:chain e (get-attribute "data-table"))))
             (when tt
               (ps:chain local-storage (set-item "chess-table" tt))
               (let ((l (link-for tt)))
                 (unless (eql (ps:@ e value) l) (setf (ps:@ e value) l))))))))
     (defun look ()
       (let ((seated (not (not (ps:chain document (query-selector ".chess-seated"))))))
         (dolist (id (array "chess-setup" "chess-namebox" "chess-hero"))
           (let ((s (ps:chain document (get-element-by-id id))))
             (when s (setf (ps:@ s style display) (if seated "none" "")))))
         (setf (ps:@ document title)
               (if (ps:chain document (query-selector ".chess-myturn")) "Your move - Chess" "Chess"))
         (let ((n (ps:chain document (query-selector ".chess-local-note")))
               (b (ps:chain document (query-selector ".chess-link-box"))))
           (when (and n b (ps:@ b value))
             (let ((h ""))
               (ps:try (setf h (ps:@ (ps:new (-u-r-l (ps:@ b value))) hostname))
                       (:catch (x)))
               (setf (ps:@ n style display)
                     (if (or (eql h "localhost") (eql h "127.0.0.1")) "" "none")))))))
     (defun tick () (fill) (look) (url))
     (ps:var last-beat nil)
     (ps:var still 0)
     (defun recent ()
       (< (- (ps:chain -date (now))
             (parse-int (or (ps:chain session-storage (get-item "chess-reload")) "0") 10))
          120000))
     ;; the watchdog: the page's beat attribute stuck for three looks means the stream is gone;
     ;; reload, unless the visitor is typing or a reload was tried in the last two minutes
     (defun dog ()
       (let* ((e (ps:chain document (query-selector "[data-beat]")))
              (b (if e (ps:chain e (get-attribute "data-beat")) "")))
         (if (and (not (eql last-beat nil)) (eql b last-beat))
             (incf still)
             (setf still 0))
         (setf last-beat b)
         (if (< still 3)
             (unbanner)
             (progn
               (banner "Connection lost. Reconnecting...")
               (let ((ae (ps:@ document active-element)))
                 (unless (or (and ae (or (eql (ps:@ ae tag-name) "TEXTAREA")
                                         (and (eql (ps:@ ae tag-name) "INPUT")
                                              (not (ps:chain (ps:regex "/^(button|checkbox|radio|submit|hidden)$/")
                                                             (test (ps:@ ae type)))))))
                             (recent))
                   (ps:chain (fetch (ps:@ location href) (ps:create :cache "no-store"))
                             (then (lambda (r)
                                     (when (and (ps:@ r ok) (not (recent)))
                                       (ps:chain session-storage
                                                 (set-item "chess-reload" (-string (ps:chain -date (now)))))
                                       (ps:chain location (reload)))))
                             (catch (lambda ())))))))))
     ;; no gdlAjax: a script of the page did not arrive; reload up to three times, slower each time
     (if (not (eql (typeof gdl-ajax) "function"))
         (let ((tries (or (parse-int (or (ps:chain session-storage (get-item "chess-retry")) "0") 10) 0)))
           (if (>= tries 3)
               (banner (+ "The page did not load completely" (why) ". Please reload in a minute."))
               (progn
                 (banner (+ "The page did not load completely" (why) ". Reloading..."))
                 (ps:chain session-storage (set-item "chess-retry" (-string (+ tries 1))))
                 (set-timeout (lambda () (ps:chain location (reload)))
                              (aref (array 8000 20000 45000) tries)))))
         (progn
           (ps:chain session-storage (remove-item "chess-retry"))
           ;; the visitor key: 16 random characters, kept in the browser
           (let ((k (ps:chain local-storage (get-item "chess-visitor"))))
             (when (or (not k) (not (ps:chain (ps:regex "/^[a-z0-9]{16}$/") (test k))))
               (setf k "")
               (let ((c "abcdefghijklmnopqrstuvwxyz0123456789")
                     (a (ps:new (-uint8-array 16))))
                 (ps:chain crypto (get-random-values a))
                 (dotimes (i 16) (setf k (+ k (aref c (rem (aref a i) 36))))))
               (ps:chain local-storage (set-item "chess-visitor" k)))
             (let* ((p (ps:new (-u-r-l-search-params (ps:@ location search))))
                    (tt (or (ps:chain p (get "table")) (ps:chain local-storage (get-item "chess-table")) "")))
               (when tt (ps:chain local-storage (set-item "chess-table" tt)))
               (let ((nm (or (ps:chain local-storage (get-item "chess-name")) "")))
                 (put (ps:@ ids key) k)
                 (let ((ne (ps:chain document (get-element-by-id (ps:@ ids name)))))
                   (when ne
                     (setf (ps:@ ne value) nm)
                     (ps:chain ne (add-event-listener
                                   "input"
                                   (lambda () (ps:chain local-storage (set-item "chess-name" (ps:@ ne value))))))))
                 (when nm (put (ps:@ ids name) nm))
                 (set-timeout (lambda ()
                                (when tt (put (ps:@ ids table) tt))
                                (set-timeout (if (ps:chain p (get "table")) arrive-link arrive) 400))
                              300))))
           (setf (ps:@ window chess-link-for) link-for)
           (setf (ps:@ window chess-show3d)
                 (lambda ()
                   (let ((c (ps:chain document (query-selector "#chess-3d-opts input[type=checkbox]"))))
                     (when (and c (not (ps:@ c checked))) (ps:chain c (click))))
                   (let ((o (ps:chain document (get-element-by-id "chess-3d-opts"))))
                     (when (and o (ps:@ o scroll-into-view))
                       (ps:chain o (scroll-into-view (ps:create :behavior "smooth" :block "start")))))))
           (setf (ps:@ window chess-copy)
                 (lambda ()
                   (let ((e (ps:chain document (query-selector ".chess-link-box"))))
                     (when e
                       (ps:chain e (select))
                       (if (ps:@ navigator clipboard)
                           (ps:chain navigator clipboard (write-text (ps:@ e value)))
                           (ps:chain document (exec-command "copy")))))))
           (set-interval dog 10000)
           (set-interval poll 10000)
           (set-timeout poll 1500)
           (set-interval tick 500)
           (tick))))))

(defun cs-page-js (poll-call arrive-call link-call key-id name-id table-id arrive-key-call link-key-call)
  "The page's small script: the visitor key and table from the browser, arrival, the link.
The arrival calls carry the key, name and table fields with them (or the key alone when the
page shows no name and table fields), so the server has them before it seats anyone: sent as
separate changes, a slow server could take the arrival first and seat no one.

The calls are the server's own ajax JS, so they stay in this small preamble as text; the body
is Parenscript, compiled once at load (*cs-page-body-js*), and finds the control ids in ids."
  (format nil "(function(){
function ev(){return {target:document.body,preventDefault:function(){},stopPropagation:function(){}};}
function poll(){var event=ev();~a}
function fields(){return !!document.getElementById('~a')&&!!document.getElementById('~a');}
function arrive(){var event=ev();if(fields()){~a}else{~a}}
function arriveLink(){var event=ev();if(fields()){~a}else{~a}}
var ids={key:'~a',name:'~a',table:'~a'};
~a
})();" poll-call name-id table-id arrive-call arrive-key-call link-call link-key-call
          key-id name-id table-id *cs-page-body-js*))

(defparameter *cs-skies*
  '(("park-midday" "Park, midday" "0.585 0.67 0.36")
    ("park-golden-hour" "Park, golden hour" "0.384 0.393 0.213")
    ("park-overcast" "Park, overcast" "0.459 0.615 0.292")
    ("mountains" "Mountain meadow" "0.401 0.499 0.27")
    ("ocean" "Headland over the sea" "0.523 0.548 0.364")
    ("lake-garden-morning" "Lake garden, morning" "0.352 0.45 0.286")
    ("charbagh-garden" "Charbagh garden" "0.458 0.531 0.362")
    ("canal-city" "Canal quay" "0.372 0.421 0.474")
    ;; public-19: space, a ship's bridge, Mars
    ("deep-space" "Deep space" "0.2 0.2 0.22" :space)
    ("orbit" "High orbit" "0.2 0.2 0.22" :space)
    ("starship-bridge" "Starship bridge" "0.159 0.136 0.155" :indoor
     "Sky based on artwork made with Grok (xAI).")
    ("mars-dust-sky" "Mars, dusty sky" "0.45 0.365 0.303" nil
     "Sky based on a NASA/JPL-Caltech/MSSS image (Curiosity, PIA20332).")
    ("mars-violet-sky" "Mars, violet sky" "0.609 0.368 0.347" nil
     "Sky based on a NASA/JPL-Caltech/MSSS image (Curiosity, PIA20332).")
    ;; public-20: no sky at all -- the headset's passthrough shows the real room
    ("room" "Your room: passthrough (best on Quest 3)" "0 0 0" :ar))
  "The skies of the 3D board: the set's name, its label in the menu, the ground's
diffuseColor measured from the set's own ground (two raised after the in-page look, where
the page's lights made the plane read darker than the photo ground), then optionally its
kind and its credit line.  Kind :space has no ground: at life size the lawn goes and the
board stands on a round stone platform; :indoor gives a round floor of the room's color that
fades into the sky's own; :ar (public-20) has no file and no ground: the headset session is
asked as immersive-ar, and the passthrough shows the real room around the board.  A
credit line shows under the 3D board while a set made from someone else's image is chosen.
Each set is one file, <set>-sky.jpg: its six 1024 px faces in a 3 x 2 grid (front back
left, then right top bottom), which the page's script cuts apart.  Made by us with an
open-weights model (FLUX.2 klein 4B, Apache-2.0); the seeded ones are credited.")

(defparameter *cs-board-files* '("board-light.jpg" "board-dark.jpg" "board-border.jpg" "table-baize.jpg")
  "The 3D board's textures (public-16, from tmp-shots/chess-textures, tileable, 1024 px): maple
for the light squares, walnut for the dark, mahogany for the border, green baize for the
ground at table-top size.  The page's script puts them on the board's boxes.")

;;; public-24: the pieces' textures.  Two atlas files, one per side, each 1024 x 2048: the indoor
;;; material on top, the outdoor one below (White boxwood over carrara, Black walnut over
;;; nero-marquina with its levels lifted, out = 46 + 0.82 v); each half holds its material tiled
;;; K x K (wood 4, stone 3), so a tile is about 350 mm (wood) or 467 mm (stone) on a piece.
;;; Outdoor skies take the stone, indoor ones (the starship bridge, passthrough, no sky) the wood.
;;; The size heading's data-tex gives the two files and the mode; the script below binds them.
(defparameter *cs-piece-tex-files* '("pieces-white.jpg" "pieces-black.jpg")
  "The pieces' texture atlases (public-24), made by tmp-shots/chess-lab/mkatlas.js.")

(defun cs-tex-indoor? (key)
  "True for a sky the pieces take their indoor (wood) texture under: a set of kind :indoor,
passthrough (:ar), or no sky."
  (let ((s (assoc key *cs-skies* :test #'equal)))
    (or (null s) (member (fourth s) '(:indoor :ar)))))

(defun cs-tex-data (key)
  "The size heading's data-tex for sky KEY: the White and the Black atlas's addresses, then
indoor or outdoor."
  (cs-amp (format nil "~{~a~^ ~} ~:[outdoor~;indoor~]"
                  (mapcar #'cs-sky-url *cs-piece-tex-files*) (cs-tex-indoor? key))))

;;; The pieces' textures in the browser (public-24).  Every 300 ms: for each piece on the board
;;; (window.chess3d's node and uvOf, its Shapes in the order built), any Shape not bound for the
;;; present scene and mode gets its side's ImageTexture (one a scene) and a TextureCoordinate from
;;; the mesh's kept (u v), lengths along the surface in about mm.  u runs round the piece: it is
;;; scaled to a whole number of tiles round each Shape, so the seam closes (repeatS on).  v runs
;;; up the profile, at most 1,334 mm: it is laid inside the mode's half of the atlas, inset 4 px
;;; from the half's edges (repeatT off), so no Shape reads the other material.  A sky switch
;;; changes only the coordinates.  The side and each Shape's shade come from the build
;;; (window.chess3d's sideOf and shadeOf).  The material's diffuse goes to the shade (1, or a cut's
;;; 0.45), kept as its chessBase, which the check cue restores to; a material the cue has tinted
;;; (its red emissive on) keeps the cue's diffuse.  window.chessTex is its state, for probes.
(defparameter *cs-piece-tex-js*
  (cs-ps
   '((lambda ()
       (let ((tx (ps:create :mode nil :applied 0 :shapes 0 :rebinds 0 :err "" :scene nil))
             (nodes (ps:create)) (cur-scene nil)
             (lv 1400) (e (/ 4 2048)))
         (setf (ps:@ window chess-tex) tx)
         (defun vp ()
           (let ((g (ps:@ window -g-w-l_-x-i-t-e)))
             (when (and g (ps:@ g viewports))
               (let* ((v (ps:@ g viewports))
                      (l (if (ps:chain -array (is-array v))
                             v
                             (ps:chain -object (keys v) (map (lambda (k) (aref v k)))))))
                 (dotimes (i (ps:@ l length))
                   (when (and (aref l i) (ps:@ (aref l i) browser))
                     (return-from vp (aref l i))))))
             nil))
         (defun shapes-of (n out)
           (let ((ty (ps:chain n (get-node-type-name))))
             (cond ((eql ty "Shape") (ps:chain out (push n)))
                   ((or (eql ty "Transform") (eql ty "Group"))
                    (dotimes (i (ps:@ n children length))
                      (shapes-of (aref (ps:@ n children) i) out)))))
           out)
         (defun spec ()
           (let* ((h (ps:chain document (get-element-by-id "chess-3d-size")))
                  ;; public-28b: the 3D script's live copy when it has one (held while passthrough waits)
                  (live (and (ps:@ window chess3d) (ps:@ window chess3d tex-live)))
                  (a (cond ((and live (not (eql live ""))) (ps:chain live (split " ")))
                           (h (ps:chain (or (ps:chain h (get-attribute "data-tex")) "") (split " ")))
                           (t (array)))))
             (if (eql (ps:@ a length) 3)
                 (ps:create :w (aref a 0) :b (aref a 1) :mode (aref a 2))
                 nil)))
         (defun texture (sc url)
           (unless (eql sc cur-scene)
             (setf cur-scene sc nodes (ps:create)))
           (or (aref nodes url)
               (let ((t1 (ps:chain sc (create-node "ImageTexture"))))
                 (setf (ps:@ t1 url) (ps:new (ps:chain -x3-d (-m-f-string url)))
                       (ps:@ t1 repeat-s) t
                       (ps:@ t1 repeat-t) false
                       (aref nodes url) t1)
                 t1)))
         (defun coords (uv indoor)
           (let* ((k (if indoor 4 3)) (tile (/ lv k)) (umax 0)
                  (base (if indoor 0.5 0)) (span (- 0.5 (* 2 e)))
                  (mf (ps:new (ps:chain -x3-d (-m-f-vec2f)))))
             (do ((a 0 (+ a 2))) ((>= a (ps:@ uv length)))
               (when (> (aref uv a) umax) (setf umax (aref uv a))))
             (let ((ku (if (> umax 0)
                           (/ (/ (max 1 (ps:chain -math (round (/ umax tile)))) umax) k)
                           (/ 1 lv))))
               (do ((a 0 (+ a 2))) ((>= a (ps:@ uv length)))
                 (ps:chain mf (push (ps:new (ps:chain -x3-d (-s-f-vec2f (* (aref uv a) ku)
                                                                        (+ base e (* span (min 1 (/ (aref uv (+ a 1)) lv))))))))))
               mf)))
         (defun bind ()
           (let ((s (spec)) (st (ps:@ window chess3d)) (v (vp)))
             (when (and s st (ps:@ st node) (ps:@ st uv-of) v (ps:@ v browser current-scene))
               (let ((sc (ps:@ v browser current-scene)) (indoor (eql (ps:@ s mode) "indoor")))
                 (unless (eql (ps:@ tx mode) (ps:@ s mode))
                   (when (ps:@ tx mode) (incf (ps:@ tx rebinds)))
                   (setf (ps:@ tx mode) (ps:@ s mode)))
                 (dotimes (i 64)
                   (let ((n (ps:chain st (node i))) (uvs (ps:chain st (uv-of i))))
                     (when (and n uvs (ps:@ st side-of) (ps:@ st shade-of))
                       (let* ((sh (shapes-of n (array))) (body (aref sh 0)))
                         (when (and body (not (and (eql (ps:@ body chess-tex-mode) (ps:@ s mode))
                                                   (eql (ps:@ body chess-tex-scene) sc))))
                           ;; the side and the shades from the build (sideOf, shadeOf), never from a
                           ;; material, which the check cue may have tinted
                           (let ((white (eql (ps:chain st (side-of i)) "w"))
                                 (shades (or (ps:chain st (shade-of i)) (array))))
                             (dotimes (j (min (ps:@ sh length) (ps:@ uvs length)))
                               (let* ((x (aref sh j)) (uv (aref uvs j)) (m (ps:@ x appearance material))
                                      (shade (or (aref shades j) 1)))
                                 (when uv
                                   (let ((tc (ps:chain sc (create-node "TextureCoordinate"))))
                                     (setf (ps:@ tc point) (coords uv indoor)
                                           (ps:@ x geometry tex-coord) tc
                                           (ps:@ x appearance texture) (texture sc (if white (ps:@ s w) (ps:@ s b)))))
                                   ;; the diffuse to the shade, unless the check cue has it tinted (its red
                                   ;; emissive on): then the cue restores to chessBase when it lets go
                                   (unless (> (ps:@ m emissive-color r) 0.01)
                                     (setf (ps:@ m diffuse-color) (ps:new (ps:chain -x3-d (-s-f-color shade shade shade)))))
                                   (setf (ps:@ m chess-base) (array shade shade shade))
                                   (incf (ps:@ tx shapes)))))
                             (setf (ps:@ body chess-tex-mode) (ps:@ s mode)
                                   (ps:@ body chess-tex-scene) sc)
                             (incf (ps:@ tx applied))))))))))))
         ;; public-25: the stone board and the table-top furniture bind the same texture nodes
         (setf (ps:@ tx texture) texture)
         (set-interval (lambda ()
                         (ps:try (bind)
                                 (:catch (x) (setf (ps:@ tx err) (+ "" (or (ps:@ x message) x))))))
                       300)))))
  "The pieces' textures (public-24), in Parenscript.")

(defparameter *cs-piece-files* '((:fine . "pieces-fine.json") (:coarse . "pieces-coarse.json"))
  "The pieces' meshes by detail (public-18): (cs-piece-json DETAIL) written to the file, which
the lab's files door serves; cs-write-piece-files in piece-files.lisp makes them in-house.")

(defun cs-piece-data ()
  "The size heading's data-pieces: the fine and the coarse meshes' addresses, space-separated."
  (cs-amp (format nil "~{~a~^ ~}" (mapcar (lambda (f) (cs-sky-url (cdr f))) *cs-piece-files*))))

(defun cs-board-data ()
  "The size heading's data-board: the four textures' addresses, space-separated."
  (cs-amp (format nil "~{~a~^ ~}" (mapcar #'cs-sky-url *cs-board-files*))))

(defun cs-sky-files ()
  "Every sky's file name, for the app's public-files (the passthrough choice has none)."
  (loop for s in *cs-skies* unless (eq (fourth s) :ar) collect (format nil "~a-sky.jpg" (first s))))

(defun cs-sky-url (name)
  "The address of the uploaded file NAME: the lab's own-file-url when this file is
compiled in a session or deployment (found at run time, so the file also loads in-house
under an older lab), else the in-house folder."
  (let ((f (and (find-package :prompt-lab) (find-symbol "OWN-FILE-URL-FOR" :prompt-lab))))
    (or (and f (fboundp f)
             (ignore-errors (funcall f (package-name (symbol-package 'cs-sky-url)) name)))
        (format nil "/chaturanga-files/~a" name))))

(defun cs-sky-data (key)
  "The size heading's data-sky for sky KEY: the set's file's address, the ground's r g b,
then its kind (space, indoor, or nothing), space-separated, & written as &amp; (the page
writes attributes as they are); empty for no sky."
  (let ((s (assoc key *cs-skies* :test #'equal)))
    (cond ((null s) "")
          ;; passthrough: no file; the fifth word tells the page's script
          ((eq (fourth s) :ar) "- 0 0 0 ar")
          (t (cs-amp (format nil "~a ~a~@[ ~(~a~)~]" (cs-sky-url (format nil "~a-sky.jpg" (first s))) (third s)
                             (fourth s)))))))

(defun cs-sky-credit (key)
  "The credit line of sky KEY, or nil."
  (fifth (assoc key *cs-skies* :test #'equal)))

(defun cs-amp (s)
  "S with each & written as &amp;."
  (with-output-to-string (o)
    (loop for c across s do (if (char= c #\&) (write-string "&amp;" o) (write-char c o)))))

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Chess")
   ;; the skies, the landing's picture of the 3D board, the sky tiles' sprite, the board's
   ;; textures, the pieces' meshes and (public-24) their texture atlases, shown to the browser
   ;; by the lab's files door (at most 24 files and 10 MB a deployment: 23 files, 8,041,938
   ;; bytes, sky-atlas-24)
   (public-files (append (cs-sky-files) (list "chess-3d.jpg" *cs-sky-thumbs*) *cs-board-files* (mapcar #'cdr *cs-piece-files*)
                         *cs-piece-tex-files*))
   (use-x-ite? t)                       ; the 3D pane is drawn by X_ITE, with its WebXR headset button
   (objects (list (the board-3d))))
  :computed-slots
  ((graphics-format-default :x-ite)   ; the 3D pane is X_ITE, which carries the WebXR headset button
   ;; nothing here draws with x3dom or pans an svg: keep their scripts (x3dom.js is about
   ;; 1.5 MB) off the page, so fewer requests stand between a visitor and gdlajax
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   ;; the pane keeps the View menu but not the Shaded | Wireframe | Hidden line toggle:
   ;; those switch the pane off X_ITE, where the board's script and the headset cannot follow
   ;; public-21: no View select in the viewport (a native select over the canvas closed before
   ;; a pick on some devices); the menu's Camera buttons choose the view
   (viewport-toolbar-html "")
   ;; the headset sees the park set at life size: the model's own span in metres, grass on the floor
   (table-top? (equal (the xr-size-control value) "table"))
   ;; public-20: half life size, for a real room in passthrough (30 cm squares, a 2.4 m board)
   (room-size? (equal (the xr-size-control value) "room"))
   (passthrough? (eq (fourth (assoc (the sky-control value) *cs-skies* :test #'equal)) :ar))
   ;; the key kept in the browser.  public-19b: a page keeps the first valid key it was sent
   ;; (bound-key); a request from another browser naming this page cannot change who it is
   (visitor-id (or (the bound-key) (let ((k (the key-control value))) (and (cs-valid-key? k) k))))
   (additional-header-content (string-append (call-next-method) (the datastar-head-content)
                                             "<style>#demo-busy-overlay{display:none !important}#chess-3d-opts input[type=checkbox]{width:18px;height:18px;appearance:auto}#chess-3d-wrap [id$='-reset-size']{right:auto !important;left:0.5rem !important}</style>"))
   (my-table-name nil :settable)
   (scene-black? nil :settable)      ; the 3D board turned for Black; follows my-color, set by sync!
   (beat 0 :settable)          ; raised on every heartbeat; the page's watchdog reads it
   (beat-html (with-lhtml-string ()
                (:span :style "display:none" :data-beat (format nil "~d" (the beat))
                       ;; public-22: the server's board re-sync count (heal-board!), shown under More
                       :data-heals (format nil "~d" *cs-board-heals*))))
   (seen nil :settable)        ; copy of the shared table's state as this page last saw it
   ;; public-19, the user's option B: a Watch opens as a watcher even in a browser that holds
   ;; a seat at that table; the page then plays no part (my-color nil) until Take your seat here
   (watch-only nil :settable)
   (camera "default" :settable)   ; public-21: the menu's Camera choice
   (bound-key nil :settable)
   (selected nil :settable)
   (notice "" :settable)
   ;; the Games list (public-17): shown or not; what it last showed (cs-games-key), refreshed by
   ;; the heartbeat; and, for a watcher who arrived past the 3D cap, no 3D pieces
   (show-games nil :settable)
   (games-seen "" :settable)
   (games-message "" :settable)
   (watch-3d-blocked nil :settable)
   (perft-text "" :settable)
   (exp-live-seen nil :settable)   ; what this page last saw of the experiment (live board, status)
   (exp-log-seen nil :settable)    ; ... and of its log
   (exp-message "" :settable)
   (exp-control-form
    (with-form-string (:class "grid grid-cols-2 md:grid-cols-4 gap-6")
      (str (the (param-field "Player A" (the exp-a-control))))
      (str (the (param-field "Player B" (the exp-b-control))))
      (str (the (param-field "Games (1-4)" (the exp-n-control))))))
   (exp-live-html
    (let ((e (cs-current-experiment)))
      (the exp-live-seen)
      (the exp-message)
      (if (null e)
          (with-lhtml-string () (:p "No experiment has been run yet."))
          (let* ((live (the-object e live)) (pl (getf live :placement)))
            (with-lhtml-string ()
              (:p :style "font-weight:bold;margin-bottom:8px" (str (cs-esc (the-object e status-line))))
              (when (plusp (length (the exp-message)))
                (htm (:p :style "color:#b91c1c" (str (cs-esc (the exp-message))))))
              (when pl
                (htm
                 (:table :style "border-collapse:collapse;margin-bottom:8px"
                   (dolist (r '(7 6 5 4 3 2 1 0))
                     (htm
                      (:tr
                       (dolist (f '(0 1 2 3 4 5 6 7))
                         (let ((p (svref pl (+ (* r 8) f))))
                           (htm
                            (:td :style (format nil "width:36px;height:36px;text-align:center;vertical-align:middle;background:~a;font-size:26px;line-height:30px;~a"
                                                (if (oddp (+ f r)) "#f0d9b5" "#b58863")
                                                (cond ((null p) "")
                                                      ((eq (cs-color p) :white) "color:#fff;text-shadow:0 0 2px #000,0 0 3px #000;")
                                                      (t "color:#111;")))
                                 (if p (str (cs-piece-svg p "width:34px;height:34px;display:block;margin:auto")) (str (string (code-char 160)))))))))))))))))))
   (exp-log-html
    (let ((e (cs-current-experiment)))
      (the exp-log-seen)
      (if (null e)
          ""
          (with-lhtml-string ()
            (:p :style "font-weight:bold;margin-top:8px"
                (fmt "Score: A ~a, B ~a (~d game~:p finished)"
                     (cs-pts (the-object e score-a)) (cs-pts (the-object e score-b))
                     (length (the-object e finished-records))))
            (:table :style "border-collapse:collapse;margin:8px 0"
              (:thead
               (:tr (dolist (h '("Game" "White" "Black" "Result" "Reason" "Moves" "White s/move" "Black s/move"))
                      (htm (:th :style "text-align:left;padding:2px 14px 2px 0;border-bottom:1px solid #ccc"
                                (str h))))))
              (:tbody
               (dolist (r (the-object e records))
                 (htm (:tr (dolist (c (list (the-object r game-no) (the-object r white-label)
                                            (the-object r black-label) (the-object r result)
                                            (the-object r reason) (the-object r move-count)
                                            (format nil "~,2f" (the-object r mean-white))
                                            (format nil "~,2f" (the-object r mean-black))))
                                 (htm (:td :style "padding:2px 14px 2px 0" (str (cs-esc c))))))))))
            (:div :style "font-weight:bold;margin-top:8px" "PGN, all games")
            (:textarea :readonly "readonly" :rows "12"
                       :style "width:100%;font-family:monospace;font-size:12px"
                       (str (cs-esc (the-object e pgn-all))))))))
   (shared (when (the my-table-name) (cs-find-table (the my-table-name))))
   (body
    (with-lhtml-string ()
      (:div :class "chess-wrap" :style "max-width:64rem;margin:0 auto;padding:8px 4px" :data-init (the datastar-stream-attribute)
        (cs-exp-watch! self)
        (:style (str *cs-landing-css*))
        ;; the landing: hidden by the page's script while this visitor holds a seat
        (:div :id "chess-hero"
          (:h1 :class "chess-title" "Chaturanga")
          (:p :class "chess-pitch"
              "Chess for two in your browser, with a life-size 3D board you can walk around in a VR headset.")
          (multiple-value-bind (people tables) (cs-live-counts)
            (when (plusp people)
              (htm (:p :class "chess-live"
                       (fmt "~d ~:*~[people~;person~:;people~] playing at ~d table~:p right now." people tables)))))
          (:div :class "chess-cards"
            (:div :class "chess-card"
              (:h2 "Play a friend")
              (:div :id "chess-namebox" (str (the name-form)))
              (:div :id "chess-setup"
                (:button :type "button" :style (concatenate 'string *cs-big-btn* ";margin-top:12px")
                         :onclick (the (gdl-ajax-call :function-key :new-table))
                         "New table")
                (:p :class "chess-note" "You get a link to send. Your friend opens it and takes the other seat; until they do, anyone on the public Games list can take it.")
                (:details
                  (:summary "Join a table by its name")
                  (:div :style "font-size:14px;color:#555"
                    (str (the join-form))
                    (:p :style "margin-top:8px;display:flex;flex-wrap:wrap;gap:8px"
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :sit-white))
                                 "Play White")
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :sit-black))
                                 "Play Black")
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :watch))
                                 "Watch"))))))
            (:div :class "chess-card"
              (:h2 "Play the computer")
              (str (the computer-form))
              (:p :style "margin-top:12px;display:flex;flex-wrap:wrap;gap:8px"
                  (:button :type "button" :style *cs-btn*
                           :onclick (the (gdl-ajax-call :function-key :play-white-vs-computer))
                           "I play White")
                  (:button :type "button" :style *cs-btn*
                           :onclick (the (gdl-ajax-call :function-key :play-black-vs-computer))
                           "I play Black"))
              (:p :class "chess-note" "Easy, Medium or Hard, at a table of your own.")))
          (:figure :class "chess-feature"
            (:img :src (cs-amp (cs-sky-url "chess-3d.jpg")) :width "960" :height "568" :loading "lazy"
                  :alt "The 3D board seen from White's side, life size, on a lawn in a park under a summer sky")
            (:figcaption
              (:strong "The 3D board.")
              " Life size in a Meta Quest headset: stand at the board and walk around it, or play it at table-top size. Drag the pieces with a mouse or a headset's controller, under one of eight skies."
              (:p :style "margin-top:10px"
                  (:button :type "button" :style *cs-btn* :onclick "window.chessShow3d()"
                           "Show the 3D board"))))
          (:p :style "margin:12px 0 0"
              (:button :type "button" :style *cs-btn* :onclick (the (gdl-ajax-call :function-key :show-games!))
                       "Games being played")
              (:span :style "font-size:14px;color:#4b5563;margin-left:4px" "watch any game, or take an open seat"))
          (:p :class "chess-free" "No ads. No account. No cookies on a normal visit. Nothing to install."))
        (str (the games-section div))
        ;; public-21: one bar over the board (the menu button, the game's state, the speaker, Flat
        ;; or 3D), the board with its play under it, and one menu: a drawer on a phone or tablet,
        ;; a side panel from 900 px.  The old controls stay (hidden) where the menu drives them
        (:style (str *cs-layout-css*))
        (:div :id "chess-bar"
          (:button :type "button" :id "chess-menu-btn" :class "chess-icon" :aria-label "Menu"
                   :aria-expanded "false" :aria-controls "chess-menu" (str *cs-menu-icon*))
          (:div :id "chess-status" (str (the status-section div)))
          ;; the speaker button (public-18b): the check chime and any later sounds; on by
          ;; default, each viewer's choice kept in the browser (*cs-cue-js*).  Its state is
          ;; data-sound, never data-on: Datastar reads data-on-* as an event binding
          (:style "#chess-sound[data-sound='0'] .chess-snd-on,#chess-sound[data-sound='1'] .chess-snd-off{display:none}")
          (:button :type "button" :id "chess-sound" :class "chess-icon" :data-sound "1" :aria-pressed "true"
                   :aria-label "Sound" :title "Sound on"
                   (:span :class "chess-snd-on" (str *cs-speaker-on*))
                   (:span :class "chess-snd-off" (str *cs-speaker-off*)))
          (:div :class "chess-seg" :role "group" :aria-label "Board"
            (:button :type "button" :data-pick-check "0" "Flat")
            (:button :type "button" :data-pick-check "1" "3D")))
        ;; the 3D board's switch (public-16), driven by Flat | 3D
        (:div :id "chess-board-switch" :class "chess-offscreen" (str (the show-3d-form)))
        (:div :id "chess-layout"
          (:div :id "chess-main"
            (:p :id "chess-view-note" :style "display:none;color:#92400e;font-size:14px;margin:0 0 8px")
            (str (the play-section div))
            (str (the view3d-section div))
            (:div :id "chess-3d-wrap" (str (the view3d-card))
              ;; the chosen sky's credit line, when it was made from someone else's image (public-19)
              (str (the sky-credit-section div))
              (:div :id "chess-3d-error" :style "display:none;color:#b91c1c;font-size:13px;margin:-20px 0 16px 0")
              (:div :id "chess-3d-fps" :style "display:none;color:#4b5563;font-size:13px;margin:-12px 0 16px 0"))
            (str (the info-section div)))
          (:div :id "chess-scrim")
          (:nav :id "chess-menu" :aria-label "Menu"
            (:details :class "chess-group chess-at-table" :open "open"
              (:summary "Game")
              (str (the moves-section div)))
            (:details :class "chess-group" :open "open"
              (:summary "Table")
              (:div :class "chess-row"
                (:button :type "button" :class "chess-at-table" :onclick "window.chessCopyLink&&window.chessCopyLink(this)"
                         "Copy the table link")
                (:button :type "button" :onclick (the (gdl-ajax-call :function-key :show-games!)) "Games being played")
                (:button :type "button" :class "chess-at-table" :onclick "window.chessHome&&window.chessHome()"
                         "Start page")))
            (:details :class "chess-group chess-3d-only" :open "open"
              (:summary "View")
              (:div :class "chess-label" "Camera")
              (:div :class "chess-row"
                (dolist (c '(("default" "Default") ("white" "White") ("black" "Black") ("top" "Top")))
                  (htm (:button :type "button" :data-camera (first c)
                                :onclick (the (gdl-ajax-call :function-key :set-camera :arguments (list (first c))))
                                (str (second c))))))
              (:div :class "chess-label" "Size in a headset")
              (:div :class "chess-row"
                (dolist (s '(("park" "Park") ("room" "Room") ("table" "Table-top")))
                  (htm (:button :type "button" :data-pick-for "#chess-size-field select" :data-pick-value (first s)
                                (str (second s))))))
              (:div :class "chess-label" "Sky")
              (:div :class "chess-tiles"
                (let ((i 0))
                  (dolist (s *cs-skies*)
                    (htm (:button :type "button" :data-pick-for "#chess-sky-field select" :data-pick-value (first s)
                                  :aria-label (second s) :title (second s)
                                  :style (if (eq (fourth s) :ar)
                                             "background:#4b5563"
                                             (format nil "background-image:url(~a);background-position:-~dpx 0"
                                                     (cs-amp (cs-sky-url *cs-sky-thumbs*)) (* 96 i)))
                                  (:span (str (second s)))))
                    (unless (eq (fourth s) :ar) (incf i)))))
              ;; public-28b: shown by the 3D script while a passthrough choice waits for the next session
              (:p :id "chess-sky-wait" :style "display:none;color:#92400e;font-size:13px;margin:6px 0 0"
                  "Passthrough applies when you next enter the headset.")
              (:div :class "chess-label" "Detail")
              (:div :class "chess-row"
                (dolist (d '(("fine" "Fine") ("coarse" "Coarse")))
                  (htm (:button :type "button" :data-pick-for "#chess-detail-field select" :data-pick-value (first d)
                                (str (second d))))))
              (:div :id "chess-3d-more" :class "chess-offscreen" (str (the view3d-options-form))))
            (:details :class "chess-group"
              (:summary "More")
              ;; public-22: how often this server re-synced a stale board (heal-board!)
              (:p :class "chess-note" "Board re-syncs on this server: " (:span :id "chess-heals" "0"))
              ;; for a headset's reading: what the page's 3D runs on, and the lighting to try (public-14)
              (:details :id "chess-3d-diag" :style *cs-details-style*
                (:summary :style "cursor:pointer;font-weight:bold" "3D diagnostics and lighting")
                (:div :style "max-width:420px;margin-top:8px" (str (the light-form)))
                (:pre :id "chess-3d-diag-out" :style "white-space:pre-wrap;font-size:13px;color:#374151;margin-top:8px"))
        (:details :style *cs-details-style*
          (:summary :style "cursor:pointer;font-weight:bold" "Experiment: computer against computer")
          (:div :style "padding-top:10px"
            (:p :style "color:#555;font-size:14px;margin-bottom:8px"
                "Limits: at most 4 games a run, Easy or Medium only, 2 seconds a move, one run at a time, a new run no sooner than 10 minutes after the last began.")
            (str (the exp-control-form))
            (:p :style "margin:12px 0"
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :run-experiment))
                         "Run")
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :stop-experiment))
                         "Stop"))
            (str (the exp-live-section div))
            (str (the exp-log-section div)))))))
        ;; the page asks its own tree to look at the shared table every 1.5 s
        (:div :style "display:none" (str (the key-control html-string)) (str (the act-key-control html-string)))
        ;; public-19b: the act-key field always holds this browser's key (sent with seat actions)
        (:script (str (cs-ps `((lambda ()
                                 (let ((id ,(symbol-name (the act-key-control id))))
                                   (defun f ()
                                     (let ((e (ps:chain document (get-element-by-id id))) (k ""))
                                       (ps:try (setf k (or (ps:chain local-storage (get-item "chess-visitor")) ""))
                                               (:catch (x)))
                                       (when (and e k (not (eql (ps:@ e value) k)))
                                         (setf (ps:@ e value) k))))
                                   (f)
                                   (set-interval f 500)))))))
        (str (the beat-section div))
        (:script (str (let ((all (list (the key-control) (the name-control) (the table-control)))
                            (key (list (the key-control))))
                        (cs-page-js (the (gdl-ajax-call :function-key :poll :quiet? t))
                                    (the (gdl-ajax-call :function-key :arrive :quiet? t :form-controls all))
                                    (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t :form-controls all))
                                    (symbol-name (the key-control id))
                                    (symbol-name (the name-control id))
                                    (symbol-name (the table-control id))
                                    (the (gdl-ajax-call :function-key :arrive :quiet? t :form-controls key))
                                    (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t :form-controls key))))))
        ;; public-27: the flat board's piece drawings, once, outside the board
        (str *cs-hlr-symbols*)
        (:script (str *cs-board-js*))
        (:script (str *cs-3d-js*))
        (:script (str *cs-cue-js*))
        (:script (str *cs-piece-tex-js*))
        (:script (str *cs-menu-js*)))))
   (show-3d-form
    ;; the board's switch: the 3D board or the flat one, in the same place (public-16)
    (with-form-string (:class "grid gap-6")
      (:div :id "chess-3d-opts"
        (:label :style "display:inline-flex;align-items:center;gap:10px;cursor:pointer;padding:8px 14px;border:1px solid #d1d5db;border-radius:999px;background:#fff;min-height:44px;box-sizing:border-box"
          (str (the show-3d-control form-control))
          (:span :style "font-weight:600" "3D board")
          (:span :style "color:#6b7280;font-size:14px" "off: the flat board")))))
   (view3d-options-form
    (with-form-string (:class "grid gap-6")
      (:div :id "chess-size-field"
        (str (the (param-field "Size in a headset" (the xr-size-control)))))
      (:div :id "chess-sky-field"
        (str (the (param-field "Sky" (the sky-control)))))
      (:div :id "chess-detail-field"
        (str (the (param-field "3D detail" (the detail-control)))))))
   (view3d-html
    ;; the 3D card stays in the page; this section only shows or hides it and the size menu
    (if (and (the show-3d-control value) (not (the watch-3d-blocked)))
        (with-lhtml-string () (:style "#chess-2d-wrap{display:none}"))
        (with-lhtml-string ()
          (:style "#chess-3d-wrap,#chess-3d-more,#chess-size-field,#chess-sky-field,#chess-detail-field{display:none}")
          (when (and (the show-3d-control value) (the watch-3d-blocked))
            (htm (:p :id "chess-3d-busy" :style "color:#92400e;font-size:14px;margin:0 0 8px"
                     "3D is busy for this game (many are watching it in 3D); the flat board shows it."))))))
   (view3d-head-html
    (with-lhtml-string ()
      ;; data-xr, read by the page's script for the headset: world scale, the world
      ;; translation's y and z in metres, eye height.  data-sky: the sky's six faces and
      ;; the ground's color (cs-sky-data), bound by the script without redrawing the scene
      (:h3 :class "text-lg font-medium text-gray-900" :id "chess-3d-size"
           :data-xr (cond ((the table-top?) "0.0001 0.758 -0.65 1.2")
                          ((the room-size?) "0.0005 0.04 -2.1 1.6")
                          (t "0.001 0.08 -3.4 1.6"))
           :data-sky (cs-sky-data (the sky-control value))
           :data-light (the light-control value)
           :data-board (cs-board-data)
           ;; the pieces' meshes (cs-piece-json), fine then coarse, and the detail the
           ;; script builds them at; none for a watcher past the 3D cap
           :data-pieces (if (the watch-3d-blocked) "" (cs-piece-data))
           ;; public-24: the pieces' texture atlases and the sky's mode (indoor or outdoor)
           :data-tex (if (the watch-3d-blocked) "" (cs-tex-data (the sky-control value)))
           :data-detail (if (equal (the detail-control value) "coarse") "coarse" "fine")
           ;; public-21: the camera chosen in the menu, for its buttons
           :data-camera (the camera)
           ;; public-21: the heading and the how-to follow the size and the sky
           (str (format nil "~a~@[, ~a~]"
                        (cond ((the table-top?) "Table-top chess, 1:10")
                              ((the room-size?) "Room chess, 1:2")
                              (t "Park chess, life size"))
                        (let ((s (assoc (the sky-control value) *cs-skies* :test #'equal)))
                          (and s (not (equal (first s) "park-midday")) (second s))))))
      (:p :class "text-sm text-gray-600"
          (str (format nil "~a In a WebXR headset (Meta Quest) press the headset button in the view: ~a"
                       (cond ((the table-top?) "Squares 6 cm, king 12.5 cm.")
                             ((the room-size?) "Squares 30 cm, king 62 cm, a board 2.4 m across: sized for a room.")
                             (t "Squares 60 cm, king 1.25 m."))
                       (cond ((the passthrough?)
                              "the board stands on your real floor. The thumbstick slides it; hold the grip and turn your hand to turn it; A or X puts it back.")
                             ((the table-top?)
                              "the board stands on a table 65 cm in front of you; move it by its handle.")
                             (t (format nil "you stand ~a behind White's side. Walk with the thumbstick; to teleport, hold the grip, aim at the ground and let go; A or X takes you back to your seat."
                                        (if (the room-size?) "85 cm" "1 m")))))))
      ;; passthrough (public-20): what it is, and the board's controls there
      (when (the passthrough?)
        (htm (:p :id "chess-ar-note" :class "text-sm" :style "color:#1e40af;margin-top:4px"
                 "Passthrough shows your real room around the board, best on a Meta Quest 3 (the Quest 2 shows it in black and white). Choose Room, 1:2 for most rooms. Not available on a desktop or phone.")))))
   (view3d-card
    ;; the card's own frame, its heading a section so it follows the size menu
    (with-lhtml-string ()
      (:div :class "bg-white rounded-lg shadow-lg overflow-hidden mb-8"
        (:div :class "px-6 py-4 bg-gray-50 border-b border-gray-200"
          (str (the view3d-head-section div)))
        (:div :class "p-2 relative" :style "height:min(76vh,max(680px,calc(var(--sq)*8.6)));"
          (str (the viewport-area div))))))
   (name-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Your name (optional)" (the name-control))))))
   (join-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "or join a table by its name" (the table-control))))))
   (light-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Lighting" (the light-control))))))
   (computer-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Computer strength" (the strength-control))))))
   (board-html
    (let* ((tbl (the shared))
           (pos (the-object tbl position-now))
           (pl (the-object pos placement))
           (me (the visitor-id))
           (mover? (and (the (my-color)) (the-object tbl (may-move? me))))
           (my-moves (when mover? (the-object pos legal-moves)))
           (note (cond (mover? "")
                       ((null (the (my-color))) "You are only watching.")
                       ((the-object tbl waiting-for-opponent?) "Waiting for an opponent.")
                       ((not (eq (the-object tbl game-status) :playing)) "The game is over.")
                       (t "It is not your turn.")))
           (black? (eq (the (my-color)) :black))
           (hot-king (when (the-object pos in-check?)
                       (cs-find-king pl (the-object pos side))))
           ;; public-18b: the checking pieces too, for their outline and the 3D cue
           (checkers (when hot-king (the-object pos checkers)))
           ;; public-28: the last move, marked on both boards (the 3D script reads data-last)
           (last-mv (car (last (the-object tbl game moves))))
           (ranks (if black? '(0 1 2 3 4 5 6 7) '(7 6 5 4 3 2 1 0)))
           (files (if black? '(7 6 5 4 3 2 1 0) '(0 1 2 3 4 5 6 7))))
      (the seen)
      (with-lhtml-string ()
        (:div :class "chess-moves" :style "display:none"
          (dolist (m my-moves)
            (htm (:button :type "button" :data-mv (format nil "~d-~d" (first m) (second m))
                          :onclick (the (gdl-ajax-call :function-key :play-move
                                                       :arguments (list (first m) (second m))
                                                       :form-controls (list (the act-key-control))))))))
        (:table :class "chess-board" :data-note note :data-side (if black? "black" "white")
                :data-watcher (if (the (my-color)) "" "1")
                :data-table (or (the my-table-name) "")
                :data-ply (format nil "~d" (length (the-object tbl game moves)))
                :data-last (if last-mv (format nil "~d ~d" (first last-mv) (second last-mv)) "")
                :data-check (if hot-king (format nil "~d" hot-king) "")
                :data-checkers (format nil "~{~d~^ ~}" checkers)
                :data-status (if (eq (the-object tbl game-status) :checkmate) "mate" "")
                :style "border-collapse:collapse;touch-action:none;user-select:none;-webkit-user-select:none;"
          (dolist (r ranks)
            (htm
             (:tr
              (:td :style "width:max(14px,min(30px,calc(var(--sq)*.3)));font-size:clamp(12px,calc(var(--sq)*.2),22px);text-align:center;color:#666" (fmt "~d" (1+ r)))
              (dolist (f files)
                (let* ((i (+ (* r 8) f))
                       (p (svref pl i))
                       (dests (mapcan (lambda (m) (when (= (first m) i) (list (second m)))) my-moves))
                       ;; public-28: the last move's two squares under an amber tint
                       (base (let ((sq (if (oddp (+ f r)) "#f0d9b5" "#b58863")))
                               (if (and last-mv (or (eql i (first last-mv)) (eql i (second last-mv))))
                                   (format nil "linear-gradient(rgba(255,166,0,.38),rgba(255,166,0,.38)),~a" sq)
                                   sq)))
                       ;; the king in check: a red glow over its square (public-18b)
                       (bg (if (eql i hot-king)
                               (format nil "radial-gradient(ellipse at center,rgba(255,0,0,1) 0%,rgba(231,0,0,1) 25%,rgba(169,0,0,0) 89%,rgba(158,0,0,0) 100%),~a" base)
                               base)))
                  (htm
                   (:td :data-sq (format nil "~d" i) :data-bg bg
                        :data-p (if p "1" "")
                        :data-k (if p (string (cs-kind-char p)) "")
                        :data-c (cond ((null p) "") ((eq (cs-color p) :white) "w") (t "b"))
                        :data-dests (format nil "~{~d~^ ~}" dests)
                        :style (format nil "width:var(--sq);height:var(--sq);padding:0;text-align:center;vertical-align:middle;cursor:~a;background:~a;font-size:calc(var(--sq)*.72);line-height:calc(var(--sq)*.875);~a~a"
                                       (if dests "grab" "pointer") bg
                                       ;; a piece giving check: a thin red outline (public-18b)
                                       (if (member i checkers) "box-shadow:inset 0 0 0 3px rgba(220,38,38,.9);" "")
                                       (cond ((null p) "color:rgba(20,85,30,.55);")
                                             ((eq (cs-color p) :white) "color:#fff;text-shadow:0 0 2px #000,0 0 3px #000,0 0 3px #000;")
                                             (t "color:#111;")))
                        (if p
                            (str (cs-piece-svg p))
                            (str (string (code-char 160)))))))))))

          (:tr (:td)
               (dolist (f files)
                 (htm (:td :style "text-align:center;color:#666;font-size:clamp(12px,calc(var(--sq)*.2),22px)"
                           (str (string (code-char (+ 97 f))))))))))))
   ;; public-21: the bar over the board -- the game's state, whose move, and the Check pill
   (status-html
    (if (not (the shared))
        (with-lhtml-string () (:span :class "chess-status-main" "Chess"))
        (let* ((tbl (the shared))
               (pos (the-object tbl position-now))
               (st (the-object tbl game-status))
               (side (the-object pos side))
               (me (the visitor-id)))
          (the seen)
          (with-lhtml-string ()
            (:span :class "chess-status-main"
                   (cond ((eq st :checkmate) (fmt "Checkmate: ~a wins" (if (eq side :white) "Black" "White")))
                         ((eq st :stalemate) (str "Stalemate: draw"))
                         ((the-object tbl waiting-for-opponent?)
                          (let* ((frees (remove-if (lambda (x) (the-object x holder))
                                                   (list-elements (the-object tbl seats))))
                                 (fc (the-object (or (find (cs-other side) frees :key (lambda (x) (the-object x color)))
                                                     (first frees))
                                                 color)))
                            (fmt "~a's move, waiting for the opponent (~a) to arrive"
                                 (if (eq side :white) "White" "Black")
                                 (if (eq fc :white) "White" "Black"))))
                         (t (fmt "~a to move" (if (eq side :white) "White" "Black")))))
            (str " ")
            (:span :class "chess-status-sub"
                   (cond ((not (eq st :playing)) nil)
                         ((null (the (my-color))) (str "You are watching."))
                         ((the-object tbl waiting-for-opponent?)
                          (fmt "You play ~a." (if (eq (the (my-color)) :white) "White" "Black")))
                         ((the-object tbl (may-move? me)) (str "Your move."))
                         (t (fmt "Waiting for ~a to move." (if (eq side :white) "White" "Black")))))
            ;; the Check pill (public-18b), now in the bar
            (when (the-object pos in-check?)
              (htm (:span :class "chess-check-note" :role "status"
                          (str (if (eq st :checkmate) "Checkmate!" "Check!")))))))))
   ;; public-21: the moves, in the menu's Game group
   (moves-html
    (if (not (the shared))
        ""
        (let ((texts (the-object (the shared) game move-texts)))
          (the seen)
          (with-lhtml-string ()
            (if (null texts)
                (htm (:p :class "chess-note" "No moves yet."))
                (htm (:table :class "chess-moves-list"
                       (loop for tail on texts by #'cddr
                             for n from 1
                             do (htm (:tr (:td :class "chess-mn" (fmt "~d." n))
                                          (:td (str (first tail)))
                                          (:td (str (or (second tail) "")))))))))))))
   (info-html
    (let* ((tbl (the shared))
           (me (the visitor-id)))
      (the seen)
      (with-lhtml-string ()
        (:p :style "color:#666" (str (format nil "Table: ~a" (cs-esc (the my-table-name)))))
        (dolist (s (list-elements (the-object tbl seats)))
          (let ((h (the-object s holder)))
            (htm (:p (:b (fmt "~a: " (if (eq (the-object s color) :white) "White" "Black")))
                     (cond ((null h) (str "free"))
                           ((the-object s computer-strength)
                            (fmt "computer, ~a" (string-capitalize (symbol-name (the-object s computer-strength)))))
                           ((equal h me)
                            (fmt "you~@[ (~a)~]" (let ((n (cs-holder-name h))) (and n (cs-esc n)))))
                           (t (fmt "~a~a"
                                   (let ((n (cs-holder-name h))) (if n (cs-esc n) "other player"))
                                   (case (the-object s (seat-state))
                                     (:away " (away)")
                                     (:gone " (away for over 5 minutes)")
                                     (t "")))))))))
        (when (the-object tbl (computer-to-move?))
          (htm (:p :style "color:#2563eb;font-weight:bold"
                   (if (the-object tbl queued)
                       (str "The computer is busy; your reply is queued.")
                       (str "Computer is thinking...")))))
        (let ((ti (the-object tbl think-info)))
          (when ti
            (htm (:p :style "color:#444"
                     (if (getf ti :error)
                         (fmt "The computer stopped: ~a" (cs-esc (getf ti :error)))
                         (fmt "Computer (~a) played ~a: thought ~,2f s, ~:d positions, score ~,2@f pawns (its view)."
                              (string-capitalize (symbol-name (getf ti :strength)))
                              (getf ti :text) (getf ti :seconds) (getf ti :nodes)
                              (/ (getf ti :score) 100.0)))))))
        (when (plusp (length (the notice)))
          (htm (:p :style "color:#b91c1c" (esc (the notice)))))
        (:p :style "margin:10px 0"
            ;; a watcher sees none of the players' buttons (public-18c)
            (when (the (my-color))
              (htm (:button :type "button" :style *cs-btn*
                            ;; public-21: New game asks once (the first press arms it)
                            :onclick (concatenate 'string
                                                  "if(window.chessArm&&!window.chessArm(this,'New game? Tap again'))return false;"
                                                  (the (gdl-ajax-call :function-key :new-game :form-controls (list (the act-key-control)))))
                            "New game")
                   (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :undo-move :form-controls (list (the act-key-control)))) "Undo")
                   (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :leave-seat :form-controls (list (the act-key-control))))
                            "Leave seat")))
            (let ((free (find-if (lambda (x) (null (the-object x holder))) (list-elements (the-object tbl seats)))))
              (when (and free (not (the (my-color))) me (not (the (held-here?))))
                (htm (:button :type "button" :style *cs-btn*
                              :onclick (the (gdl-ajax-call :function-key :take-free))
                              (fmt "Take the free seat (~a)"
                                   (if (eq (the-object free color) :white) "White" "Black"))))))
            (when (and (the (my-color))
                       (find-if (lambda (x) (and (eq (the-object x (seat-state)) :gone)
                                                 (not (equal (the-object x holder) me))))
                                (list-elements (the-object tbl seats))))
              (htm (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :claim-seat :form-controls (list (the act-key-control))))
                            "Claim the empty seat")))))))
   ;; the game's lines and buttons, under whichever board is shown (public-16: its own section,
   ;; so the 3D pane can stand between it and the flat board's place)
   ;; the Games list (public-17): every current game on this server, all public
   (games-html
    (if (not (the show-games))
        ""
        (progn
          (the games-seen)
          (multiple-value-bind (rows total) (cs-games)
            (let ((now (get-universal-time)))
              (with-lhtml-string ()
                (:style "#chess-hero{display:none}")
                (:div :id "chess-games" :style "background:#fff;border:1px solid #e5e7eb;border-radius:12px;padding:16px;margin:8px 0 16px"
                  (:div :style "display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px"
                    (:h2 :style "font-size:22px;font-weight:700;color:#111827;margin:0" "Games being played")
                    (:button :type "button" :style *cs-btn* :onclick (the (gdl-ajax-call :function-key :hide-games!)) "Back"))
                  (:p :style "font-size:14px;color:#4b5563;margin:6px 0 12px"
                      "Every game on this server is public: anyone can watch, and the names players type are shown here.")
                  (when (plusp (length (the games-message)))
                    (htm (:p :style "color:#b91c1c;margin:0 0 10px" (str (cs-esc (the games-message))))))
                  (if (null rows)
                      (htm (:p :style "color:#6b7280" "No games right now. Start one with New table, or play the computer."))
                      (dolist (r rows)
                        (let* ((name (getf r :name)) (kind (getf r :kind))
                               (w (or (getf r :white) "(open seat)")) (b (or (getf r :black) "(open seat)"))
                               (line (case kind
                                       (:playing (format nil "Move ~d, ~a to play" (1+ (floor (getf r :moves) 2))
                                                         (if (eq (getf r :turn) :white) "White" "Black")))
                                       (:waiting "Waiting for a second player")
                                       (t (if (eq (getf r :status) :checkmate)
                                              (format nil "Checkmate: ~a won" (if (eq (getf r :turn) :white) "Black" "White"))
                                              "Stalemate: a draw")))))
                          (htm (:div :class "chess-game-row" :data-table name
                                     :style "display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;padding:10px 0;border-top:1px solid #f3f4f6"
                                 (:div :style "min-width:0"
                                   (:div :style "font-weight:600;color:#111827" (str (cs-esc w)) " vs " (str (cs-esc b)))
                                   (:div :style "font-size:14px;color:#4b5563"
                                     (str (cs-esc line)) " | " (str (cs-ago (- now (getf r :moved)))) " | table " (str (cs-esc name))))
                                 (:div :style "display:flex;gap:8px"
                                   (:button :type "button" :style *cs-btn*
                                            :onclick (the (gdl-ajax-call :function-key :watch-table :arguments (list name)))
                                            "Watch")
                                   (when (and *cs-games-offer-seat* (getf r :open) (eq kind :waiting))
                                     (htm (:button :type "button" :style (concatenate 'string *cs-btn* ";background:#047857")
                                                   :onclick (the (gdl-ajax-call :function-key :take-seat :arguments (list name)))
                                                   (fmt "Take the open seat (~a)" (if (eq (getf r :open) :white) "White" "Black")))))))))))
                  (when (> total (length rows))
                    (htm (:p :style "font-size:14px;color:#6b7280;margin-top:8px" (fmt "~d more not shown." (- total (length rows)))))))))))))
   (info-section-html
    (if (the shared)
        (progn (the seen) (with-lhtml-string () (:div :class "chess-under" (str (the info-html)))))
        ""))
   (play-html
    (if (the shared)
        (let* ((tbl (the shared)) (me (the visitor-id)) (mine (the (my-color))))
          (the seen)
          (with-lhtml-string ()
            (when mine (htm (:span :class "chess-seated" :style "display:none")))
            (when (and mine (the-object tbl (may-move? me)))
              (htm (:span :class "chess-myturn" :style "display:none")))
            ;; option B: this browser holds a seat here, the page was opened to watch
            (when (and (the watch-only) (the (held-here?)))
              (htm (:div :class "chess-take-mine" :style "border:2px solid #2563eb;background:#eff6ff;border-radius:10px;padding:10px 14px;margin-bottom:12px;display:flex;align-items:center;gap:12px;flex-wrap:wrap"
                     (:span :style "font-weight:600" "You're playing this game.")
                     (:button :type "button" :style *cs-btn*
                              :onclick (the (gdl-ajax-call :function-key :take-my-seat :form-controls (list (the act-key-control))))
                              "Take your seat here"))))
            (when (and mine (the-object tbl waiting-for-opponent?))
              (htm
               (:div :style "border:3px solid #2563eb;background:#eff6ff;border-radius:12px;padding:16px;margin-bottom:16px"
                 (:div :style "font-size:22px;font-weight:bold;margin-bottom:10px"
                       "Send this link to your opponent")
                 (:input :type "text" :readonly "readonly" :class "chess-link-box"
                         :data-table (the my-table-name)
                         :style "width:100%;max-width:560px;padding:8px;font-size:16px;border:1px solid #93c5fd;border-radius:6px;box-sizing:border-box")
                 (:p :style "margin-top:10px"
                     (:button :type "button" :style *cs-btn* :onclick "window.chessCopy()" "Copy"))
                 (:p :class "chess-local-note" :style "display:none;color:#b91c1c;margin-top:6px"
                     "This link works only on this computer. Open this page by the computer's network address instead, then send the new link."))))
            ;; the flat board; hidden while the 3D board is shown in its place (public-16)
            (:div :id "chess-2d-wrap" (str (the board-html)))
            ;; a short message from the board (the Check pill moved to the bar in public-21)
            (:p :id "chess-local-msg" :style "color:#b91c1c;margin:0;min-height:1.2em")))
        (with-lhtml-string ()
          (:p :style "color:#666" (the seen) "Start a new table, then send its link to a friend."))))
   )
  :functions
  ((my-color ()
     ;; nil on a watch-only page, though its browser hold a seat here (public-19)
     (let ((s (and (the shared) (not (the watch-only))
                   (the-object (the shared) (seat-of (the visitor-id))))))
       (and s (the-object s color))))
   (held-here? ()
     ;; the browser's key holds a seat at this table, whatever the page shows
     (and (the shared) (the visitor-id) (the-object (the shared) (seat-of (the visitor-id))) t))
   (act-ok? ()
     ;; public-19b: this request carried the page's own browser key in act-key-control, which is
     ;; then cleared, so each seat action needs the key again.  The session address alone (the
     ;; page's iid, in its URL and in every request it makes) no longer acts as the player
     (let ((k (the act-key-control value)))
       (the-object (the act-key-control) (set-slot! :value ""))
       (and (stringp k) (the visitor-id) (string= k (the visitor-id)))))
   (set-camera (which)
     ;; public-21: the menu's Camera buttons in place of the viewport's View select.  White and
     ;; Black name the sides, so for a page turned for Black they swap front and rear
     (let* ((b (the scene-black?))
            (k (cond ((equal which "white") (if b :rear :front))
                     ((equal which "black") (if b :front :rear))
                     ((equal which "top") :top)
                     (t :demo-view))))
       (the-object (the view-control) (set-slot! :value k))
       (the (set-slot! :camera (if (member which '("white" "black" "top") :test #'equal) which "default"))))
     nil)
   (take-my-seat ()
     ;; Take your seat here: a watch-only page in the player's own browser becomes the player's
     (when (the (act-ok?))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (sync! ()
     (let* ((tb (the shared))
            (snap (and tb (append (the-object tb (snapshot))
                                  (list (mapcar (lambda (s) (cs-holder-name (the-object s holder)))
                                                (list-elements (the-object tb seats))))))))
       (unless (equal snap (the seen))
         (unless (equal (first snap) (first (the seen)))
           (the (set-slot! :selected nil))
           (the (set-slot! :notice "")))
         (the (set-slot! :seen snap)))
       (the (update-scene-side!))))
   (heal-board! ()
     ;; public-21: a page whose cached board disagrees with the table about its move buttons (a
     ;; table change that raced the board's computation; seen in a game against the computer) is
     ;; re-synced.  *cs-board-heals* counts them
     (let* ((tbl (the shared))
            (should (and tbl (the (my-color)) (the-object tbl (may-move? (the visitor-id))) t))
            (has (and tbl (search "data-mv" (the board-html)) t)))
       (unless (eq should has)
         (cs-with-lock (incf *cs-board-heals*))
         (the (set-slot! :seen nil))
         (the (sync!)))))
   (update-scene-side! ()
     (let ((b (eq (the (my-color)) :black)))
       (unless (eq b (the scene-black?)) (the (set-slot! :scene-black? b)))))
   (session-clean-up ()
     ;; gwl calls this just before it clears an expired session: let go of this page, or
     ;; the table's and the experiment's watcher lists keep it, and its 3D scene (5-7 MB
     ;; with the 3D board shown), for as long as the server runs (in-house, public-11)
     (ignore-errors (let ((tbl (the shared))) (when tbl (the-object tbl (unwatch! self)))))
     (cs-with-lock (setf *cs-exp-watchers* (remove self *cs-exp-watchers*)))
     nil)
   (switch-table! (name)
     ;; a page that goes to another table leaves the old table's watcher list
     (let ((old (the shared)))
       (when (and old (not (equal name (the my-table-name))))
         (the-object old (unwatch! self))))
     (the (set-slot! :my-table-name name)))
   (register-name! ()
     ;; remember the visitor's typed name under the visitor key; true when it changed
     (let ((me (the visitor-id))
           (n (string-trim " " (or (the name-control value) ""))))
       (when (and me (plusp (length n)))
         (let ((n (subseq n 0 (min 24 (length n)))))
           (unless (equal n (gethash me *cs-names*))
             (cs-remember-name me n))))))
   (key-ok? ()
     ;; public-19b: the first valid key binds the page; a different key later (another browser
     ;; sending this page's iid with its own key) is put back and its request refused
     (let ((k (the key-control value)) (b (the bound-key)))
       (cond ((null b) (when (cs-valid-key? k) (the (set-slot! :bound-key k))) t)
             ((equal k b) t)
             (t (the-object (the key-control) (set-slot! :value b)) nil))))
   (arrive ()
     ;; called by the page's script once the key and the table name are in their controls;
     ;; refused when the key is not this page's own (public-19b)
     (let* ((ok (the (key-ok?)))
            (raw (string-trim " " (or (the table-control value) "")))
            (me (the visitor-id)))
       (when ok (the (register-name!)))
       (when (and ok me (plusp (length raw)))
         (the (switch-table! (cs-clean-name raw)))
         (let ((tbl (the shared)))
           (the-object tbl (watch! self))
           (the-object tbl (touch! me))
           (the-object tbl (notify!))
           (the (set-slot! :selected nil))
           (the (set-slot! :notice ""))
           (the (sync!))))
       nil))
   (arrive-by-link ()
     ;; the opponent's link: arrive, then take the one free seat if there is exactly one.  The
     ;; table's own link opens as the player in a browser holding a seat here (public-19)
     (let ((ok (the (key-ok?))))
       (when ok
         (the (set-slot! :watch-only nil))
         (the arrive)
         (let ((tbl (the shared)) (me (the visitor-id)))
           (when (and tbl me)
             (let ((free (remove-if (lambda (x) (the-object x holder)) (list-elements (the-object tbl seats)))))
               (when (and (= 1 (length free))
                          (null (the-object tbl (computer-seat)))
                          (null (the-object tbl (seat-of me))))
                 (the-object tbl (take! me (the-object (first free) color)))
                 (the (sync!)))))))
       nil))
   (new-table ()
     (the (register-name!))
     (the (set-slot! :watch-only nil))
     (let ((me (the visitor-id)))
       (when me
         (let ((name (loop for n = (cs-random-table-name)
                           unless (gethash n *cs-tables*) return n)))
           (when (the shared) (the-object (the shared) (leave! me)))
           (the (switch-table! name))
           (the-object (the table-control) (set-slot! :value name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (take! me :white))
             (the (set-slot! :selected nil))
             (the (set-slot! :notice ""))
             (the (sync!)))))
       nil))
   (claim-seat ()
     (when (and (the shared) (the visitor-id) (the (act-ok?)) (the (my-color)))
       (let ((r (the-object (the shared) (claim! (the visitor-id)))))
         (the (set-slot! :notice
                         (case r (:ok "") (:too-soon "The other player has not been away 5 minutes yet.")
                           (t "Nothing to claim."))))
         (the (sync!))))
     nil)
   (take-free ()
     (let ((tbl (the shared)))
       (when tbl
         (let ((s (find-if (lambda (x) (null (the-object x holder))) (list-elements (the-object tbl seats)))))
           (when s (the (join-table (the-object s color))))))
       nil))
   (join-table (color)
     (the (register-name!))
     (let ((name (cs-clean-name (the table-control value))))
       ;; sitting at another table frees the seat at the old one; watching never does
       (when (and color (the shared) (not (equal name (the my-table-name))))
         (the-object (the shared) (leave! (the visitor-id))))
       (the (switch-table! name))
       (the (set-slot! :selected nil))
       (let ((tbl (the shared)))
         (the-object tbl (watch! self))
         (the-object tbl (sweep!))
         (cond (color
                (the (set-slot! :notice
                                (if (eq :taken (the-object tbl (take! (the visitor-id) color)))
                                    "That seat is taken." ""))))
               ;; a Watch no longer frees the watcher's own seat here (public-19, option B)
               (t (the (set-slot! :notice ""))))
         (the (set-slot! :watch-only (null color)))
         (the (sync!)))
       nil))
   (sit-white () (the (join-table :white)))
   (play-computer (color)
     (the (register-name!))
     (the (set-slot! :watch-only nil))
     ;; with a table named in the join field, or the visitor's own table, the game is there;
     ;; with neither, a new table of its own (public-13: an empty field meant the shared
     ;; "table-1", where a second visitor found the seat taken)
     (let ((name (let ((raw (string-trim " " (or (the table-control value) ""))))
                   (cond ((plusp (length raw)) (cs-clean-name raw))
                         ((the my-table-name))
                         (t (let ((fresh (loop for n = (cs-random-table-name)
                                               unless (gethash n *cs-tables*) return n)))
                              (the-object (the table-control) (set-slot! :value fresh))
                              fresh)))))
           (strength (cs-strength (the strength-control value))))
       (when (and (the shared) (not (equal name (the my-table-name))))
         (the-object (the shared) (leave! (the visitor-id))))
       (the (switch-table! name))
       (the (set-slot! :selected nil))
       (let ((tbl (the shared)) (me (the visitor-id)))
         (the-object tbl (watch! self))
         (the-object tbl (sweep!))
         (the-object tbl (leave! me))
         (the (set-slot! :notice
                         (cond ((eq :taken (the-object tbl (take! me color))) "That seat is taken.")
                               ((eq :taken (the-object tbl (seat-computer! (cs-other color) strength)))
                                "The other seat is taken.")
                               (t ""))))
         (the (sync!))
         (the (heal-board!)))
       nil))
   (play-white-vs-computer () (the (play-computer :white)))
   (sync-exp! ()
     (let* ((e (cs-current-experiment))
            (live (and e (the-object e live)))
            (live-snap (and e (list e (the-object e state) (getf live :game) (getf live :plies))))
            (log-snap (and e (list e (the-object e state) (length (the-object e records))))))
       (unless (equal live-snap (the exp-live-seen)) (the (set-slot! :exp-live-seen live-snap)))
       (unless (equal log-snap (the exp-log-seen)) (the (set-slot! :exp-log-seen log-snap)))))
   (run-experiment ()
     (let* ((v (the exp-n-control value))
            (n (max 1 (min 4 (if (numberp v) (round v) 4))))
            (r (cs-start-experiment (cs-strength (the exp-a-control value))
                                    (cs-strength (the exp-b-control value)) n)))
       (the (set-slot! :exp-message
                       (cond ((eq r :busy) "An experiment is already running; press Stop first.")
                             ((consp r)
                              (let ((wait (max 0 (- (second r) (get-universal-time)))))
                                (format nil "Run refused: a run began less than 10 minutes ago. The next may start at ~a (in ~d min ~d s)."
                                        (cs-clock (second r)) (floor wait 60) (mod wait 60))))
                             (t ""))))
       (the (sync-exp!))
       nil))
   (stop-experiment ()
     (let ((e (cs-current-experiment)))
       (when (and e (eq (the-object e state) :running))
         (the-object e (set-slot! :stop? t))))
     (the (set-slot! :exp-message ""))
     (the (sync-exp!))
     nil)
   (play-black-vs-computer () (the (play-computer :black)))
   (sit-black () (the (join-table :black)))
   (watch () (the (join-table nil)) (the (cap-3d!)))
   (cap-3d! ()
     ;; a watcher past *cs-3d-watcher-cap* other 3D watchers of the table gets the flat board
     ;; only; counted when they arrive, not tracked, so no page redraws another
     (let* ((tbl (the shared)) (n 0))
       (when (and tbl (null (the (my-color))))
         (dolist (pg (the-object tbl watchers))
           (unless (eq pg self)
             (when (ignore-errors (and (the-object pg show-3d-control value)
                                       (null (the-object pg (my-color)))
                                       (not (the-object pg watch-3d-blocked))))
               (incf n))))
         (unless (eq (>= n *cs-3d-watcher-cap*) (the watch-3d-blocked))
           (the (set-slot! :watch-3d-blocked (>= n *cs-3d-watcher-cap*))))))
     nil)
   (show-games! () (the (set-slot! :games-message "")) (the (refresh-games!)) (the (set-slot! :show-games t)) nil)
   (hide-games! () (the (set-slot! :show-games nil)) nil)
   (refresh-games! ()
     (let ((k (cs-games-key))) (unless (equal k (the games-seen)) (the (set-slot! :games-seen k)))))
   (watch-table (name)
     ;; Watch from the Games list: that table, as a spectator
     (when (and (stringp name) (gethash (cs-clean-name name) *cs-tables*))
       (the-object (the table-control) (set-slot! :value (cs-clean-name name)))
       (the (set-slot! :show-games nil))
       (the (watch)))
     nil)
   (take-seat (name)
     ;; Take the open seat from the Games list: the one free seat if it is still free (the
     ;; take is under the table's lock); else back to the list, saying so, with Watch there
     (let ((tbl (and (stringp name) (gethash (cs-clean-name name) *cs-tables*))) (me (the visitor-id)))
       (when (and tbl me *cs-games-offer-seat*)
         (let* ((seats (list-elements (the-object tbl seats)))
                (free (remove-if (lambda (s) (the-object s holder)) seats)))
           (if (/= 1 (length free))
               (progn (the (set-slot! :games-message "That seat was just taken. You can still watch the game."))
                      (the (refresh-games!)))
               (progn
                 (the (register-name!))
                 (when (and (the shared) (not (equal (cs-clean-name name) (the my-table-name))))
                   (the-object (the shared) (leave! me)))
                 (the-object (the table-control) (set-slot! :value (cs-clean-name name)))
                 (the (switch-table! (cs-clean-name name)))
                 (the-object tbl (watch! self))
                 (the (set-slot! :watch-only nil))
                 (if (eq :taken (the-object tbl (take! me (the-object (first free) color))))
                     (progn (the (set-slot! :games-message "That seat was just taken. You can still watch the game."))
                            (the (refresh-games!)))
                     (progn (the (set-slot! :show-games nil)) (the (set-slot! :games-message ""))))
                 (the (set-slot! :selected nil))
                 (the (sync!)))))))
     nil)
   (leave-seat ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (leave! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (poll ()
     ;; heartbeat: count it, get back onto the watcher lists, refresh both copies
     (the (set-slot! :beat (1+ (the beat))))
     (when (the shared) (the-object (the shared) (watch! self)))
     (when (the show-games) (the (refresh-games!)))
     (cs-exp-watch! self)
     (the (sync-exp!))
     (when (the shared) (the (sync!)) (the (heal-board!)))
     (ignore-errors (sheet-changed! self))
     (when (and (the (register-name!)) (the shared))
       (the-object (the shared) (notify!)))
     (the (sync-exp!))
     (when (the shared)
       (the-object (the shared) (touch! (the visitor-id)))
       (the-object (the shared) (sweep!))
       (the-object (the shared) (maybe-think!))
       (the (sync!)))
     nil)
   (play-move (from to)
     ;; a move chosen on the page (click-click or drag); the table checks legality and turn
     (let ((from (cs-int from)) (to (cs-int to)))
       (when (and (the shared) (the (act-ok?)) (the (my-color)) from to (<= 0 from 63) (<= 0 to 63))
         (the (sync!))
         (let ((r (the-object (the shared) (play! (the visitor-id) from to))))
           (the (set-slot! :notice (if (eq r :ok) "" "Move refused.")))
           (the (set-slot! :selected nil)))
         (the (sync!))))
     nil)
   ;; New game and Undo are for the two seated players only: a watcher (anyone on the Games
   ;; list) could otherwise wipe or take back moves in another person's game (public-18c)
   (new-game ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (new-game!)) (the (set-slot! :selected nil)) (the (sync!)))
     nil)
   (undo-move ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (undo!)) (the (set-slot! :selected nil)) (the (sync!)))
     nil))
  :objects
  (;; public-19b: the browser's key again, sent with every seat action and used once.  A request
   ;; that names a page's iid without its browser's key acts as nobody (act-ok? below)
   (act-key-control :type 'text-form-control :default "" :domain :string)
   (key-control :type 'text-form-control
                :default "" :domain :string :ajax-submit-on-change? t)
   (name-control :type 'text-form-control
                 :default "" :domain :string :ajax-submit-on-change? t)
   (table-control :type 'text-form-control
                  :default "" :domain :string :ajax-submit-on-change? t)
   (strength-control :type 'menu-form-control
                     :default "medium" :domain :string :size 1 :ajax-submit-on-change? t
                     :choice-plist '("easy" "Easy" "medium" "Medium" "hard" "Hard"))
   (exp-a-control :type 'menu-form-control
                  :default "easy" :domain :string :size 1 :ajax-submit-on-change? t
                  :choice-plist '("easy" "Easy" "medium" "Medium"))
   (exp-b-control :type 'menu-form-control
                  :default "medium" :domain :string :size 1 :ajax-submit-on-change? t
                  :choice-plist '("easy" "Easy" "medium" "Medium"))
   (exp-n-control :type 'number-form-control
                  :default 4 :ajax-submit-on-change? t
                  :domain :number :min 1 :max 4 :step 1)
   (exp-live-section :type 'base-html-div :inner-html (the exp-live-html))
   (exp-log-section :type 'base-html-div :inner-html (the exp-log-html))
   (play-section :type 'base-html-div :inner-html (the play-html))
   (info-section :type 'base-html-div :inner-html (the info-section-html))
   (games-section :type 'base-html-div :inner-html (the games-html))
   (show-3d-control :type 'checkbox-form-control :default nil :ajax-submit-on-change? t)
   (xr-size-control :type 'menu-form-control
                    :default "park" :domain :string :size 1 :ajax-submit-on-change? t
                    :choice-plist '("park" "Park, life size" "room" "Room, 1:2 (for passthrough)" "table" "Table-top, 1:10"))
   (light-control :type 'menu-form-control
                  :default "auto" :domain :string :size 1 :ajax-submit-on-change? t
                  :choice-plist '("auto" "Automatic" "sun1" "Sun, one light" "sun" "Sun and fill" "phong" "Sun and fill, per-pixel" "headlight" "Headlight" "both" "Sun, fill and headlight"))
   (detail-control :type 'menu-form-control
                   :default "fine" :domain :string :size 1 :ajax-submit-on-change? t
                   :choice-plist '("fine" "Fine" "coarse" "Coarse (lighter, for an older headset)"))
   (sky-control :type 'menu-form-control
                :default "park-midday" :domain :string :size 1 :ajax-submit-on-change? t
                :choice-plist (append (loop for s in *cs-skies* append (list (first s) (second s)))
                                      (list "off" "None (plain white)")))
   (view3d-head-section :type 'base-html-div :inner-html (the view3d-head-html))
   ;; public-21: the bar's status and the menu's moves
   (status-section :type 'base-html-div :inner-html (the status-html))
   (moves-section :type 'base-html-div :inner-html (the moves-html))
   (sky-credit-section :type 'base-html-div
                       :inner-html (let ((c (cs-sky-credit (the sky-control value))))
                                     (if c
                                         (with-lhtml-string ()
                                           (:p :id "chess-sky-credit" :style "font-size:12px;color:#6b7280;margin:-12px 0 14px" (str c)))
                                         "")))
   (board-3d :type 'model
             ;; Black's edge is the near one: half a turn about the vertical.
             ;; scene-black? changes only when this page's colour does, never on a move.
             :orientation (if (the scene-black?)
                              (alignment :rear (make-vector 0 -1 0) :top (make-vector 0 0 1))
                              (alignment :rear (make-vector 0 1 0) :top (make-vector 0 0 1))))
             ;; the board only: the page's script builds, moves and keeps the pieces (public-18),
             ;; so a move, the 3D switch and the detail menu send no 3D pane
   (view3d-section :type 'base-html-div :inner-html (the view3d-html))
   (beat-section :type 'base-html-div :inner-html (the beat-html))))
