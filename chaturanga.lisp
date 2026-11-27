;; Edited directly in-house from public-8 (sha256 9147d5c8e369ee20559319ec6649fccde75c83c67c637cd7e758a657b0db0fea), outside the Prompt Lab, from 2026-11-27.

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
     ;; A page whose call signals an error is dropped; one dead page never stops the rest.
     (dolist (pg (copy-list (the watchers)))
       (unless (ignore-errors (the-object pg (sync!)) (sheet-changed! pg) t)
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
   (take-raw! (visitor color)     (let ((s (find color (list-elements (the seats)) :key (lambda (x) (the-object x color)))))
       (cond ((and (the-object s holder) (not (equal (the-object s holder) visitor))) :taken)
             (t (the (leave-raw! visitor))
                (the-object s (set-slot! :holder visitor))
                (the-object s (set-slot! :last-seen (get-universal-time)))
                :ok))))
   (touch! (visitor)
     (the (set-slot! :last-watched (get-universal-time)))
     (let ((s (the (seat-of visitor))))
       (when s (the-object s (set-slot! :last-seen (get-universal-time))))))
   (sweep-raw! ()
     ;; seats are no longer freed by time: only Leave seat or a claim frees one
     (the (tidy!)))
   (play-raw! (visitor from to)
     (let ((s (the (seat-of visitor))))
       (cond ((null s) :watcher)
             ((not (the both-seated?)) :waiting)
             ((not (eq (the-object s color) (the turn))) :not-your-turn)
             ((not (eq (the game-status) :playing)) :game-over)
             (t (let ((mv (find-if (lambda (m) (and (= (first m) from) (= (second m) to)))
                                   (the-object (the position-now) legal-moves))))
                  (cond (mv (the game (set-slot! :moves (append (the game moves) (list mv))))
                            (the (maybe-think!))
                            :ok)
                        (t :illegal)))))))
   (new-game-raw! ()
     (cs-with-lock
       (the (set-slot! :generation (1+ (the generation))))
       (the (set-slot! :think-info nil))
       (the game (set-slot! :moves nil))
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
    (unless (ignore-errors (the-object pg (sync-exp!)) (sheet-changed! pg) t)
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

(defun cs-3d-specs (kind)
  "Parts of a park piece, each (type z height r-bottom r-top dx dy w l), standing on z = 0.
A sphere's z is its centre and r-bottom its radius; a box takes h, w, l and an offset dx dy
(dy toward the enemy).  Pieces are 0.6 m (pawn) to 1.25 m (king) tall."
  (ecase kind
    (#\P '((cylinder 0 60 200 200) (cone 60 300 170 90) (cylinder 360 30 130 130) (sphere 480 0 120 120)))
    (#\R '((cylinder 0 70 230 230) (cone 70 450 200 170) (cylinder 520 200 210 210)
           (box 720 90 0 0 -140 -140 120 120) (box 720 90 0 0 140 -140 120 120)
           (box 720 90 0 0 -140 140 120 120) (box 720 90 0 0 140 140 120 120)))
    (#\N '((cylinder 0 70 230 230) (cone 70 300 200 150) (box 370 380 0 0 0 -40 200 300)
           (box 600 170 0 0 0 130 170 300) (box 750 100 0 0 0 -90 80 140)))
    (#\B '((cylinder 0 70 230 230) (cone 70 550 200 100) (cylinder 620 40 150 150)
           (sphere 800 0 150 150) (sphere 985 0 50 50)))
    (#\Q '((cylinder 0 80 250 250) (cone 80 650 220 110) (cylinder 730 40 170 170)
           (cone 770 200 110 200) (sphere 1060 0 90 90)))
    (#\K '((cylinder 0 80 260 260) (cone 80 700 230 120) (cylinder 780 40 180 180)
           (cone 820 180 120 190) (box 1000 220 0 0 0 0 60 60) (box 1070 60 0 0 0 0 200 60)))))

(define-object chess-3d-piece (base-object)
  :input-slots (pkind white?)
  :computed-slots
  ((specs (cs-3d-specs (the pkind)))
   (fwd (if (the white?) 1 -1))
   (piece-color (if (the white?) :grey-light-very :grey-slate-dark)))
  :objects
  ((parts :type (:sequence (mapcar #'first (the specs)))
          :sequence (:size (length (the specs)))
          :spec (nth (the-child index) (the specs))
          :center (destructuring-bind (ty z h &optional r1 r2 (dx 0) (dy 0) w l)
                      (the-child spec)
                    (declare (ignore r1 r2 w l))
                    (translate (the center) :right dx :rear (* (the fwd) dy)
                               :up (if (eq ty 'sphere) z (+ z (/ h 2)))))
          :orientation (if (member (first (the-child spec)) '(cylinder cone))
                           (alignment :rear (the (face-normal-vector :top)))
                           (the orientation))
          :length (if (member (first (the-child spec)) '(cylinder cone))
                      (third (the-child spec))
                      (or (ninth (the-child spec)) 0))
          :height (third (the-child spec))
          :width (or (eighth (the-child spec)) 0)
          :radius (max (fourth (the-child spec)) (fifth (the-child spec)))
          :radius-1 (fourth (the-child spec))
          :radius-2 (fifth (the-child spec))
          :display-controls (list :color (the piece-color)))))

(define-object model (base-object)
  :input-slots
  ((placement (cs-start-placement))
   (square-size 600)
   (tile-thickness 60)
   (ground-size 10000))
  :computed-slots
  ((occupied (let ((out nil))
               (dotimes (i 64 (nreverse out))
                 (when (svref (the placement) i) (push (cons i (svref (the placement) i)) out))))))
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
                                             :wheat :sienna)))
   (pieces :type 'chess-3d-piece :sequence (:size (length (the occupied)))
           :pkind (cs-kind-char (cdr (nth (the-child index) (the occupied))))
           :white? (eq :white (cs-color (cdr (nth (the-child index) (the occupied)))))
           :center (the (square-point (car (nth (the-child index) (the occupied))))))))

;;; ---------------- the page ----------------

(defun cs-glyph (p)
  (format nil "~a~a"
          (code-char (+ #x265A (ecase (cs-kind-char p)
                                 (#\K 0) (#\Q 1) (#\R 2) (#\B 3) (#\N 4) (#\P 5))))
          (code-char #xFE0E)))

(defun cs-scene-string (placement)
  "64 characters, a1 first: K Q R B N P for White, lower case for Black, a dot for empty."
  (let ((s (make-string 64 :initial-element #\.)))
    (dotimes (i 64 s)
      (let ((p (svref placement i)))
        (when p
          (setf (char s i) (if (eq (cs-color p) :white)
                               (cs-kind-char p)
                               (char-downcase (cs-kind-char p)))))))))

(defparameter *cs-btn* "padding:6px 14px;background:#2563eb;color:#fff;border-radius:6px;border:0;cursor:pointer;margin-right:8px")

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

(defun cs-int (x)
  "A square index from a page call: an integer, or digits in a string; anything else nil."
  (cond ((integerp x) x)
        ((stringp x) (parse-integer x :junk-allowed t))
        (t nil)))

;;; Board handling in the browser: selecting and dragging are local, so they make no
;;; call and the page does not shade; only a finished move calls the server, by
;;; clicking that move's hidden button (one per legal move, written by the server).
(defparameter *cs-board-js* "(function(){
var sel=null,down=null,DOT=String.fromCharCode(9679),NB=String.fromCharCode(160);
function sq(i){return document.querySelector('.chess-board td[data-sq=\\''+i+'\\']');}
function dests(i){var e=sq(i);var d=e&&e.getAttribute('data-dests');return d?d.split(' '):[];}
function msg(t){var m=document.getElementById('chess-local-msg');if(m){m.textContent=t||'';}}
function clear(){document.querySelectorAll('.chess-board td[data-sq]').forEach(function(td){
 if(td.classList.contains('chess-hl')){td.classList.remove('chess-hl');td.style.background=td.getAttribute('data-bg');
 if(!td.getAttribute('data-p')){td.textContent=NB;}}});sel=null;}
function live(){if(sel===null){return;}var e=sq(sel);if(!e||!e.classList.contains('chess-hl')){sel=null;}}
function select(i){clear();sel=i;var e=sq(i);e.classList.add('chess-hl');e.style.background='#f7ec6e';
 dests(i).forEach(function(t){var x=sq(t);if(!x){return;}x.classList.add('chess-hl');
 if(x.getAttribute('data-p')){x.style.background='#e9967a';}else{x.textContent=DOT;}});}
function go(f,t){var b=document.querySelector('.chess-moves button[data-mv=\\''+f+'-'+t+'\\']');
 if(!b){return false;}
 var a=sq(f),z=sq(t);clear();
 if(a&&z){var g=a.querySelector('.chess-g');if(g){g.style.visibility='';z.textContent='';z.appendChild(g);
 z.style.color=a.style.color;z.style.textShadow=a.style.textShadow;a.textContent=NB;}}
 document.querySelectorAll('.chess-board td[data-dests]').forEach(function(td){td.removeAttribute('data-dests');});
 var tb=document.querySelector('table.chess-board');
 window.chessOwnPly=(tb?parseInt(tb.getAttribute('data-ply'),10):NaN)+1;b.click();return true;}
function cell(el){return el&&el.closest?el.closest('.chess-board td[data-sq]'):null;}
document.addEventListener('pointerdown',function(e){
 var td=cell(e.target);if(!td){return;}stopAnim();
 if(e.button!==undefined&&e.button>0){return;}
 live();msg('');var i=td.getAttribute('data-sq');
 if(sel!==null&&sel!==i&&dests(sel).indexOf(i)>=0){e.preventDefault();go(sel,i);return;}
 if(td.getAttribute('data-dests')){e.preventDefault();var was=(sel===i);select(i);
  down={sq:i,x:e.clientX,y:e.clientY,was:was,ghost:null};return;}
 var n=td.closest('.chess-board').getAttribute('data-note');
 if(n&&td.getAttribute('data-p')){msg(n);}
 clear();});
document.addEventListener('pointermove',function(e){
 if(!down){return;}
 if(!down.ghost){if(Math.abs(e.clientX-down.x)+Math.abs(e.clientY-down.y)<6){return;}
  var td=sq(down.sq);var g=td&&td.querySelector('.chess-g');if(!g){down=null;return;}
  var h=document.createElement('div');h.textContent=g.textContent;
  h.style.cssText='position:fixed;pointer-events:none;z-index:9999;transform:translate(-50%,-50%) scale(1.15);font-size:'+getComputedStyle(td).fontSize+';color:'+td.style.color+';text-shadow:'+td.style.textShadow;
  document.body.appendChild(h);down.ghost=h;g.style.visibility='hidden';}
 e.preventDefault();down.ghost.style.left=e.clientX+'px';down.ghost.style.top=e.clientY+'px';},{passive:false});
function end(e,cancel){if(!down){return;}var d=down;down=null;
 if(d.ghost){d.ghost.remove();var s=sq(d.sq);var g=s&&s.querySelector('.chess-g');if(g){g.style.visibility='';}
  if(!cancel){var t=cell(document.elementFromPoint(e.clientX,e.clientY));
   var ti=t&&t.getAttribute('data-sq');
   if(ti&&ti!==d.sq&&dests(d.sq).indexOf(ti)>=0){go(d.sq,ti);}}
  return;}
 if(d.was&&!cancel){clear();}}
document.addEventListener('pointerup',function(e){end(e,false);});
document.addEventListener('pointercancel',function(e){end(e,true);});
document.addEventListener('dragstart',function(e){if(cell(e.target)){e.preventDefault();}});
/* an arriving move slides: the board as last seen, compared with the board now */
var A=window.chess2d={anim:false,runs:0},last=null,copies=[],hidden=[],animT=null,lq=false;
function snap(){var tb=document.querySelector('table.chess-board');if(!tb){return null;}
 var o={ply:tb.getAttribute('data-ply'),sq:{}};
 tb.querySelectorAll('td[data-sq]').forEach(function(td){var k=td.getAttribute('data-k')||'',c=td.getAttribute('data-c')||'';
  if(k&&c){var g=td.querySelector('.chess-g');
   o.sq[td.getAttribute('data-sq')]={p:c+k,t:g?g.textContent:'',color:td.style.color,shadow:td.style.textShadow};}});
 return o;}
function keyOf(o){if(!o){return '';}var s=o.ply+'|';for(var i=0;i<64;i++){var x=o.sq[i];s+=x?x.p:'..';}return s;}
function stopAnim(){if(animT){clearTimeout(animT);animT=null;}
 copies.forEach(function(h){h.remove();});copies=[];
 hidden.forEach(function(g){g.style.visibility='';});hidden=[];A.anim=false;}
function centre(td){var r=td.getBoundingClientRect();return {x:r.left+r.width/2,y:r.top+r.height/2};}
function copyAt(td,s,fs){var h=document.createElement('div');h.className='chess-anim';h.textContent=s.t;var p=centre(td);
 h.style.cssText='position:fixed;pointer-events:none;z-index:9999;transform:translate(-50%,-50%);left:'+p.x+'px;top:'+p.y+'px;font-size:'+fs+';color:'+s.color+';text-shadow:'+s.shadow;
 document.body.appendChild(h);copies.push(h);return h;}
function dist(a,b){a=+a;b=+b;return Math.abs(a%8-b%8)+Math.abs(Math.floor(a/8)-Math.floor(b/8));}
function look(){var now=snap();if(keyOf(now)===keyOf(last)){return;}
 var prev=last,own=!!now&&parseInt(now.ply,10)===window.chessOwnPly;last=now;stopAnim();
 if(!now||!prev||own){return;}
 var pp=parseInt(prev.ply,10),np=parseInt(now.ply,10);if(isNaN(pp)||np!==pp+1){return;}
 if(window.matchMedia&&window.matchMedia('(prefers-reduced-motion: reduce)').matches){return;}
 var arrived=[],left=[],movers=[],k;
 for(k in now.sq){if(!prev.sq[k]||prev.sq[k].p!==now.sq[k].p){arrived.push(k);}}
 for(k in prev.sq){if(!now.sq[k]||now.sq[k].p!==prev.sq[k].p){left.push(k);}}
 arrived.forEach(function(t){var best=-1,bd=1e9;
  for(var j=0;j<left.length;j++){if(prev.sq[left[j]].p===now.sq[t].p){var d=dist(left[j],t);if(d<bd){bd=d;best=j;}}}
  if(best>=0){movers.push({from:left.splice(best,1)[0],to:t});}});
 if(movers.length<1||movers.length>2){return;}
 A.runs++;A.anim=true;
 movers.forEach(function(m){var a=sq(m.from),z=sq(m.to);if(!a||!z){return;}
  var h=copyAt(a,prev.sq[m.from],getComputedStyle(z).fontSize),q=centre(z);
  var g=z.querySelector('.chess-g');if(g){g.style.visibility='hidden';hidden.push(g);}
  h.getBoundingClientRect();h.style.transition='left 1500ms ease-in-out,top 1500ms ease-in-out';
  h.style.left=q.x+'px';h.style.top=q.y+'px';});
 left.forEach(function(f){var a=sq(f);if(!a){return;}
  var h=copyAt(a,prev.sq[f],getComputedStyle(a).fontSize);
  h.getBoundingClientRect();h.style.transition='opacity 1500ms ease-in-out';h.style.opacity='0';});
 animT=setTimeout(stopAnim,1500);}
function ours(r){if(r.type!=='childList'){return false;}
 var ns=[].slice.call(r.addedNodes).concat([].slice.call(r.removedNodes));
 return ns.length>0&&ns.every(function(n){return n.classList&&n.classList.contains('chess-anim');});}
try{new MutationObserver(function(rs){if(rs.every(ours)){return;}
  if(!lq){lq=true;setTimeout(function(){lq=false;look();},0);}})
 .observe(document.body,{subtree:true,childList:true,attributes:true,attributeFilter:['data-k','data-c','data-ply']});}
catch(e){console.warn('chess2d observer',e);}
look();
})();")

;;; The 3D park board in the browser.  Each piece node carries its own TouchSensor and
;;; PlaneSensor, made once per scene and only enabled or disabled after that; markers, the
;;; yellow pad, the lit square and the ghost are made once per scene under Switches.  Nothing
;;; is added to or removed from the scene while a press is handled.  A headset gets touch
;;; sensors only: click a piece, then click a marker.  A move is played by clicking the 2D
;;; board's hidden button, exactly as the 2D board does.
(defparameter *cs-3d-js* "(function(){
var SQ=600,KEY='chess3d',VPID=null;
var st=window.chess3d={proxies:[],selected:null,markers:[],hover:null,drag:null,anim:false,redraws:0,ghost:false,ghostKinds:0,
 lastError:sessionStorage.getItem('chess-3d-error')||''};
function showErr(){var e=document.getElementById('chess-3d-error');if(!e){return;}
 if(st.lastError){e.textContent='Last 3D error: '+st.lastError;e.style.display='';}else{e.textContent='';e.style.display='none';}}
function rec(x){var m=(x&&x.message)?x.message:String(x);st.lastError=m;
 try{sessionStorage.setItem('chess-3d-error',m);}catch(e){}showErr();}
window.addEventListener('error',function(ev){rec(ev.error||ev.message);});
window.addEventListener('unhandledrejection',function(ev){rec(ev.reason);});
if(window.XRSession&&XRSession.prototype.requestAnimationFrame&&!XRSession.prototype.chess3dWrapped){
 var rafX=XRSession.prototype.requestAnimationFrame;
 XRSession.prototype.requestAnimationFrame=function(cb){var sess=this;
  return rafX.call(this,function(t,f){try{xrFrame(sess,t,f);return cb(t,f);}catch(e){rec(e);throw e;}});};
 XRSession.prototype.chess3dWrapped=true;}
/* the reference space the session's last request resolved to; 'local' is tried as 'local-floor' first */
var RS=null,floor=false;st.floor=false;st.teleports=0;st.aim=null;st.ring=false;
function rsGot(s,fl){RS=s;floor=fl;st.floor=fl;try{seatTick();}catch(e){rec(e);}return s;}
if(navigator.xr&&navigator.xr.requestSession&&!navigator.xr.chess3dFloor){
 var rqs=navigator.xr.requestSession;
 navigator.xr.requestSession=function(mode,opts){var o={},k;opts=opts||{};for(k in opts){o[k]=opts[k];}
  var of=(o.optionalFeatures||[]).slice();if(of.indexOf('local-floor')<0){of.push('local-floor');}o.optionalFeatures=of;
  return rqs.call(this,mode,o);};
 navigator.xr.chess3dFloor=true;}
if(window.XRSession&&XRSession.prototype.requestReferenceSpace&&!XRSession.prototype.chess3dRS){
 var rrs=XRSession.prototype.requestReferenceSpace;
 XRSession.prototype.requestReferenceSpace=function(type){var sess=this,args=arguments;
  if(type==='local'){
   return rrs.call(sess,'local-floor').then(function(s){return rsGot(s,true);},
    function(){floor=false;st.floor=false;return rrs.apply(sess,args).then(function(s){return rsGot(s,false);});});}
  return rrs.apply(this,arguments).then(function(s){return rsGot(s,floor);});};
 XRSession.prototype.chess3dRS=true;}
if(document.readyState==='loading'){document.addEventListener('DOMContentLoaded',showErr);}else{showErr();}
/* headset frame rate: whole seconds counted while a session stands, its first two skipped */
var FPS=null,wasXR=false;st.fps=null;
function showFps(m){var e=document.getElementById('chess-3d-fps');if(!e){return;}
 if(m){e.textContent=m;e.style.display='';}else{e.textContent='';e.style.display='none';}}
function showFpsSaved(){var m='';try{m=sessionStorage.getItem('chess-3d-fps')||'';}catch(e){}showFps(m);}
if(document.readyState==='loading'){document.addEventListener('DOMContentLoaded',showFpsSaved);}else{showFpsSaved();}
function fpsCount(sess,t){
 if(!FPS||FPS.sess!==sess){FPS={sess:sess,t0:t,sec:null,n:0,counts:[]};}
 var u=t-FPS.t0-2000;if(u<0){return;}var s=Math.floor(u/1000);
 if(FPS.sec===null){FPS.sec=s;FPS.n=0;}
 if(s!==FPS.sec){FPS.counts.push(FPS.n);for(var k=FPS.sec+1;k<s;k++){FPS.counts.push(0);}FPS.sec=s;FPS.n=0;}
 FPS.n++;}
function fpsEnd(){var F=FPS;FPS=null;if(!F||F.counts.length<3){return;}
 var c=F.counts,sum=0,w=Infinity;c.forEach(function(x){sum+=x;if(x<w){w=x;}});
 var A=Math.round(sum/c.length),W=Math.round(w);
 st.fps={avg:A,worst:W,secs:c.length};
 var m='Headset frame rate: average '+A+', worst second '+W+', over '+c.length+' s ('+(isTable()?'table-top':'park')+')';
 try{sessionStorage.setItem('chess-3d-fps',m);}catch(e){}showFps(m);}
function fpsTick(){var on=xrOn();if(wasXR&&!on){fpsEnd();}wasXR=on;}
function xrOn(){var g=window.GWL_XITE;return !!(g&&g.active);}
/* per scene: the piece entries {n,k,c,out,ts,ps}, the Switch-held UI, the press in hand */
var entries=[],UI=null,press=null,dragged=false,pendingGone=[],VS=null;
var PM=null,PS=null,PD=null,PW=null,PCont=null,kept=[],animJob=null,asked=false,lastPly=null;
st.animMs=0;
function chOf(e){return e?(e.c==='w'?e.k:e.k.toLowerCase()):'.';}
st.pieces=function(){var s='';for(var i=0;i<64;i++){s+=chOf(PM&&PM[i]);}return s;};
function wanted(){var o=[],i;for(i=0;i<64;i++){o.push('.');}
 document.querySelectorAll('.chess-board td[data-sq]').forEach(function(td){
  var i=parseInt(td.getAttribute('data-sq'),10),k=td.getAttribute('data-k')||'',c=td.getAttribute('data-c')||'';
  if(i>=0&&i<64&&k&&c){o[i]=(c==='w')?k.toUpperCase():k.toLowerCase();}});return o.join('');}
function info(){var o={};document.querySelectorAll('.chess-board td[data-sq]').forEach(function(td){
 var i=parseInt(td.getAttribute('data-sq'),10);var d=td.getAttribute('data-dests');
 o[i]={dests:d?d.split(' ').filter(Boolean).map(Number):[],piece:!!td.getAttribute('data-p')};});return o;}
function sqX(i){return ((i%8)-3.5)*SQ;}
function sqY(i){return (Math.floor(i/8)-3.5)*SQ;}
function sqAt(x,y){var f=Math.floor(x/SQ+4),r=Math.floor(y/SQ+4);return (f>=0&&f<8&&r>=0&&r<8)?r*8+f:null;}
function vec(x,y,z){return new X3D.SFVec3f(x,y,z);}
function col(r,g,b){return new X3D.SFColor(r,g,b);}
function place(e,i){e.n.translation=vec(sqX(i),sqY(i),0);}
function setSw(s,on){var w=on?0:-1;if(s.whichChoice!==w){s.whichChoice=w;}}
function takeOut(e){try{var c=PCont.children;for(var j=c.length-1;j>=0;j--){if(c[j]===e.n){c.splice(j,1);break;}}}
 catch(x){rec(x);}e.out=true;kept.push(e);}
function finish(){if(!animJob){return;}var a=animJob;animJob=null;st.anim=false;
 a.moves.forEach(function(m){place(m.e,m.to);});
 a.gone.forEach(function(e){if(press){pendingGone.push(e);}else{takeOut(e);}});}
function animate(moves,gone,ms){var job={moves:moves,gone:gone},t0=null;animJob=job;st.anim=true;st.animMs=ms;
 function step(ts){if(animJob!==job){return;}if(t0===null){t0=ts;}var u=Math.min(1,(ts-t0)/ms);
  moves.forEach(function(m){var fx=sqX(m.from),fy=sqY(m.from),tx=sqX(m.to),ty=sqY(m.to);
   m.e.n.translation=vec(fx+(tx-fx)*u,fy+(ty-fy)*u,(m.e.k==='N')?600*Math.sin(Math.PI*u):0);});
  if(u<1){requestAnimationFrame(step);}else{finish();}}
 requestAnimationFrame(step);
 setTimeout(function(){if(animJob===job){finish();}},ms+300);}
function reconcile(w,mayAnim){finish();
 var movers=[],needs=[],moves=[],i;
 for(i=0;i<64;i++){var e=PM[i];if(e&&chOf(e)===w[i]){continue;}
  if(e){movers.push({e:e,from:i});PM[i]=null;}
  if(w[i]!=='.'){needs.push(i);}}
 needs=needs.filter(function(t){var best=-1,bd=1e9;
  for(var j=0;j<movers.length;j++){if(chOf(movers[j].e)===w[t]){var f=movers[j].from;
   var d=Math.abs(f%8-t%8)+Math.abs(Math.floor(f/8)-Math.floor(t/8));if(d<bd){bd=d;best=j;}}}
  if(best<0){return true;}var m=movers.splice(best,1)[0];PM[t]=m.e;moves.push({e:m.e,from:m.from,to:t});return false;});
 var gone=movers.map(function(m){return m.e;});
 var anim=mayAnim&&moves.length>=1&&moves.length<=2&&
  !(window.matchMedia&&window.matchMedia('(prefers-reduced-motion: reduce)').matches);
 if(!anim){moves.forEach(function(m){place(m.e,m.to);});gone.forEach(takeOut);}
 needs=needs.filter(function(t){for(var j=0;j<kept.length;j++){if(chOf(kept[j])===w[t]){
  var e=kept.splice(j,1)[0];place(e,t);try{PCont.children.push(e.n);}catch(x){rec(x);}
  e.out=false;PM[t]=e;return false;}}return true;});
 if(anim){var tbp=document.querySelector('table.chess-board'),
  own=!!tbp&&parseInt(tbp.getAttribute('data-ply'),10)===window.chessOwnPly;animate(moves,gone,own?400:1500);}
 if(needs.length&&!asked){asked=true;st.redraws++;var b=document.getElementById('chess-redraw-3d');if(b){b.click();}}}
function mapFrom(ds){PM=[];kept=[];pendingGone=[];var j=0;
 for(var i=0;i<64;i++){var c=ds[i];if(c==='.'){PM.push(null);continue;}
  var e=entries[j++];e.k=c.toUpperCase();e.c=(c===e.k)?'w':'b';
  if(e.out){try{PCont.children.push(e.n);}catch(x){rec(x);}e.out=false;}
  place(e,i);PM.push(e);}}
function go(f,t){var bs=document.querySelectorAll('.chess-moves button');var b=null;
 for(var i=0;i<bs.length;i++){if(bs[i].getAttribute('data-mv')===f+'-'+t){b=bs[i];break;}}
 if(!b){return false;}
 document.querySelectorAll('.chess-board td[data-dests]').forEach(function(td){td.removeAttribute('data-dests');});
 st.selected=null;st.hover=null;refresh();
 var tb=document.querySelector('table.chess-board');
 window.chessOwnPly=(tb?parseInt(tb.getAttribute('data-ply'),10):NaN)+1;b.click();setTimeout(tick,0);return true;}
function select(i){st.selected=i;refresh();}
function dragAt(x,y){var p=press;p.moved=true;dragged=true;var over=sqAt(x,y);p.last=over;
 st.drag={from:p.from,over:over};
 UI.ghost.tf.translation=vec(x,y,150);var gi=UI.ghost.idx[chOf(p.e)];
 if(gi!==undefined){if(UI.ghost.sw.whichChoice!==gi){UI.ghost.sw.whichChoice=gi;}st.ghost=true;}
 if(over===null){setSw(UI.lit.sw,false);return;}
 var inf=info(),ok=over!==p.from&&!!inf[p.from]&&inf[p.from].dests.indexOf(over)>=0;
 var c=ok?col(0.2,1,0.2):col(1,0.15,0.1);UI.lit.mat.diffuseColor=c;UI.lit.mat.emissiveColor=c;
 UI.lit.tf.translation=vec(sqX(over),sqY(over),28);setSw(UI.lit.sw,true);}
function endDrag(){if(UI){if(UI.ghost.sw.whichChoice!==-1){UI.ghost.sw.whichChoice=-1;}setSw(UI.lit.sw,false);}st.ghost=false;st.drag=null;}
function wire(e,cb,hov){
 function sqOf(){return (PM&&!e.out)?PM.indexOf(e):-1;}
 hov(e.ts,'piece',sqOf);
 cb(e.ps,'isActive',function(a){
  if(a){var i=sqOf();if(i<0){return;}press={e:e,from:i,x:sqX(i),y:sqY(i),moved:false,t0:null,last:null};dragged=false;return;}
  var p=press;press=null;endDrag();
  pendingGone.forEach(takeOut);pendingGone=[];
  if(p&&p.moved){setTimeout(function(){dragged=false;},100);
   var inf=info(),d=p.last;
   if(d!==null&&d!==p.from&&inf[p.from]&&inf[p.from].dests.indexOf(d)>=0){go(p.from,d);}}});
 cb(e.ps,'trackPoint_changed',function(t){
  if(!press||press.e!==e){return;}var E=eye();if(!E){return;}
  if(!press.moved){if(!press.t0){press.t0={x:t.x,y:t.y};return;}
   var mx=t.x-press.t0.x,my=t.y-press.t0.y;if(mx*mx+my*my<=100*100){return;}}
  var px=press.x+t.x,py=press.y+t.y,pz=t.z;if(E.z-pz<=1e-6){return;}
  var s=E.z/(E.z-pz);dragAt(E.x+(px-E.x)*s,E.y+(py-E.y)*s);});
 cb(e.ps,'translation_changed',function(p){
  if(!press||press.e!==e||eye()){return;}
  if(!press.moved&&p.x*p.x+p.y*p.y<=100*100){return;}
  dragAt(press.x+p.x,press.y+p.y);});
 cb(e.ts,'touchTime',function(){if(dragged){return;}var i=sqOf();
  if(i>=0){var inf=info();if(inf[i]&&inf[i].dests.length){select(i);}}});}
function setup(scene,cont,nodes){
 function mk(n){return scene.createNode(n);}
 function tf(x,y,z){var t=mk('Transform');t.translation=vec(x,y,z);return t;}
 function shape(w,l,h,rgb,tr){var s=mk('Shape'),a=mk('Appearance'),m=mk('Material'),b=mk('Box');
  m.diffuseColor=col(rgb[0],rgb[1],rgb[2]);m.emissiveColor=col(rgb[0],rgb[1],rgb[2]);m.transparency=tr;
  a.material=m;b.size=vec(w,l,h);s.appearance=a;s.geometry=b;return s;}
 function sw(child){var s=mk('Switch');s.whichChoice=-1;s.children.push(child);cont.children.push(s);return s;}
 function cb(node,field,fn){node.addFieldCallback(KEY,field,fn);}
 function hov(ts,kind,f){cb(ts,'isOver',function(o){var q=f();
  if(o){st.hover={kind:kind,sq:q};}else if(st.hover&&st.hover.kind===kind&&st.hover.sq===q){st.hover=null;}});}
 entries=nodes.map(function(n){
  var e={n:n,k:'',c:'',out:false,ts:mk('TouchSensor'),ps:mk('PlaneSensor'),en:false,pen:false};
  try{e.ps.autoOffset=false;}catch(x){}
  e.ts.enabled=false;e.ps.enabled=false;
  n.children.push(e.ts);n.children.push(e.ps);
  wire(e,cb,hov);return e;});
 UI={markers:[],pads:[]};
 /* headset: the teleport marker and the comfort ring, root Transforms in the scene's own frame (metres) */
 try{var at=mk('Transform'),asw=mk('Switch'),as=mk('Shape'),aa=mk('Appearance'),am=mk('Material'),ab=mk('Box');
  asw.whichChoice=-1;am.diffuseColor=col(0.55,0.8,1);am.emissiveColor=col(0.3,0.5,0.7);
  aa.material=am;ab.size=vec(0.5,0.02,0.5);as.appearance=aa;as.geometry=ab;
  asw.children.push(as);at.children.push(asw);scene.rootNodes.push(at);UI.aim={sw:asw,tf:at};}catch(x){rec(x);}
 try{var rt=mk('Transform'),rsw=mk('Switch'),rsh=mk('Shape'),ra=mk('Appearance'),rm=mk('Material'),
   rf=mk('IndexedFaceSet'),rc=mk('Coordinate'),RP=new X3D.MFVec3f(),RI=new X3D.MFInt32(),RN=24,q;
  rsw.whichChoice=-1;rm.diffuseColor=col(0,0,0);ra.material=rm;
  for(q=0;q<RN;q++){var an=2*Math.PI*q/RN,ca=Math.cos(an),sa=Math.sin(an);
   RP.push(vec(0.45*ca,0.45*sa,-0.5));RP.push(vec(2*ca,2*sa,-0.5));}
  for(q=0;q<RN;q++){var q1=(q+1)%RN;[2*q,2*q+1,2*q1+1,2*q1,-1].forEach(function(n){RI.push(n);});}
  rc.point=RP;rf.coord=rc;rf.coordIndex=RI;rf.solid=false;rsh.appearance=ra;rsh.geometry=rf;
  rsw.children.push(rsh);rt.children.push(rsw);scene.rootNodes.push(rt);UI.ring={sw:rsw,tf:rt};}catch(x){rec(x);}
 /* light from above in the scene's own y-up frame: X_ITE's headlight is switched off in navTick */
 var nl=0;[[[-0.35,-1,-0.45],0.95],[[0.5,-0.25,0.8],0.45]].forEach(function(L){
  try{var dl=mk('DirectionalLight');dl.direction=vec(L[0][0],L[0][1],L[0][2]);dl.intensity=L[1];dl.global=true;
   scene.rootNodes.push(dl);nl++;}catch(x){rec(x);}});
 st.lights=nl;
 for(var d=0;d<64;d++){(function(d){
  var pt=tf(sqX(d),sqY(d),3),pts=mk('TouchSensor'),pb=mk('Shape'),pa=mk('Appearance'),pm=mk('Material'),bx=mk('Box');
  pm.transparency=1;pa.material=pm;bx.size=vec(590,590,6);pb.appearance=pa;pb.geometry=bx;pts.enabled=false;
  pt.children.push(pts);pt.children.push(pb);var psw=sw(pt);
  cb(pts,'touchTime',function(){if(dragged){return;}
   if(st.selected!==null&&st.markers.indexOf(d)>=0){go(st.selected,d);}
   else{var inf=info();if(inf[d]&&inf[d].dests.length){select(d);}}});
  hov(pts,'square',function(){return d;});
  UI.pads.push({ts:pts,sw:psw,on:false});
  var t=tf(sqX(d),sqY(d),0),ts=mk('TouchSensor');
  var low=tf(0,0,15);low.children.push(shape(480,480,20,[0.1,0.8,0.2],0));
  var post=tf(0,0,750);post.children.push(shape(60,60,1500,[0.1,0.8,0.2],0.4));
  t.children.push(ts);t.children.push(low);t.children.push(post);
  cb(ts,'touchTime',function(){if(st.selected!==null&&st.markers.indexOf(d)>=0){go(st.selected,d);}});
  hov(ts,'marker',function(){return d;});
  UI.markers.push({sw:sw(t),on:false});})(d);}
 var y=tf(0,0,12);y.children.push(shape(560,560,20,[1,0.9,0.1],0));UI.yellow={sw:sw(y),tf:y,at:null};
 var ls=shape(580,580,12,[0.2,1,0.2],0.15),l=tf(0,0,28);l.children.push(ls);
 UI.lit={sw:sw(l),tf:l,mat:ls.appearance.material};
 var g=tf(0,0,150),gs=mk('Switch');gs.whichChoice=-1;g.children.push(gs);cont.children.push(g);
 UI.ghost={sw:gs,tf:g,idx:{},n:0};st.ghostKinds=0;
 /* the table-top handle along the viewer's near edge, shown only in a table-top session */
 var tb0=document.querySelector('.chess-board'),side=(tb0&&tb0.getAttribute('data-side')==='black')?-1:1;
 var ht=tf(0,side*-2850,75),hts=mk('TouchSensor'),hs=shape(4800,300,150,[0.45,0.45,0.45],0);
 hts.enabled=false;ht.children.push(hts);ht.children.push(hs);
 UI.handle={sw:sw(ht),ts:hts,mat:hs.appearance.material,on:false};
 cb(hts,'isOver',function(o){var c=o?0.8:0.45;UI.handle.mat.diffuseColor=col(c,c,c);UI.handle.mat.emissiveColor=col(c,c,c);
  if(o){st.hover={kind:'handle',sq:null};}else if(st.hover&&st.hover.kind==='handle'){st.hover=null;}});
 cb(hts,'isActive',function(a){
  if(a){held={last:null};st.handle=true;return;}
  held=null;st.handle=false;
  try{var v=vp(),w=v.browser.currentScene.getNamedNode(v.opts.worldDef).translation;v.opts.xrTranslation=[w.x,w.y,w.z];}
  catch(x){rec(x);}});}
/* a translucent copy of a piece node: Transforms and Groups become Transforms, Shapes share
   their geometry with a new half-transparent Material; sensors and anything else are skipped */
function copyNode(scene,n,root){var t='';try{t=n.getNodeTypeName();}catch(x){return null;}
 if(t==='Transform'||t==='Group'){var o=scene.createNode('Transform');
  if(t==='Transform'){var a=n.translation,r=n.rotation,s=n.scale,c=n.center;
   if(!root){o.translation=vec(a.x,a.y,a.z);}
   o.rotation=new X3D.SFRotation(r.x,r.y,r.z,r.angle);o.scale=vec(s.x,s.y,s.z);o.center=vec(c.x,c.y,c.z);}
  var ch=n.children;for(var i=0;i<ch.length;i++){var k=copyNode(scene,ch[i],false);if(k){o.children.push(k);}}
  return o;}
 if(t==='Shape'){var sh=scene.createNode('Shape'),ap=scene.createNode('Appearance'),m=scene.createNode('Material');
  var dc=null;try{dc=n.appearance.material.diffuseColor;}catch(x){}
  if(dc){m.diffuseColor=col(dc.r,dc.g,dc.b);}m.transparency=0.5;
  ap.material=m;sh.appearance=ap;sh.geometry=n.geometry;return sh;}
 return null;}
function ghosts(scene){if(!UI||press){return;}var G=UI.ghost;
 entries.forEach(function(e){if(!e.k){return;}var k=chOf(e);if(G.idx[k]!==undefined){return;}
  var o=copyNode(scene,e.n,true);if(!o){return;}G.idx[k]=G.n++;G.sw.children.push(o);});
 st.ghostKinds=G.n;}
function refresh(){if(!UI||!PM){return;}
 var inf=info(),act=xrOn(),prox=[],mks=[],d;
 var tt=act&&isTable();
 if(UI.handle.on!==tt){setSw(UI.handle.sw,tt);UI.handle.ts.enabled=tt;UI.handle.on=tt;}
 if(!tt&&held){held=null;st.handle=false;}
 if(st.selected!==null&&!(inf[st.selected]&&inf[st.selected].dests.length)){st.selected=null;}
 entries.forEach(function(e){var i=e.out?-1:PM.indexOf(e);
  var on=i>=0&&!!inf[i]&&inf[i].dests.length>0,pon=on&&!act;
  if(e.en!==on){e.ts.enabled=on;e.en=on;}
  if(e.pen!==pon&&!(press&&press.e===e)){e.ps.enabled=pon;e.pen=pon;}
  if(on){prox.push(i);}});
 st.proxies=prox.sort(function(a,b){return a-b;});
 var ds=(st.selected!==null)?inf[st.selected].dests:[];
 for(d=0;d<64;d++){var on=ds.indexOf(d)>=0;
  if(UI.markers[d].on!==on){setSw(UI.markers[d].sw,on);UI.markers[d].on=on;}if(on){mks.push(d);}}
 st.markers=mks;
 var pads=[];
 for(d=0;d<64;d++){var po=(!!inf[d]&&inf[d].dests.length>0)||mks.indexOf(d)>=0;
  if(UI.pads[d].on!==po){setSw(UI.pads[d].sw,po);UI.pads[d].ts.enabled=po;UI.pads[d].on=po;}if(po){pads.push(d);}}
 st.pads=pads;
 if(st.hover&&st.hover.kind==='square'&&pads.indexOf(st.hover.sq)<0){st.hover=null;}
 if(st.hover&&st.hover.kind==='marker'&&mks.indexOf(st.hover.sq)<0){st.hover=null;}
 var s=st.selected;
 if(s!==null){if(UI.yellow.at!==s){UI.yellow.tf.translation=vec(sqX(s),sqY(s),12);UI.yellow.at=s;}setSw(UI.yellow.sw,true);}
 else{setSw(UI.yellow.sw,false);}}
function viewpoint(scene,v){
 try{var g=window.GWL_XITE;
  if(v.opts&&v.opts.viewAll===true&&g&&!g.active){
   var vpt=scene.createNode('Viewpoint');
   vpt.position=vec(0,4500,5400);vpt.orientation=new X3D.SFRotation(1,0,0,-0.6947);
   vpt.centerOfRotation=vec(0,0,0);vpt.description='Your side';
   scene.rootNodes.push(vpt);vpt.set_bind=true;}}
 catch(e){console.warn('chess3d viewpoint',e);}}
function pieceTick(){
 if(press){return;}
 var v=vp();if(!v||!v.browser||typeof X3D==='undefined'){return;}
 var scene=v.browser.currentScene;if(!scene){return;}
 if(scene!==VS){VS=scene;viewpoint(scene,v);}
 var wd=v.opts&&v.opts.worldDef;if(!wd){return;}
 var world=null;try{world=scene.getNamedNode(wd);}catch(e){}if(!world){return;}
 var tb=document.querySelector('table.chess-board');if(!tb){return;}
 var ds=tb.getAttribute('data-scene')||'';if(ds.length!==64){return;}
 var w=wanted(),ply=tb.getAttribute('data-ply'),n=0,i;
 for(i=0;i<64;i++){if(ds[i]!=='.'){n++;}}
 if(scene!==PS){
  var cont=null;try{cont=world.children[1].children[0];}catch(e){}if(!cont){return;}
  var ch=cont.children;if(ch.length!==66+n){return;}
  var nodes=[];for(i=66;i<66+n;i++){nodes.push(ch[i]);}
  animJob=null;st.anim=false;asked=false;dragged=false;endDrag();
  PCont=cont;setup(scene,cont,nodes);PS=scene;
  mapFrom(ds);ghosts(scene);PD=ds;reconcile(w,false);PW=w;lastPly=ply;refresh();return;}
 if(ds!==PD){
  if(n===entries.length){animJob=null;st.anim=false;mapFrom(ds);ghosts(scene);reconcile(w,false);PW=w;}
  PD=ds;lastPly=ply;refresh();return;}
 if(w!==PW){
  var ok=(st.pieces()===PW)&&lastPly!==null&&ply!==null&&parseInt(ply,10)===parseInt(lastPly,10)+1;
  reconcile(w,ok);PW=w;refresh();}
 lastPly=ply;}
function navTick(){var v=vp();if(!v||!v.browser||typeof X3D==='undefined'){return;}
 var scene=v.browser.currentScene;if(!scene){return;}
 var nd=v.opts&&v.opts.navDef;if(!nd){return;}
 var ni=null;try{ni=scene.getNamedNode(nd);}catch(e){}if(!ni){return;}
 var want=xrOn()?[0.25,1.6,0.75]:[250,1600,750],cur=ni.avatarSize,same=!!cur&&cur.length===3;
 if(same){for(var i=0;i<3;i++){if(Math.abs(cur[i]-want[i])>1e-6){same=false;break;}}}
 if(!same){ni.avatarSize=new X3D.MFFloat(want[0],want[1],want[2]);}
 if(ni.headlight!==false){ni.headlight=false;}}
var seatKey=null,seatOpts=null,seatScene=null,xrWorld=null,seatOn=false,seatY=0;
st.seat='';
/* the headset seat, from the size heading's data-xr: S Y Z EYE */
function seatTick(){var v=vp();if(!v||!v.browser||!v.opts||typeof X3D==='undefined'){return;}
 var scene=v.browser.currentScene;if(!scene){return;}
 var h=document.getElementById('chess-3d-size');var txt=h?(h.getAttribute('data-xr')||''):'';
 var a=txt.split(' ').filter(Boolean).map(Number);if(a.length!==4||a.some(isNaN)){return;}
 var S=a[0],Y=a[1],Z=a[2],EYE=a[3],on=xrOn(),world=null,wd=v.opts.worldDef;
 if(wd){try{world=scene.getNamedNode(wd);}catch(e){}}
 if(!on){xrWorld=null;if(seatOn){floor=false;st.floor=false;}}seatOn=on;
 var sd=v.opts.seatDef,seat=null;if(sd){try{seat=scene.getNamedNode(sd);}catch(e){}if(!seat){return;}}
 var sy=(on&&floor)?0:EYE;seatY=sy;st.seatY=sy;
 if(seat){var sp=seat.position;if(!sp||Math.abs(sp.y-sy)>1e-9){seat.position=vec(0,sy,0);}}
 if(txt!==seatKey||v.opts!==seatOpts||scene!==seatScene){
  v.opts.xrScale=S;v.opts.xrTranslation=(on&&xrWorld)?xrWorld.slice():[0,Y,Z];
  if(seat){seat.position=vec(0,sy,0);seat.orientation=new X3D.SFRotation(0,0,1,0);}
  if(on&&world){world.scale=vec(S,S,S);var t=xrWorld||[0,Y,Z];world.translation=vec(t[0],t[1],t[2]);}
  seatKey=txt;seatOpts=v.opts;seatScene=scene;st.seat=txt;}
 if(on&&world){var w=world.translation;xrWorld=[w.x,w.y,w.z];}}
/* each headset frame: park size walks by thumbstick, table-top moves by the handle */
var xrBad=null,lastT=null,held=null;
st.walked=0;st.handle=false;
function isTable(){var h=document.getElementById('chess-3d-size');
 return !!h&&(h.getAttribute('data-xr')||'').indexOf('0.0001')===0;}
function xrFrame(sess,t,f){try{fpsCount(sess,t);}catch(e){rec(e);}if(xrBad===sess){return;}
 try{xrStep(sess,t,f);}catch(e){xrBad=sess;rec(e);}}
function xrStep(sess,t,f){
 if(!xrOn()||!RS){lastT=null;hideXR();return;}
 var v=vp();if(!v||!v.browser||!v.opts){return;}
 var scene=v.browser.currentScene;if(!scene){return;}
 var world=null;try{world=scene.getNamedNode(v.opts.worldDef);}catch(e){}if(!world){return;}
 if(!document.getElementById('chess-3d-size')){return;}
 var dt=(lastT===null)?0:Math.min(0.1,Math.max(0,(t-lastT)/1000));lastT=t;
 if(isTable()){hideXR();handleStep(sess,world);}
 else{if(walkStep(sess,f,world,dt)){lastWalk=t;}teleStep(sess,f,world);ringStep(f,t);}}
function walkStep(sess,f,world,dt){if(dt<=0){return;}
 var ss=sess.inputSources||[],src=null;
 for(var i=0;i<ss.length;i++){var g=ss[i].gamepad,ax=g&&g.axes;
  if(ax&&(Math.abs(ax[2]||0)>0.15||Math.abs(ax[3]||0)>0.15)){src=ss[i];break;}}
 if(!src){return;}
 var pose=f.getViewerPose(RS);if(!pose){return;}var m=pose.transform.matrix;
 var fx=-m[8],fz=-m[10],fl=Math.sqrt(fx*fx+fz*fz),rx=m[0],rz=m[2],rl=Math.sqrt(rx*rx+rz*rz);
 if(fl<1e-6||rl<1e-6){return;}fx/=fl;fz/=fl;rx/=rl;rz/=rl;
 var a2=src.gamepad.axes[2]||0,a3=src.gamepad.axes[3]||0,k=1.4*dt;
 var sx=(fx*-a3+rx*a2)*k,sz=(fz*-a3+rz*a2)*k;
 var w=world.translation;world.translation=vec(w.x-sx,w.y,w.z-sz);
 st.walked+=Math.sqrt(sx*sx+sz*sz);return true;}
function handleStep(sess,world){if(!held){return;}
 var ss=sess.inputSources||[],src=null;
 for(var i=0;i<ss.length;i++){var g=ss[i].gamepad;
  if(g&&g.buttons&&g.buttons[0]&&g.buttons[0].pressed){src=ss[i];break;}}
 var m=src&&src.matrix;if(!m){held.last=null;return;}
 var p=[m[12],m[13],m[14]];
 if(held.last){var w=world.translation;
  world.translation=vec(w.x+p[0]-held.last[0],w.y+p[1]-held.last[1],w.z+p[2]-held.last[2]);}
 held.last=p;}
/* park size: grip (button 1) aims a teleport at the floor, release jumps there; a comfort ring while walking */
var tele=false,aim=null,lastWalk=null;
function hideXR(){tele=false;aim=null;lastWalk=null;st.aim=null;st.ring=false;
 if(UI&&UI.aim){setSw(UI.aim.sw,false);}if(UI&&UI.ring){setSw(UI.ring.sw,false);}}
function teleStep(sess,f,world){
 var ss=sess.inputSources||[],src=null,i;
 for(i=0;i<ss.length;i++){var g=ss[i].gamepad;if(g&&g.buttons&&g.buttons[1]&&g.buttons[1].pressed){src=ss[i];break;}}
 if(src){tele=true;aim=null;var m=src.matrix;
  if(m){var oy=m[13]+seatY,dy=-m[9];
   if(dy<0){var tt=-oy/dy;if(tt>=0&&tt<20){aim=[m[12]-m[8]*tt,m[14]-m[10]*tt];}}}}
 else if(tele){tele=false;var p=aim;aim=null;
  if(p){var pose=f.getViewerPose(RS);
   if(pose){var h=pose.transform.position,w=world.translation;
    world.translation=vec(w.x-(p[0]-h.x),w.y,w.z-(p[1]-h.z));st.teleports++;}}}
 if(UI&&UI.aim){if(aim){UI.aim.tf.translation=vec(aim[0],0.01,aim[1]);}setSw(UI.aim.sw,!!aim);}
 st.aim=aim?[aim[0],aim[1]]:null;}
function ringStep(f,t){if(!UI||!UI.ring){return;}
 var on=lastWalk!==null&&t-lastWalk<300,pose=on?f.getViewerPose(RS):null;
 if(pose){var p=pose.transform.position,q=pose.transform.orientation;
  UI.ring.tf.translation=vec(p.x,p.y+seatY,p.z);
  var qw=Math.max(-1,Math.min(1,q.w)),s=Math.sqrt(1-qw*qw),a=2*Math.acos(qw);
  UI.ring.tf.rotation=(s<1e-6)?new X3D.SFRotation(0,0,1,0):new X3D.SFRotation(q.x/s,q.y/s,q.z/s,a);}
 else{on=false;}
 setSw(UI.ring.sw,on);st.ring=on;}
function tick(){try{if(!xrOn()){hideXR();}}catch(e){rec(e);}try{fpsTick();}catch(e){rec(e);}try{navTick();}catch(e){rec(e);}try{seatTick();}catch(e){rec(e);}try{pieceTick();}catch(e){rec(e);}try{refresh();}catch(e){rec(e);}}
var moQ=false;
try{new MutationObserver(function(rs){
  if(rs.every(function(r){var t=r.target;return t&&t.closest&&t.closest('#chess-3d-error,#chess-3d-fps');})){return;}
  if(!moQ){moQ=true;setTimeout(function(){moQ=false;tick();},0);}})
 .observe(document.body,{subtree:true,childList:true,attributes:true,attributeFilter:['data-dests','data-k','data-c']});}
catch(e){console.warn('chess3d observer',e);}
function vp(){var g=window.GWL_XITE;if(!g||!g.viewports){return null;}
 var v=g.viewports,ks=Array.isArray(v)?null:Object.keys(v),l=ks?ks.map(function(k){return v[k];}):v;
 for(var i=0;i<l.length;i++){if(l[i]&&l[i].browser){VPID=(l[i].id!==undefined)?l[i].id:(ks?ks[i]:i);return l[i];}}return null;}
function eye(){var g=window.GWL_XITE;if(!g||typeof g.pose!=='function'){return null;}
 var p=null;try{p=g.pose(VPID);}catch(e){return null;}
 if(!p||!p.position){return null;}var q=p.position;
 var qx=(q.x!==undefined)?q.x:q[0],qy=(q.y!==undefined)?q.y:q[1],qz=(q.z!==undefined)?q.z:q[2];
 var E={x:qx,y:-qz,z:qy},tb=document.querySelector('.chess-board');
 if(tb&&tb.getAttribute('data-side')==='black'){E.x=-E.x;E.y=-E.y;}
 return E;}
setInterval(tick,300);
})();")

(defun cs-page-js (poll-call arrive-call link-call key-id name-id table-id)
  "The page's small script: the visitor key and table from the browser, arrival, the link."
  (format nil "(function(){
function ev(){return {target:document.body,preventDefault:function(){},stopPropagation:function(){}};}
function poll(){var event=ev();~a}
function arrive(){var event=ev();~a}
function arriveLink(){var event=ev();~a}
function banner(m){var b=document.getElementById('chess-net');
if(!b){b=document.createElement('div');b.id='chess-net';b.style.cssText='position:fixed;top:0;left:0;right:0;z-index:10000;background:#fbbf24;color:#1f2937;text-align:center;padding:8px 12px;font-weight:bold';document.body.appendChild(b);}
b.textContent=m;}
function unbanner(){var b=document.getElementById('chess-net');if(b){b.remove();}}
function why(){var w='';try{(performance.getEntriesByType('resource')||[]).forEach(function(e){if(/gdlajax/i.test(e.name)){var s=e.responseStatus;w=s?(s===429?' (the server refused a script: too many requests from this address)':' (a script came back '+s+')'):' (a script did not arrive)';}});}catch(x){}return w||' (a script of the page did not load)';}
if(typeof gdlAjax!=='function'){var tries=parseInt(sessionStorage.getItem('chess-retry')||'0',10)||0;
if(tries>=3){banner('The page did not load completely'+why()+'. Please reload in a minute.');return;}
banner('The page did not load completely'+why()+'. Reloading...');sessionStorage.setItem('chess-retry',String(tries+1));
setTimeout(function(){location.reload();},[8000,20000,45000][tries]);return;}
sessionStorage.removeItem('chess-retry');
var k=localStorage.getItem('chess-visitor');
if(!k||!/^[a-z0-9]{16}$/.test(k)){k='';var c='abcdefghijklmnopqrstuvwxyz0123456789';var a=new Uint8Array(16);crypto.getRandomValues(a);for(var i=0;i<16;i++){k+=c[a[i]%36];}localStorage.setItem('chess-visitor',k);}
var p=new URLSearchParams(location.search);
var t=p.get('table')||localStorage.getItem('chess-table')||'';if(t){localStorage.setItem('chess-table',t);}
function put(id,v){var e=document.getElementById(id);if(e){e.value=v;e.dispatchEvent(new Event('change'));}}
var nm=localStorage.getItem('chess-name')||'';
put('~a',k);
var ne=document.getElementById('~a');
if(ne){ne.value=nm;ne.addEventListener('input',function(){localStorage.setItem('chess-name',ne.value);});}
if(nm){put('~a',nm);}
setTimeout(function(){if(t){put('~a',t);}setTimeout(p.get('table')?arriveLink:arrive,400);},300);
function linkFor(t){
var q=new URLSearchParams(location.search);
if(q.get('d')){return location.origin+'/prompt-lab/d/'+q.get('d')+'?d='+q.get('d')+'&table='+t;}
if(q.get('session')){return location.origin+'/prompt-lab/app?session='+q.get('session')+'&table='+t;}
return location.origin+location.pathname+'?table='+t;}
function fill(){var e=document.querySelector('.chess-link-box');if(!e){return;}
var t=e.getAttribute('data-table');if(!t){return;}
localStorage.setItem('chess-table',t);var l=linkFor(t);if(e.value!==l){e.value=l;}}
function look(){
var seated=!!document.querySelector('.chess-seated');
var s=document.getElementById('chess-setup');if(s){s.style.display=seated?'none':'';}
var nb=document.getElementById('chess-namebox');if(nb){nb.style.display=seated?'none':'';}
document.title=document.querySelector('.chess-myturn')?'Your move - Chess':'Chess';
var n=document.querySelector('.chess-local-note');var b=document.querySelector('.chess-link-box');
if(n&&b&&b.value){var h='';try{h=new URL(b.value).hostname;}catch(x){}n.style.display=(h==='localhost'||h==='127.0.0.1')?'':'none';}}
function tick(){fill();look();}
window.chessCopy=function(){var e=document.querySelector('.chess-link-box');if(!e){return;}
e.select();if(navigator.clipboard){navigator.clipboard.writeText(e.value);}else{document.execCommand('copy');}};
var lastBeat=null,still=0;
function dog(){var e=document.querySelector('[data-beat]');var b=e?e.getAttribute('data-beat'):'';
if(lastBeat!==null&&b===lastBeat){still++;}else{still=0;}
lastBeat=b;
if(still<3){unbanner();return;}
banner('Connection lost. Reconnecting...');
var ae=document.activeElement;
if(ae&&(ae.tagName==='TEXTAREA'||(ae.tagName==='INPUT'&&!/^(button|checkbox|radio|submit|hidden)$/.test(ae.type)))){return;}
function recent(){return Date.now()-parseInt(sessionStorage.getItem('chess-reload')||'0',10)<120000;}
if(recent()){return;}
fetch(location.href,{cache:'no-store'}).then(function(r){if(r.ok&&!recent()){sessionStorage.setItem('chess-reload',String(Date.now()));location.reload();}}).catch(function(){});}
setInterval(dog,10000);
setInterval(poll,10000);setTimeout(poll,1500);setInterval(tick,500);tick();
})();" poll-call arrive-call link-call key-id name-id name-id table-id))

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Chess")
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
   (viewport-toolbar-html
    (with-lhtml-string ()
      (:div :class "absolute left-1 top-1 z-10 flex items-center rounded bg-white/80 px-2 py-0.5 text-xs shadow backdrop-blur select-none"
        (:span :class "text-gray-600" "View")
        (str (the view-control form-control)))))
   ;; the headset sees the park set at life size: the model's own span in metres, grass on the floor
   (table-top? (equal (the xr-size-control value) "table"))
   (visitor-id (let ((k (the key-control value))) (and (cs-valid-key? k) k)))   ; the key kept in the browser
   (additional-header-content (string-append (call-next-method) (the datastar-head-content)
                                             "<style>#demo-busy-overlay{display:none !important}#chess-3d-opts input[type=checkbox]{width:18px;height:18px;appearance:auto}#chess-3d-wrap [id$='-reset-size']{right:auto !important;left:0.5rem !important}</style>"))
   (my-table-name nil :settable)
   (scene-placement nil :settable)   ; what the 3D pane was last drawn from; nil: the start placement
   (scene-black? nil :settable)      ; the 3D board turned for Black; follows my-color, set by sync!
   (beat 0 :settable)          ; raised on every heartbeat; the page's watchdog reads it
   (beat-html (with-lhtml-string ()
                (:span :style "display:none" :data-beat (format nil "~d" (the beat)))))
   (seen nil :settable)        ; copy of the shared table's state as this page last saw it
   (selected nil :settable)
   (notice "" :settable)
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
                                 (if p (str (cs-glyph p)) (str (string (code-char 160)))))))))))))))))))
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
      (:div :style "max-width:64rem;margin:0 auto;padding:8px 4px" :data-init (the datastar-stream-attribute)
        (:h1 :class "text-3xl font-bold text-gray-900 mb-6" "Play a friend")
        (cs-exp-watch! self)
        (:div :id "chess-namebox" :style "max-width:420px;margin-bottom:14px"
          (str (the name-form)))
        (:div :id "chess-setup" :style "margin-bottom:18px"
          (:button :type "button" :style *cs-big-btn*
                   :onclick (the (gdl-ajax-call :function-key :new-table))
                   "New table")
          (:div :style "margin-top:16px;max-width:420px;font-size:14px;color:#555"
            (str (the join-form))
            (:p :style "margin-top:8px"
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :sit-white))
                         "Play White")
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :sit-black))
                         "Play Black")
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :watch))
                         "Watch"))))
        (str (the play-section div))
        (:div :style "margin:12px 0;max-width:420px" (str (the show-3d-form)))
        (str (the view3d-section div))
        (:div :id "chess-3d-wrap" (str (the view3d-card))
          (:div :id "chess-3d-error" :style "display:none;color:#b91c1c;font-size:13px;margin:-20px 0 16px 0")
          (:div :id "chess-3d-fps" :style "display:none;color:#4b5563;font-size:13px;margin:-12px 0 16px 0"))
        (:details :style *cs-details-style*
          (:summary :style "cursor:pointer;font-weight:bold" "Play against the computer")
          (:div :style "padding-top:10px;max-width:420px"
            (:p :style "color:#555;font-size:14px;margin-bottom:8px"
                "Uses the table named in the join field above (table-1 if empty), or your current table.")
            (str (the computer-form))
            (:p :style "margin-top:10px"
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :play-white-vs-computer))
                         "Computer: I play White")
                (:button :type "button" :style *cs-btn*
                         :onclick (the (gdl-ajax-call :function-key :play-black-vs-computer))
                         "Computer: I play Black"))))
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
            (str (the exp-log-section div))))
        ;; the page asks its own tree to look at the shared table every 1.5 s
        (:div :style "display:none" (str (the key-control html-string)))
        (:button :type "button" :id "chess-redraw-3d" :style "display:none"
                 :onclick (the (gdl-ajax-call :function-key :redraw-3d)))
        (str (the beat-section div))
        (:script (str (cs-page-js (the (gdl-ajax-call :function-key :poll :quiet? t))
                                  (the (gdl-ajax-call :function-key :arrive :quiet? t))
                                  (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t))
                                  (symbol-name (the key-control id))
                                  (symbol-name (the name-control id))
                                  (symbol-name (the table-control id)))))
        (:script (str *cs-board-js*))
        (:script (str *cs-3d-js*)))))
   (show-3d-form
    (with-form-string (:class "grid gap-6")
      (:div :id "chess-3d-opts"
        (:label :style "display:flex;align-items:center;gap:8px;cursor:pointer"
          (str (the show-3d-control form-control))
          (:span "Show the 3D board (move the pieces with the mouse, or in a VR headset)")))
      (:div :id "chess-size-field"
        (str (the (param-field "Size in a headset" (the xr-size-control)))))))
   (view3d-html
    ;; the 3D card stays in the page; this section only shows or hides it and the size menu
    (if (the show-3d-control value)
        ""
        (with-lhtml-string () (:style "#chess-3d-wrap,#chess-size-field{display:none}"))))
   (view3d-head-html
    (with-lhtml-string ()
      ;; data-xr, read by the page's script for the headset: world scale, the world
      ;; translation's y and z in metres, eye height
      (:h3 :class "text-lg font-medium text-gray-900" :id "chess-3d-size"
           :data-xr (if (the table-top?) "0.0001 0.758 -0.65 1.2" "0.001 0.08 -3.4 1.6")
           (str (if (the table-top?) "Table-top chess, 1:10" "Park chess, life size")))
      (:p :class "text-sm text-gray-600"
          (str (if (the table-top?)
                   "Squares 6 cm, king 12.5 cm. In a WebXR headset (Meta Quest) press the headset button in the view: the board stands on a table 65 cm in front of you."
                   "Squares 60 cm, king 1.25 m. In a WebXR headset (Meta Quest) press the headset button in the view: you stand 1 m behind White's side and can walk around the board.")))))
   (view3d-card
    ;; the card's own frame, its heading a section so it follows the size menu
    (with-lhtml-string ()
      (:div :class "bg-white rounded-lg shadow-lg overflow-hidden mb-8"
        (:div :class "px-6 py-4 bg-gray-50 border-b border-gray-200"
          (str (the view3d-head-section div)))
        (:div :class "p-6 relative" :style "height: 520px;"
          (str (the viewport-area div))))))
   (name-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Your name (optional)" (the name-control))))))
   (join-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "or join a table by its name" (the table-control))))))
   (computer-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Computer strength" (the strength-control))))))
   (board-html
    (let* ((tbl (the shared))
           (pos (the-object tbl position-now))
           (pl (the-object pos placement))
           (me (the visitor-id))
           (mover? (the-object tbl (may-move? me)))
           (my-moves (when mover? (the-object pos legal-moves)))
           (note (cond (mover? "")
                       ((null (the (my-color))) "You are only watching.")
                       ((the-object tbl waiting-for-opponent?) "Waiting for an opponent.")
                       ((not (eq (the-object tbl game-status) :playing)) "The game is over.")
                       (t "It is not your turn.")))
           (black? (eq (the (my-color)) :black))
           (hot-king (when (the-object pos in-check?)
                       (cs-find-king pl (the-object pos side))))
           (ranks (if black? '(0 1 2 3 4 5 6 7) '(7 6 5 4 3 2 1 0)))
           (files (if black? '(7 6 5 4 3 2 1 0) '(0 1 2 3 4 5 6 7))))
      (the seen)
      (with-lhtml-string ()
        (:div :class "chess-moves" :style "display:none"
          (dolist (m my-moves)
            (htm (:button :type "button" :data-mv (format nil "~d-~d" (first m) (second m))
                          :onclick (the (gdl-ajax-call :function-key :play-move
                                                       :arguments (list (first m) (second m))))))))
        (:table :class "chess-board" :data-note note :data-side (if black? "black" "white")
                :data-scene (cs-scene-string (the board-3d placement))
                :data-ply (format nil "~d" (length (the-object tbl game moves)))
                :style "border-collapse:collapse;touch-action:none;user-select:none;-webkit-user-select:none;"
          (dolist (r ranks)
            (htm
             (:tr
              (:td :style "width:min(22px,2.5vw);font-size:min(14px,2.5vw);text-align:center;color:#666" (fmt "~d" (1+ r)))
              (dolist (f files)
                (let* ((i (+ (* r 8) f))
                       (p (svref pl i))
                       (dests (mapcan (lambda (m) (when (= (first m) i) (list (second m)))) my-moves))
                       (bg (cond ((eql i hot-king) "#ff7b7b")
                                 ((oddp (+ f r)) "#f0d9b5")
                                 (t "#b58863"))))
                  (htm
                   (:td :data-sq (format nil "~d" i) :data-bg bg
                        :data-p (if p "1" "")
                        :data-k (if p (string (cs-kind-char p)) "")
                        :data-c (cond ((null p) "") ((eq (cs-color p) :white) "w") (t "b"))
                        :data-dests (format nil "~{~d~^ ~}" dests)
                        :style (format nil "width:min(64px,11.5vw);height:min(64px,11.5vw);padding:0;text-align:center;vertical-align:middle;cursor:~a;background:~a;font-size:min(46px,8.2vw);line-height:min(56px,10vw);~a"
                                       (if dests "grab" "pointer") bg
                                       (cond ((null p) "color:rgba(20,85,30,.55);")
                                             ((eq (cs-color p) :white) "color:#fff;text-shadow:0 0 2px #000,0 0 3px #000,0 0 3px #000;")
                                             (t "color:#111;")))
                        (if p
                            (htm (:span :class "chess-g" (str (cs-glyph p))))
                            (str (string (code-char 160)))))))))))

          (:tr (:td)
               (dolist (f files)
                 (htm (:td :style "text-align:center;color:#666"
                           (str (string (code-char (+ 97 f))))))))))))
   (info-html
    (let* ((tbl (the shared))
           (pos (the-object tbl position-now))
           (st (the-object tbl game-status))
           (side (the-object pos side))
           (texts (the-object tbl game move-texts))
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
        (:p :class "text-xl font-bold text-gray-900 mb-2"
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
        (when (and (eq st :playing) (the-object pos in-check?))
          (htm (:p :style "color:#b91c1c;font-weight:bold" "Check!")))
        (:p (cond ((not (eq st :playing)) nil)
                  ((null (the (my-color))) (str "You are watching."))
                  ((the-object tbl waiting-for-opponent?)
                   (fmt "You play ~a." (if (eq (the (my-color)) :white) "White" "Black")))
                  ((the-object tbl (may-move? me)) (str "Your move."))
                  (t (fmt "Waiting for ~a to move." (if (eq side :white) "White" "Black")))))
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
            (:button :type "button" :style *cs-btn*
                     :onclick (the (gdl-ajax-call :function-key :new-game)) "New game")
            (:button :type "button" :style *cs-btn*
                     :onclick (the (gdl-ajax-call :function-key :undo-move)) "Undo")
            (when (the (my-color))
              (htm (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :leave-seat))
                            "Leave seat")))
            (let ((free (find-if (lambda (x) (null (the-object x holder))) (list-elements (the-object tbl seats)))))
              (when (and free (not (the (my-color))) me)
                (htm (:button :type "button" :style *cs-btn*
                              :onclick (the (gdl-ajax-call :function-key :take-free))
                              (fmt "Take the free seat (~a)"
                                   (if (eq (the-object free color) :white) "White" "Black"))))))
            (when (and (the (my-color))
                       (find-if (lambda (x) (and (eq (the-object x (seat-state)) :gone)
                                                 (not (equal (the-object x holder) me))))
                                (list-elements (the-object tbl seats))))
              (htm (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :claim-seat))
                            "Claim the empty seat"))))
        (:div :style "font-weight:bold;margin-top:12px" "Moves")
        (:div :style "max-height:320px;overflow:auto;min-width:200px"
          (:table
           (loop for tail on texts by #'cddr
                 for n from 1
                 do (htm (:tr (:td :style "color:#666;padding-right:10px" (fmt "~d." n))
                              (:td :style "padding-right:14px" (str (first tail)))
                              (:td (str (or (second tail) "")))))))))))
   (play-html
    (if (the shared)
        (let* ((tbl (the shared)) (me (the visitor-id)) (mine (the (my-color))))
          (the seen)
          (with-lhtml-string ()
            (when mine (htm (:span :class "chess-seated" :style "display:none")))
            (when (the-object tbl (may-move? me))
              (htm (:span :class "chess-myturn" :style "display:none")))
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
            (:div (str (the board-html)))
            (:p :id "chess-local-msg" :style "color:#b91c1c;min-height:1.2em")
            (:div :style "margin-top:12px" (str (the info-html)))))
        (with-lhtml-string ()
          (:p :style "color:#666" (the seen) "Start a new table, then send its link to a friend."))))
   )
  :functions
  ((my-color ()
     (let ((s (and (the shared) (the-object (the shared) (seat-of (the visitor-id))))))
       (and s (the-object s color))))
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
   (update-scene-side! ()
     (let ((b (eq (the (my-color)) :black)))
       (unless (eq b (the scene-black?)) (the (set-slot! :scene-black? b)))))
   (redraw-3d ()
     ;; the page's script asks for this only when it cannot match the 3D pieces to the 2D board
     (the (set-slot! :scene-placement
                     (if (the shared)
                         (copy-seq (the-object (the shared) position-now placement))
                         (cs-start-placement))))
     (the (update-scene-side!))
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
   (arrive ()
     (the (register-name!))
     ;; called by the page's script once the key and the table name are in their controls
     (let ((raw (string-trim " " (or (the table-control value) "")))
           (me (the visitor-id)))
       (when (and me (plusp (length raw)))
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
     ;; the opponent's link: arrive, then take the one free seat if there is exactly one
     (the arrive)
     (let ((tbl (the shared)) (me (the visitor-id)))
       (when (and tbl me)
         (let ((free (remove-if (lambda (x) (the-object x holder)) (list-elements (the-object tbl seats)))))
           (when (and (= 1 (length free))
                      (null (the-object tbl (computer-seat)))
                      (null (the-object tbl (seat-of me))))
             (the-object tbl (take! me (the-object (first free) color)))
             (the (sync!)))))
       nil))
   (new-table ()
     (the (register-name!))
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
     (when (and (the shared) (the visitor-id))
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
       (when (and (the shared) (not (equal name (the my-table-name))))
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
               (t (the-object tbl (leave! (the visitor-id)))
                  (the (set-slot! :notice ""))))
         (the (sync!)))
       nil))
   (sit-white () (the (join-table :white)))
   (play-computer (color)
     (the (register-name!))
     (let ((name (cs-clean-name (the table-control value)))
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
         (the (sync!)))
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
   (watch () (the (join-table nil)))
   (leave-seat ()
     (when (the shared)
       (the-object (the shared) (leave! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (poll ()
     ;; heartbeat: count it, get back onto the watcher lists, refresh both copies
     (the (set-slot! :beat (1+ (the beat))))
     (when (the shared) (the-object (the shared) (watch! self)))
     (cs-exp-watch! self)
     (the (sync-exp!))
     (when (the shared) (the (sync!)))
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
       (when (and (the shared) from to (<= 0 from 63) (<= 0 to 63))
         (the (sync!))
         (let ((r (the-object (the shared) (play! (the visitor-id) from to))))
           (the (set-slot! :notice (if (eq r :ok) "" "Move refused.")))
           (the (set-slot! :selected nil)))
         (the (sync!))))
     nil)
   (new-game ()
     (when (the shared) (the-object (the shared) (new-game!)) (the (set-slot! :selected nil)) (the (sync!)))
     nil)
   (undo-move ()
     (when (the shared) (the-object (the shared) (undo!)) (the (set-slot! :selected nil)) (the (sync!)))
     nil))
  :objects
  ((key-control :type 'text-form-control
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
   (show-3d-control :type 'checkbox-form-control :default nil :ajax-submit-on-change? t)
   (xr-size-control :type 'menu-form-control
                    :default "park" :domain :string :size 1 :ajax-submit-on-change? t
                    :choice-plist '("park" "Park, life size" "table" "Table-top, 1:10"))
   (view3d-head-section :type 'base-html-div :inner-html (the view3d-head-html))
   (board-3d :type 'model
             ;; Black's edge is the near one: half a turn about the vertical.
             ;; scene-black? changes only when this page's colour does, never on a move.
             :orientation (if (the scene-black?)
                              (alignment :rear (make-vector 0 -1 0) :top (make-vector 0 0 1))
                              (alignment :rear (make-vector 0 1 0) :top (make-vector 0 0 1)))
             ;; a move sends no 3D pane: the page's script moves the pieces; redraw-3d
             ;; sets scene-placement only when the script cannot match the 2D board
             :placement (or (the scene-placement) (cs-start-placement)))
   (view3d-section :type 'base-html-div :inner-html (the view3d-html))
   (beat-section :type 'base-html-div :inner-html (the beat-html))))
