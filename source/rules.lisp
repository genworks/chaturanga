;;; rules.lisp -- the board's squares and moves, the pieces as objects, and the rules of movement: attacks, pins, checks.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)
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
;;; A move is (from to kind), kind one of :normal :promo-q :promo-r :promo-b :promo-n :ep :castle-k :castle-q.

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
      (setf (svref v to)
            (case kind
              ((:promo :promo-q) (if w :wq :bq))
              (:promo-r (if w :wr :br))
              (:promo-b (if w :wb :bb))
              (:promo-n (if w :wn :bn))
              (t p)))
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

(defun cs-next-halfmove (placement move halfmove-clock)
  (let ((p (svref placement (first move)))
        (cap (or (svref placement (second move)) (eq (third move) :ep))))
    (if (or cap (member p '(:wp :bp)))
        0
        (1+ halfmove-clock))))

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

(defun cs-move-text (m)
  (format nil "~a-~a~a" (cs-sq-name (first m)) (cs-sq-name (second m))
          (case (third m)
            ((:promo :promo-q) "=Q")
            (:promo-r "=R")
            (:promo-b "=B")
            (:promo-n "=N")
            (t ""))))
;;; ---------------- helpers for legality ----------------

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
        (if (= r1 promo-rank)
            (dolist (pk '(:promo-q :promo-r :promo-b :promo-n))
              (push (list from one pk) out))
            (push (list from one :normal) out))
        (let ((two (+ (* (+ r1 (the dir)) 8) (the pfile))))
          (when (and (= (the prank) start-rank) (null (svref pl two)))
            (push (list from two :normal) out))))
      (dolist (dst (the attack-squares))
        (let ((tp (svref pl dst)))
          (cond ((and tp (eq (cs-color tp) (the foe)))
                 (if (= r1 promo-rank)
                     (dolist (pk '(:promo-q :promo-r :promo-b :promo-n))
                       (push (list from dst pk) out))
                     (push (list from dst :normal) out)))
                ((and (null tp) ep (= dst ep))
                 (push (list from dst :ep) out)))))
      (nreverse out)))))
