;;; engine.lisp -- the computer player: the evaluation, move ordering, and the flat-array search.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)


;;; ---------------- shared piece values and evaluation ----------------

(defvar *cs-nodes* 0)
(defvar *cs-deadline* nil)
(defparameter *cs-mate* 100000)

(defun cs-piece-value (c)
  (case c (#\P 100) (#\N 320) (#\B 330) (#\R 500) (#\Q 900) (t 0)))

(defun cs-tactical-move-p (pl m)
  (or (svref pl (second m))
      (member (third m) '(:ep :promo :promo-q :promo-r :promo-b :promo-n))))

(defun cs-move-order (pl m)
  (let* ((victim (if (eq (third m) :ep) :wp (svref pl (second m))))
         (att (svref pl (first m))))
    (+ (if victim (+ 10000 (* 10 (cs-piece-value (cs-kind-char victim)))
                     (- (floor (cs-piece-value (cs-kind-char att)) 100)))
           0)
       (case (third m)
         ((:promo :promo-q) 9000)
         (:promo-r 5000)
         ((:promo-b :promo-n) 3500)
         (t 0)))))

;;; ---------------- flat-array board, PSTs, Zobrist TT ----------------

;;; Piece codes: 0 empty; White 1=P 2=N 3=B 4=R 5=Q 6=K; Black -1..-6.
;;; Move encoding (fixnum): bits 0..5 from, bits 6..11 to, bits 12..15 flag:
;;;   0 normal, 1 ep, 2 castle-k, 3 castle-q, 4 promo-q, 5 promo-r, 6 promo-b, 7 promo-n.

(defparameter *fb-piece-vals*
  (make-array 7 :element-type 'fixnum :initial-contents '(0 100 320 330 500 900 20000)))

(defun fb-make-pst (rows)
  "Convert rank-8-to-rank-1 list of 64 integers into a1=0..h8=63 fixnum vector for White."
  (let ((v (make-array 64 :element-type 'fixnum :initial-element 0)))
    (dotimes (r 8 v)
      (dotimes (f 8)
        (setf (aref v (+ (* (- 7 r) 8) f))
              (nth (+ (* r 8) f) rows))))))

(defparameter *fb-pst-pawn*
  (fb-make-pst
   '( 0   0   0   0   0   0   0   0
     50  50  50  50  50  50  50  50
     10  10  20  30  30  20  10  10
      5   5  10  27  27  10   5   5
      0   0   0  24  24   0   0   0
      5  -5 -10   0   0 -10  -5   5
      5  10  10 -20 -20  10  10   5
      0   0   0   0   0   0   0   0)))

(defparameter *fb-pst-knight*
  (fb-make-pst
   '(-50 -40 -30 -30 -30 -30 -40 -50
     -40 -20   0   5   5   0 -20 -40
     -30   5  12  16  16  12   5 -30
     -30   0  16  22  22  16   0 -30
     -30   5  16  22  22  16   5 -30
     -30   0  12  16  16  12   0 -30
     -40 -20   0   0   0   0 -20 -40
     -50 -40 -30 -30 -30 -30 -40 -50)))

(defparameter *fb-pst-bishop*
  (fb-make-pst
   '(-20 -10 -10 -10 -10 -10 -10 -20
     -10   0   0   0   0   0   0 -10
     -10   0   6  10  10   6   0 -10
     -10   5   6  12  12   6   5 -10
     -10   0  10  12  12  10   0 -10
     -10  10  10  10  10  10  10 -10
     -10   5   0   0   0   0   5 -10
     -20 -10 -10 -10 -10 -10 -10 -20)))

(defparameter *fb-pst-rook*
  (fb-make-pst
   '( 0   0   0   5   5   0   0   0
      5  12  12  12  12  12  12   5
     -5   0   0   0   0   0   0  -5
     -5   0   0   0   0   0   0  -5
     -5   0   0   0   0   0   0  -5
     -5   0   0   0   0   0   0  -5
     -5   0   0   0   0   0   0  -5
      0   0   0   6   6   0   0   0)))

(defparameter *fb-pst-queen*
  (fb-make-pst
   '(-20 -10 -10  -5  -5 -10 -10 -20
     -10   0   0   0   0   0   0 -10
     -10   0   5   5   5   5   0 -10
      -5   0   5   6   6   5   0  -5
       0   0   5   6   6   5   0  -5
     -10   5   5   5   5   5   0 -10
     -10   0   5   0   0   0   0 -10
     -20 -10 -10  -5  -5 -10 -10 -20)))

(defparameter *fb-pst-king-mg*
  (fb-make-pst
   '(-30 -40 -40 -50 -50 -40 -40 -30
     -30 -40 -40 -50 -50 -40 -40 -30
     -30 -40 -40 -50 -50 -40 -40 -30
     -30 -40 -40 -50 -50 -40 -40 -30
     -20 -30 -30 -40 -40 -30 -30 -20
     -10 -20 -20 -20 -20 -20 -20 -10
      20  20   0   0   0   0  20  20
      20  30  10   0   0  10  30  20)))

(defparameter *fb-pst-king-eg*
  (fb-make-pst
   '(-50 -35 -25 -20 -20 -25 -35 -50
     -30 -15   0   5   5   0 -15 -30
     -30  -5  15  25  25  15  -5 -30
     -30  -5  25  35  35  25  -5 -30
     -30  -5  25  35  35  25  -5 -30
     -30  -5  15  25  25  15  -5 -30
     -30 -20  -5   0   0  -5 -20 -30
     -50 -35 -25 -20 -20 -25 -35 -50)))

(defparameter *fb-psts*
  (vector nil *fb-pst-pawn* *fb-pst-knight* *fb-pst-bishop*
          *fb-pst-rook* *fb-pst-queen* *fb-pst-king-mg*))

(defparameter *fb-castle-mask*
  (let ((v (make-array 64 :element-type 'fixnum :initial-element 15)))
    (setf (aref v 0) (logand 15 (lognot 2))
          (aref v 4) (logand 15 (lognot 3))
          (aref v 7) (logand 15 (lognot 1))
          (aref v 56) (logand 15 (lognot 8))
          (aref v 60) (logand 15 (lognot 12))
          (aref v 63) (logand 15 (lognot 4)))
    v))

;;; Precomputed knight and king jump tables: index sq -> (simple-array fixnum (*))
(defparameter *fb-knight-attacks*
  (let ((tbl (make-array 64)))
    (dotimes (sq 64 tbl)
      (let ((f (logand sq 7)) (r (ash sq -3)) (acc nil))
        (dolist (o '((1 2) (2 1) (2 -1) (1 -2) (-1 -2) (-2 -1) (-2 1) (-1 2)))
          (let ((ff (+ f (first o))) (rr (+ r (second o))))
            (when (and (<= 0 ff 7) (<= 0 rr 7))
              (push (+ (ash rr 3) ff) acc))))
        (setf (svref tbl sq)
              (make-array (length acc) :element-type 'fixnum :initial-contents (nreverse acc)))))))

(defparameter *fb-king-attacks*
  (let ((tbl (make-array 64)))
    (dotimes (sq 64 tbl)
      (let ((f (logand sq 7)) (r (ash sq -3)) (acc nil))
        (dolist (o '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))
          (let ((ff (+ f (first o))) (rr (+ r (second o))))
            (when (and (<= 0 ff 7) (<= 0 rr 7))
              (push (+ (ash rr 3) ff) acc))))
        (setf (svref tbl sq)
              (make-array (length acc) :element-type 'fixnum :initial-contents (nreverse acc)))))))

;;; Deterministic Zobrist keys (52-bit positive fixnums, portable on 64-bit CL).
(defparameter *fb-zb-mask* (1- (ash 1 52)))

(defun fb-make-zobrist ()
  (let ((seed 88172645463325252)
        (pieces (make-array (* 13 64) :element-type 'fixnum :initial-element 0))
        (cast (make-array 16 :element-type 'fixnum :initial-element 0))
        (ep (make-array 65 :element-type 'fixnum :initial-element 0)))
    (flet ((nxt ()
             (setf seed (logand #xffffffffffffffff (logxor seed (ash seed 13))))
             (setf seed (logand #xffffffffffffffff (logxor seed (ash seed -7))))
             (setf seed (logand #xffffffffffffffff (logxor seed (ash seed 17))))
             (logand seed *fb-zb-mask*)))
      (dotimes (i (* 13 64)) (setf (aref pieces i) (nxt)))
      (dotimes (i 16) (setf (aref cast i) (nxt)))
      (dotimes (i 65) (setf (aref ep i) (nxt)))
      (list pieces cast ep (nxt)))))

(defparameter *fb-zb* (fb-make-zobrist))
(defparameter *fb-zb-pieces* (first *fb-zb*))
(defparameter *fb-zb-cast* (second *fb-zb*))
(defparameter *fb-zb-ep* (third *fb-zb*))
(defparameter *fb-zb-side* (fourth *fb-zb*))

(defparameter *fb-tt-size* 16384)
(defparameter *fb-tt-mask* 16383)

(defstruct (fb-state (:conc-name fb-))
  (board (make-array 64 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (64)))
  (side 1 :type fixnum)
  (castling 0 :type fixnum)
  (ep -1 :type fixnum)
  (wk 4 :type fixnum)
  (bk 60 :type fixnum)
  (hash 0 :type fixnum)
  (nodes 0 :type fixnum)
  (deadline nil)
  (timed-out nil)
  (moves (make-array 16384 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (16384)))
  (scores (make-array 16384 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (16384)))
  (u-cap (make-array 64 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (64)))
  (u-cast (make-array 64 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (64)))
  (u-ep (make-array 64 :element-type 'fixnum :initial-element -1) :type (simple-array fixnum (64)))
  (u-hash (make-array 64 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (64)))
  (tt-key (make-array 16384 :element-type 'fixnum :initial-element -1) :type (simple-array fixnum (16384)))
  (tt-depth (make-array 16384 :element-type 'fixnum :initial-element -1) :type (simple-array fixnum (16384)))
  (tt-flag (make-array 16384 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (16384)))
  (tt-score (make-array 16384 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (16384)))
  (tt-move (make-array 16384 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (16384))))

(declaim (inline fb-pack-move fb-mv-from fb-mv-to fb-mv-flag fb-zb-piece))

(defun fb-pack-move (from to flag)
  (declare (type fixnum from to flag))
  (cl:the fixnum (logior from (cl:the fixnum (ash to 6)) (cl:the fixnum (ash flag 12)))))

(defun fb-mv-from (mv)
  (declare (type fixnum mv))
  (cl:the fixnum (logand mv 63)))

(defun fb-mv-to (mv)
  (declare (type fixnum mv))
  (cl:the fixnum (logand (cl:the fixnum (ash mv -6)) 63)))

(defun fb-mv-flag (mv)
  (declare (type fixnum mv))
  (cl:the fixnum (ash mv -12)))

(defun fb-zb-piece (p sq)
  (declare (type fixnum p sq))
  (aref (cl:the (simple-array fixnum (*)) *fb-zb-pieces*)
        (cl:the fixnum (+ (cl:the fixnum (ash (cl:the fixnum (+ p 6)) 6)) sq))))

(defun fb-piece-code (p)
  (if (null p)
      0
      (let ((k (ecase (cs-kind-char p) (#\P 1) (#\N 2) (#\B 3) (#\R 4) (#\Q 5) (#\K 6))))
        (if (eq (cs-color p) :white) k (- k)))))

(defun fb-move-to-list (mv)
  (list (fb-mv-from mv)
        (fb-mv-to mv)
        (ecase (fb-mv-flag mv)
          (0 :normal) (1 :ep) (2 :castle-k) (3 :castle-q)
          (4 :promo-q) (5 :promo-r) (6 :promo-b) (7 :promo-n))))

(defun fb-init-state (pl side castling ep)
  (let* ((st (make-fb-state))
         (b (fb-board st))
         (h 0)
         (cm 0))
    (declare (type fixnum h cm))
    (dotimes (i 64)
      (let ((c (fb-piece-code (svref pl i))))
        (setf (aref b i) c)
        (when (= c 6) (setf (fb-wk st) i))
        (when (= c -6) (setf (fb-bk st) i))
        (unless (zerop c)
          (setf h (logxor h (fb-zb-piece c i))))))
    (when (member :wk castling) (setf cm (logior cm 1)))
    (when (member :wq castling) (setf cm (logior cm 2)))
    (when (member :bk castling) (setf cm (logior cm 4)))
    (when (member :bq castling) (setf cm (logior cm 8)))
    (setf (fb-side st) (if (eq side :white) 1 -1)
          (fb-castling st) cm
          (fb-ep st) (or ep -1))
    (setf h (logxor h (aref (cl:the (simple-array fixnum (*)) *fb-zb-cast*) cm)))
    (when ep (setf h (logxor h (aref (cl:the (simple-array fixnum (*)) *fb-zb-ep*) ep))))
    (when (eq side :black) (setf h (logxor h (cl:the fixnum *fb-zb-side*))))
    (setf (fb-hash st) h)
    st))

(defun fb-attacked-p (b sq by)
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array fixnum (64)) b)
           (type fixnum sq by))
  (let ((f (logand sq 7))
        (r (ash sq -3)))
    (declare (type fixnum f r))
    ;; Pawn attacks
    (let ((pr (if (= by 1) (1- r) (1+ r)))
          (pawn by))
      (declare (type fixnum pr pawn))
      (when (and (>= pr 0) (<= pr 7))
        (when (and (> f 0) (= (aref b (+ (ash pr 3) (1- f))) pawn))
          (return-from fb-attacked-p t))
        (when (and (< f 7) (= (aref b (+ (ash pr 3) (1+ f))) pawn))
          (return-from fb-attacked-p t))))
    ;; Knight attacks
    (let ((kn (cl:the fixnum (* by 2)))
          (ka (cl:the (simple-array fixnum (*)) (svref (cl:the simple-vector *fb-knight-attacks*) sq))))
      (declare (type fixnum kn))
      (dotimes (i (length ka))
        (when (= (aref b (aref ka i)) kn)
          (return-from fb-attacked-p t))))
    ;; King attacks
    (let ((kg (cl:the fixnum (* by 6)))
          (ka (cl:the (simple-array fixnum (*)) (svref (cl:the simple-vector *fb-king-attacks*) sq))))
      (declare (type fixnum kg))
      (dotimes (i (length ka))
        (when (= (aref b (aref ka i)) kg)
          (return-from fb-attacked-p t))))
    ;; Orthogonal sliders (Rook / Queen)
    (let ((rk (cl:the fixnum (* by 4)))
          (qn (cl:the fixnum (* by 5))))
      (declare (type fixnum rk qn))
      ;; +f
      (loop for ff of-type fixnum from (1+ f) to 7
            do (let ((p (aref b (+ (ash r 3) ff))))
                 (unless (zerop p)
                   (when (or (= p rk) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; -f
      (loop for ff of-type fixnum from (1- f) downto 0
            do (let ((p (aref b (+ (ash r 3) ff))))
                 (unless (zerop p)
                   (when (or (= p rk) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; +r
      (loop for rr of-type fixnum from (1+ r) to 7
            do (let ((p (aref b (+ (ash rr 3) f))))
                 (unless (zerop p)
                   (when (or (= p rk) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; -r
      (loop for rr of-type fixnum from (1- r) downto 0
            do (let ((p (aref b (+ (ash rr 3) f))))
                 (unless (zerop p)
                   (when (or (= p rk) (= p qn)) (return-from fb-attacked-p t))
                   (return)))))
    ;; Diagonal sliders (Bishop / Queen)
    (let ((bs (cl:the fixnum (* by 3)))
          (qn (cl:the fixnum (* by 5))))
      (declare (type fixnum bs qn))
      ;; +f +r
      (loop for ff of-type fixnum from (1+ f) to 7
            for rr of-type fixnum from (1+ r) to 7
            do (let ((p (aref b (+ (ash rr 3) ff))))
                 (unless (zerop p)
                   (when (or (= p bs) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; +f -r
      (loop for ff of-type fixnum from (1+ f) to 7
            for rr of-type fixnum from (1- r) downto 0
            do (let ((p (aref b (+ (ash rr 3) ff))))
                 (unless (zerop p)
                   (when (or (= p bs) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; -f +r
      (loop for ff of-type fixnum from (1- f) downto 0
            for rr of-type fixnum from (1+ r) to 7
            do (let ((p (aref b (+ (ash rr 3) ff))))
                 (unless (zerop p)
                   (when (or (= p bs) (= p qn)) (return-from fb-attacked-p t))
                   (return))))
      ;; -f -r
      (loop for ff of-type fixnum from (1- f) downto 0
            for rr of-type fixnum from (1- r) downto 0
            do (let ((p (aref b (+ (ash rr 3) ff))))
                 (unless (zerop p)
                   (when (or (= p bs) (= p qn)) (return-from fb-attacked-p t))
                   (return)))))
    nil))

(defun fb-score-move (b mv tt-move)
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array fixnum (64)) b)
           (type fixnum mv tt-move))
  (if (= mv tt-move)
      1000000
      (let* ((from (fb-mv-from mv))
             (to (fb-mv-to mv))
             (flag (fb-mv-flag mv))
             (vic (if (= flag 1) 1 (abs (aref b to))))
             (att (abs (aref b from)))
             (pv (cl:the (simple-array fixnum (7)) *fb-piece-vals*))
             (s 0))
        (declare (type fixnum from to flag vic att s))
        (when (> vic 0)
          (incf s (cl:the fixnum (+ 100000
                                 (cl:the fixnum (* 10 (aref pv vic)))
                                 (cl:the fixnum (- 10 att))))))
        (cond ((= flag 4) (incf s 90000))
              ((= flag 5) (incf s 50000))
              ((>= flag 6) (incf s 40000)))
        s)))

(defun fb-gen-moves (st base captures-only tt-move)
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st)
           (type fixnum base tt-move))
  (let ((b (fb-board st))
        (side (fb-side st))
        (ep (fb-ep st))
        (cast (fb-castling st))
        (mvs (fb-moves st))
        (scs (fb-scores st))
        (idx base))
    (declare (type (simple-array fixnum (64)) b)
             (type (simple-array fixnum (16384)) mvs scs)
             (type fixnum side ep cast idx))
    (flet ((emit (from to flag)
             (declare (type fixnum from to flag))
             (let ((mv (fb-pack-move from to flag)))
               (setf (aref mvs idx) mv
                     (aref scs idx) (fb-score-move b mv tt-move))
               (incf idx))))
      (dotimes (sq 64)
        (let ((p (aref b sq)))
          (declare (type fixnum p))
          (when (if (= side 1) (> p 0) (< p 0))
            (let ((pt (abs p))
                  (f (logand sq 7))
                  (r (ash sq -3)))
              (declare (type fixnum pt f r))
              (cond
                ;; Pawn
                ((= pt 1)
                 (let ((dir (if (= side 1) 8 -8))
                       (start-r (if (= side 1) 1 6))
                       (promo-r (if (= side 1) 6 1)))
                   (declare (type fixnum dir start-r promo-r))
                   (let ((one (+ sq dir)))
                     (declare (type fixnum one))
                     (when (zerop (aref b one))
                       (cond ((= r promo-r)
                              (emit sq one 4) (emit sq one 5) (emit sq one 6) (emit sq one 7))
                             ((not captures-only)
                              (emit sq one 0)
                              (when (= r start-r)
                                (let ((two (+ one dir)))
                                  (when (zerop (aref b two))
                                    (emit sq two 0))))))))
                   ;; Captures
                   (when (> f 0)
                     (let* ((dst (+ sq dir -1))
                            (tp (aref b dst)))
                       (declare (type fixnum dst tp))
                       (cond ((if (= side 1) (< tp 0) (> tp 0))
                              (if (= r promo-r)
                                  (progn (emit sq dst 4) (emit sq dst 5) (emit sq dst 6) (emit sq dst 7))
                                  (emit sq dst 0)))
                             ((= dst ep)
                              (emit sq dst 1)))))
                   (when (< f 7)
                     (let* ((dst (+ sq dir 1))
                            (tp (aref b dst)))
                       (declare (type fixnum dst tp))
                       (cond ((if (= side 1) (< tp 0) (> tp 0))
                              (if (= r promo-r)
                                  (progn (emit sq dst 4) (emit sq dst 5) (emit sq dst 6) (emit sq dst 7))
                                  (emit sq dst 0)))
                             ((= dst ep)
                              (emit sq dst 1)))))))
                ;; Knight
                ((= pt 2)
                 (let ((ka (cl:the (simple-array fixnum (*)) (svref (cl:the simple-vector *fb-knight-attacks*) sq))))
                   (dotimes (i (length ka))
                     (let* ((dst (aref ka i))
                            (tp (aref b dst)))
                       (declare (type fixnum dst tp))
                       (when (if captures-only
                                 (if (= side 1) (< tp 0) (> tp 0))
                                 (if (= side 1) (<= tp 0) (>= tp 0)))
                         (emit sq dst 0))))))
                ;; King
                ((= pt 6)
                 (let ((ka (cl:the (simple-array fixnum (*)) (svref (cl:the simple-vector *fb-king-attacks*) sq))))
                   (dotimes (i (length ka))
                     (let* ((dst (aref ka i))
                            (tp (aref b dst)))
                       (declare (type fixnum dst tp))
                       (when (if captures-only
                                 (if (= side 1) (< tp 0) (> tp 0))
                                 (if (= side 1) (<= tp 0) (>= tp 0)))
                         (emit sq dst 0)))))
                 (when (and (not captures-only)
                            (not (fb-attacked-p b sq (- side))))
                   (if (= side 1)
                       (when (= sq 4)
                         (when (and (not (zerop (logand cast 1)))
                                    (= (aref b 7) 4) (zerop (aref b 5)) (zerop (aref b 6))
                                    (not (fb-attacked-p b 5 -1)) (not (fb-attacked-p b 6 -1)))
                           (emit 4 6 2))
                         (when (and (not (zerop (logand cast 2)))
                                    (= (aref b 0) 4) (zerop (aref b 1)) (zerop (aref b 2)) (zerop (aref b 3))
                                    (not (fb-attacked-p b 3 -1)) (not (fb-attacked-p b 2 -1)))
                           (emit 4 2 3)))
                       (when (= sq 60)
                         (when (and (not (zerop (logand cast 4)))
                                    (= (aref b 63) -4) (zerop (aref b 61)) (zerop (aref b 62))
                                    (not (fb-attacked-p b 61 1)) (not (fb-attacked-p b 62 1)))
                           (emit 60 62 2))
                         (when (and (not (zerop (logand cast 8)))
                                    (= (aref b 56) -4) (zerop (aref b 57)) (zerop (aref b 58)) (zerop (aref b 59))
                                    (not (fb-attacked-p b 59 1)) (not (fb-attacked-p b 58 1)))
                           (emit 60 58 3))))))
                ;; Sliders (Bishop=3, Rook=4, Queen=5)
                (t
                 (when (or (= pt 4) (= pt 5))
                   ;; +f
                   (loop for ff of-type fixnum from (1+ f) to 7
                         do (let* ((dst (+ (ash r 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; -f
                   (loop for ff of-type fixnum from (1- f) downto 0
                         do (let* ((dst (+ (ash r 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; +r
                   (loop for rr of-type fixnum from (1+ r) to 7
                         do (let* ((dst (+ (ash rr 3) f)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; -r
                   (loop for rr of-type fixnum from (1- r) downto 0
                         do (let* ((dst (+ (ash rr 3) f)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return))))))
                 (when (or (= pt 3) (= pt 5))
                   ;; +f +r
                   (loop for ff of-type fixnum from (1+ f) to 7
                         for rr of-type fixnum from (1+ r) to 7
                         do (let* ((dst (+ (ash rr 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; +f -r
                   (loop for ff of-type fixnum from (1+ f) to 7
                         for rr of-type fixnum from (1- r) downto 0
                         do (let* ((dst (+ (ash rr 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; -f +r
                   (loop for ff of-type fixnum from (1- f) downto 0
                         for rr of-type fixnum from (1+ r) to 7
                         do (let* ((dst (+ (ash rr 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))
                   ;; -f -r
                   (loop for ff of-type fixnum from (1- f) downto 0
                         for rr of-type fixnum from (1- r) downto 0
                         do (let* ((dst (+ (ash rr 3) ff)) (tp (aref b dst)))
                              (declare (type fixnum dst tp))
                              (cond ((zerop tp) (unless captures-only (emit sq dst 0)))
                                    (t (when (if (= side 1) (< tp 0) (> tp 0)) (emit sq dst 0))
                                       (return)))))))))))))
    idx))

(defun fb-make-move (st mv ply)
  "Apply MV at PLY; return T if legal (own king not in check), else unmake and return NIL."
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st)
           (type fixnum mv ply))
  (let* ((b (fb-board st))
         (side (fb-side st))
         (from (fb-mv-from mv))
         (to (fb-mv-to mv))
         (flag (fb-mv-flag mv))
         (p (aref b from))
         (cap (aref b to))
         (old-cast (fb-castling st))
         (old-ep (fb-ep st))
         (h (fb-hash st))
         (zcast (cl:the (simple-array fixnum (*)) *fb-zb-cast*))
         (zep (cl:the (simple-array fixnum (*)) *fb-zb-ep*))
         (cmask (cl:the (simple-array fixnum (64)) *fb-castle-mask*)))
    (declare (type (simple-array fixnum (64)) b)
             (type fixnum side from to flag p cap old-cast old-ep h))
    ;; Save undo state
    (setf (aref (fb-u-cap st) ply) cap
          (aref (fb-u-cast st) ply) old-cast
          (aref (fb-u-ep st) ply) old-ep
          (aref (fb-u-hash st) ply) h)
    ;; Remove old ep/castling from hash
    (when (>= old-ep 0) (setf h (logxor h (aref zep old-ep))))
    (setf h (logxor h (aref zcast old-cast)))
    ;; Move piece
    (setf h (logxor h (fb-zb-piece p from)))
    (setf (aref b from) 0)
    (unless (zerop cap)
      (setf h (logxor h (fb-zb-piece cap to))))
    (let ((placed (cond ((= flag 4) (cl:the fixnum (* side 5)))
                        ((= flag 5) (cl:the fixnum (* side 4)))
                        ((= flag 6) (cl:the fixnum (* side 3)))
                        ((= flag 7) (cl:the fixnum (* side 2)))
                        (t p))))
      (declare (type fixnum placed))
      (setf (aref b to) placed)
      (setf h (logxor h (fb-zb-piece placed to))))
    ;; Special moves
    (cond ((= flag 1) ; en passant
           (let ((csq (cl:the fixnum (+ (logand from 56) (logand to 7)))))
             (declare (type fixnum csq))
             (setf h (logxor h (fb-zb-piece (aref b csq) csq)))
             (setf (aref b csq) 0)))
          ((= flag 2) ; castle kingside
           (let* ((rf (+ from 3)) (rt (+ from 1)) (rk (aref b rf)))
             (declare (type fixnum rf rt rk))
             (setf h (logxor h (fb-zb-piece rk rf) (fb-zb-piece rk rt)))
             (setf (aref b rf) 0 (aref b rt) rk)))
          ((= flag 3) ; castle queenside
           (let* ((rf (- from 4)) (rt (- from 1)) (rk (aref b rf)))
             (declare (type fixnum rf rt rk))
             (setf h (logxor h (fb-zb-piece rk rf) (fb-zb-piece rk rt)))
             (setf (aref b rf) 0 (aref b rt) rk))))
    ;; Update king square
    (when (= p 6) (setf (fb-wk st) to))
    (when (= p -6) (setf (fb-bk st) to))
    ;; Update castling and ep
    (let ((ncast (logand old-cast (aref cmask from) (aref cmask to)))
          (nep (if (and (= (abs p) 1) (= (abs (- to from)) 16))
                   (ash (+ from to) -1)
                   -1)))
      (declare (type fixnum ncast nep))
      (setf (fb-castling st) ncast
            (fb-ep st) nep)
      (setf h (logxor h (aref zcast ncast)))
      (when (>= nep 0) (setf h (logxor h (aref zep nep)))))
    (setf h (logxor h (cl:the fixnum *fb-zb-side*)))
    (setf (fb-hash st) h
          (fb-side st) (- side))
    ;; Legality check: did mover leave own king in check?
    (let ((ksq (if (= side 1) (fb-wk st) (fb-bk st))))
      (declare (type fixnum ksq))
      (if (fb-attacked-p b ksq (- side))
          (progn (fb-unmake-move st mv ply) nil)
          t))))

(defun fb-unmake-move (st mv ply)
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st)
           (type fixnum mv ply))
  (let* ((b (fb-board st))
         (side (- (fb-side st)))
         (from (fb-mv-from mv))
         (to (fb-mv-to mv))
         (flag (fb-mv-flag mv))
         (moved (aref b to))
         (cap (aref (fb-u-cap st) ply)))
    (declare (type (simple-array fixnum (64)) b)
             (type fixnum side from to flag moved cap))
    (setf (fb-side st) side
          (fb-castling st) (aref (fb-u-cast st) ply)
          (fb-ep st) (aref (fb-u-ep st) ply)
          (fb-hash st) (aref (fb-u-hash st) ply))
    (let ((orig (if (>= flag 4) side moved)))
      (declare (type fixnum orig))
      (setf (aref b from) orig
            (aref b to) cap)
      (when (= orig 6) (setf (fb-wk st) from))
      (when (= orig -6) (setf (fb-bk st) from)))
    (cond ((= flag 1)
           (let ((csq (cl:the fixnum (+ (logand from 56) (logand to 7)))))
             (setf (aref b csq) (- side))))
          ((= flag 2)
           (setf (aref b (+ from 3)) (aref b (+ from 1))
                 (aref b (+ from 1)) 0))
          ((= flag 3)
           (setf (aref b (- from 4)) (aref b (- from 1))
                 (aref b (- from 1)) 0)))))

(defun fb-eval (st)
  "Static evaluation from ST's side-to-move perspective (tapered king PST + bishop pair)."
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st))
  (let ((b (fb-board st))
        (pv (cl:the (simple-array fixnum (7)) *fb-piece-vals*))
        (psts (cl:the simple-vector *fb-psts*))
        (k-mg (cl:the (simple-array fixnum (64)) *fb-pst-king-mg*))
        (k-eg (cl:the (simple-array fixnum (64)) *fb-pst-king-eg*))
        (score 0)
        (non-pawn 0)
        (wb 0) (bb 0)
        (wk (fb-wk st)) (bk (fb-bk st)))
    (declare (type (simple-array fixnum (64)) b k-mg k-eg)
             (type fixnum score non-pawn wb bb wk bk))
    (dotimes (sq 64)
      (let ((p (aref b sq)))
        (declare (type fixnum p))
        (unless (zerop p)
          (let ((pt (abs p)))
            (declare (type fixnum pt))
            (unless (= pt 6)
              (let* ((val (aref pv pt))
                     (pst (cl:the (simple-array fixnum (64)) (svref psts pt)))
                     (psq (if (> p 0) sq (logxor sq 56)))
                     (tot (+ val (aref pst psq))))
                (declare (type fixnum val psq tot))
                (when (> pt 1) (incf non-pawn val))
                (when (= p 3) (incf wb))
                (when (= p -3) (incf bb))
                (if (> p 0) (incf score tot) (decf score tot))))))))
    ;; Bishop pair
    (when (>= wb 2) (incf score 25))
    (when (>= bb 2) (decf score 25))
    ;; Tapered king placement: endgame when non-pawn material <= 2600
    (let ((eg? (<= non-pawn 2600)))
      (if eg?
          (incf score (- (aref k-eg wk) (aref k-eg (logxor bk 56))))
          (incf score (- (aref k-mg wk) (aref k-mg (logxor bk 56))))))
    (if (= (fb-side st) 1) score (- score))))

(defun cs-evaluate (pl side)
  (fb-eval (fb-init-state pl side nil nil)))

(defun fb-pick-move (mvs scs i end)
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array fixnum (16384)) mvs scs)
           (type fixnum i end))
  (let ((best-i i)
        (best-s (aref scs i)))
    (declare (type fixnum best-i best-s))
    (loop for j of-type fixnum from (1+ i) below end
          do (let ((s (aref scs j)))
               (declare (type fixnum s))
               (when (> s best-s)
                 (setf best-s s best-i j))))
    (when (/= best-i i)
      (rotatef (aref mvs i) (aref mvs best-i))
      (rotatef (aref scs i) (aref scs best-i)))
    (aref mvs i)))

(defun fb-check-time (st)
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st))
  (when (and (fb-deadline st)
             (zerop (logand (fb-nodes st) 2047))
             (> (get-internal-real-time) (cl:the integer (fb-deadline st))))
    (setf (fb-timed-out st) t)
    (throw :cs-timeout nil)))

(defun fb-quiesce (st ply alpha beta qdepth)
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st)
           (type fixnum ply alpha beta qdepth))
  (incf (fb-nodes st))
  (fb-check-time st)
  (let* ((b (fb-board st))
         (side (fb-side st))
         (ksq (if (= side 1) (fb-wk st) (fb-bk st)))
         (in-check (fb-attacked-p b ksq (- side)))
         (base (cl:the fixnum (ash ply 8)))
         (mvs (fb-moves st))
         (scs (fb-scores st)))
    (declare (type fixnum side ksq base))
    (when (>= ply 60)
      (return-from fb-quiesce (fb-eval st)))
    (cond
      (in-check
       ;; In check: never stand pat; search evasions so mate at depth 0 is always found
       (let ((end (fb-gen-moves st base nil 0))
             (legal 0)
             (best -1000000))
         (declare (type fixnum end legal best))
         (loop for i of-type fixnum from base below end
               do (let ((mv (fb-pick-move mvs scs i end)))
                    (when (fb-make-move st mv ply)
                      (incf legal)
                      (let ((v (if (<= qdepth 0)
                                   (- (fb-eval st))
                                   (- (cl:the fixnum (fb-quiesce st (1+ ply) (- beta) (- alpha) (1- qdepth)))))))
                        (declare (type fixnum v))
                        (fb-unmake-move st mv ply)
                        (when (> v best) (setf best v))
                        (when (> v alpha) (setf alpha v))
                        (when (>= alpha beta) (return-from fb-quiesce beta))))))
         (if (zerop legal)
             (- ply (cl:the fixnum *cs-mate*))
             best)))
      (t
       (let ((stand (fb-eval st)))
         (declare (type fixnum stand))
         (when (>= stand beta) (return-from fb-quiesce beta))
         (when (> stand alpha) (setf alpha stand))
         (when (<= qdepth 0) (return-from fb-quiesce alpha))
         (let ((end (fb-gen-moves st base t 0)))
           (declare (type fixnum end))
           (loop for i of-type fixnum from base below end
                 do (let ((mv (fb-pick-move mvs scs i end)))
                      (when (fb-make-move st mv ply)
                        (let ((v (- (cl:the fixnum (fb-quiesce st (1+ ply) (- beta) (- alpha) (1- qdepth))))))
                          (declare (type fixnum v))
                          (fb-unmake-move st mv ply)
                          (when (> v alpha) (setf alpha v))
                          (when (>= alpha beta) (return-from fb-quiesce beta))))))
           alpha))))))

(defun fb-negamax (st depth ply alpha beta)
  (declare (optimize (speed 3) (safety 1))
           (type fb-state st)
           (type fixnum depth ply alpha beta))
  (when (<= depth 0)
    (return-from fb-negamax (fb-quiesce st ply alpha beta 8)))
  (incf (fb-nodes st))
  (fb-check-time st)
  (when (>= ply 60)
    (return-from fb-negamax (fb-eval st)))
  (let* ((orig-alpha alpha)
         (hash (fb-hash st))
         (ti (logand hash (cl:the fixnum *fb-tt-mask*)))
         (tt-move 0)
         (mate-thresh 90000))
    (declare (type fixnum orig-alpha hash ti tt-move mate-thresh))
    ;; Probe TT
    (when (= (aref (fb-tt-key st) ti) hash)
      (setf tt-move (aref (fb-tt-move st) ti))
      (when (and (> ply 0) (>= (aref (fb-tt-depth st) ti) depth))
        (let ((ts (aref (fb-tt-score st) ti))
              (tf (aref (fb-tt-flag st) ti)))
          (declare (type fixnum ts tf))
          (when (> ts mate-thresh) (decf ts ply))
          (when (< ts (- mate-thresh)) (incf ts ply))
          (cond ((= tf 0) (return-from fb-negamax ts))
                ((and (= tf 1) (>= ts beta)) (return-from fb-negamax ts))
                ((and (= tf 2) (<= ts alpha)) (return-from fb-negamax ts))))))
    (let* ((b (fb-board st))
           (side (fb-side st))
           (ksq (if (= side 1) (fb-wk st) (fb-bk st)))
           (in-check (fb-attacked-p b ksq (- side)))
           (base (cl:the fixnum (ash ply 8)))
           (end (fb-gen-moves st base nil tt-move))
           (mvs (fb-moves st))
           (scs (fb-scores st))
           (legal 0)
           (best -1000000)
           (best-mv 0))
      (declare (type fixnum side ksq base end legal best best-mv))
      (loop for i of-type fixnum from base below end
            do (let ((mv (fb-pick-move mvs scs i end)))
                 (when (fb-make-move st mv ply)
                   (incf legal)
                   (let ((v (- (cl:the fixnum (fb-negamax st (1- depth) (1+ ply) (- beta) (- alpha))))))
                     (declare (type fixnum v))
                     (fb-unmake-move st mv ply)
                     (when (> v best) (setf best v best-mv mv))
                     (when (> v alpha) (setf alpha v))
                     (when (>= alpha beta) (return))))))
      (when (zerop legal)
        (return-from fb-negamax (if in-check (- ply (cl:the fixnum *cs-mate*)) 0)))
      ;; Store TT
      (let ((store-s best)
            (flag (cond ((<= best orig-alpha) 2)
                        ((>= best beta) 1)
                        (t 0))))
        (declare (type fixnum store-s flag))
        (when (> store-s mate-thresh) (incf store-s ply))
        (when (< store-s (- mate-thresh)) (decf store-s ply))
        (setf (aref (fb-tt-key st) ti) hash
              (aref (fb-tt-depth st) ti) depth
              (aref (fb-tt-flag st) ti) flag
              (aref (fb-tt-score st) ti) store-s
              (aref (fb-tt-move st) ti) best-mv))
      best)))

(defun fb-search-root (st max-depth seconds &key easy?)
  "Iterative deepening alpha-beta search on ST; returns plist (:move :move-text :score :depth :nodes :seconds)."
  (let* ((t0 (get-internal-real-time))
         (deadline (+ t0 (round (* seconds internal-time-units-per-second))))
         (mvs (fb-moves st))
         (scs (fb-scores st))
         (end (fb-gen-moves st 0 nil 0))
         (root-moves nil)
         (result nil))
    ;; Collect legal root moves once
    (loop for i from 0 below end
          for mv = (fb-pick-move mvs scs i end)
          when (fb-make-move st mv 0)
            do (push mv root-moves)
               (fb-unmake-move st mv 0))
    (setf root-moves (nreverse root-moves))
    (when root-moves
      (loop for d from 1 to max-depth
            do (let ((r (catch :cs-timeout
                          (setf (fb-deadline st) (if (= d 1) nil deadline))
                          (let* ((prev (getf result :raw-move))
                                 (order (if prev (cons prev (remove prev root-moves)) root-moves))
                                 (alpha -1000000)
                                 (best-mv (first order))
                                 (best-v -1000000)
                                 (scored nil))
                            (dolist (mv order)
                              (fb-make-move st mv 0)
                              (let ((v (- (cl:the fixnum (fb-negamax st (1- d) 1 -1000000 (- alpha))))))
                                (fb-unmake-move st mv 0)
                                (when easy? (push (cons mv v) scored))
                                (when (> v best-v) (setf best-v v best-mv mv))
                                (when (> v alpha) (setf alpha v))))
                            (when (and easy? (= d max-depth) (< (abs best-v) 80000))
                              ;; Friendly variety among moves within 35 cp of best (never blundering mate/pieces)
                              (let* ((pool (remove-if (lambda (c) (< (cdr c) (- best-v 35))) scored))
                                     (pick (nth (random (length pool)) pool)))
                                (setf best-mv (car pick) best-v (cdr pick))))
                            (list :raw-move best-mv
                                  :move (fb-move-to-list best-mv)
                                  :score best-v :depth d)))))
                 (if r (setf result r) (return))
                 (when (> (abs (getf result :score)) (- *cs-mate* 1000)) (return)))))
    (let* ((mv (getf result :move))
           (secs (/ (- (get-internal-real-time) t0)
                    (float internal-time-units-per-second))))
      (list :move-text (and mv (cs-move-text mv))
            :move mv
            :score (or (getf result :score) 0)
            :depth (or (getf result :depth) 0)
            :nodes (fb-nodes st)
            :seconds secs))))

;;; ---------------- Gendl chess-position search interface ----------------

(define-object chess-engine-mixin ()
  :computed-slots
  ((ordered-successors
    (let ((pl (the placement)))
      (stable-sort (copy-list (the successors)) #'>
                   :key (lambda (s) (cs-move-order pl (the-object s via-move))))))
   (static-eval (cs-evaluate (the placement) (the side))))
  :functions
  ((easy-move ()
     (let ((st (fb-init-state (the placement) (the side) (the castling) (the ep))))
       (fb-search-root st 2 1 :easy? t)))
   (engine-move (strength) (the (engine-move-capped strength 2)))
   (engine-move-capped (strength seconds)
     (ecase strength
       (:easy (the (easy-move)))
       (:medium (the (best-move 4 seconds)))
       (:hard (the (best-move 6 (min seconds 2))))))
   (best-move (max-depth seconds)
     (let ((st (fb-init-state (the placement) (the side) (the castling) (the ep))))
       (fb-search-root st max-depth seconds)))))
