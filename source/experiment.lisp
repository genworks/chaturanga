;;; experiment.lisp -- the computer-against-computer experiment: games, records, PGN.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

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
