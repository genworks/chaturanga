;;; table.lisp -- the shared table: locks and threads, the search slots, the seats, the table object and the registry of tables.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

;;; ---------------- locks, threads, small helpers ----------------

(defvar *cs-lock* (bt:make-recursive-lock "chess"))

(defmacro cs-with-lock (&body body)
  `(bt:with-recursive-lock-held (*cs-lock*) ,@body))

(defun cs-spawn (fn)
  (bt:make-thread fn :name "chess-engine"))

(defun cs-esc (s)
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
               (#\' (write-string "&#39;" o))
               (t (write-char c o))))))

(defparameter *cs-strengths*
  '(("easy" . :easy) ("medium" . :medium) ("hard" . :hard)))

(defparameter *cs-time-controls*
  '(("none"  "No clock"       nil)
    ("3+2"   "Blitz 3+2"      (180 . 2))
    ("5+0"   "Blitz 5+0"      (300 . 0))
    ("10+0"  "Rapid 10+0"     (600 . 0))
    ("15+10" "Rapid 15+10"    (900 . 10))
    ("30+0"  "Classical 30+0" (1800 . 0)))
  "Selectable time-control presets: (code label (base-sec . inc-sec)-or-nil).")

(defun cs-now-ms ()
  "Monotonic wall clock in integer milliseconds."
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun cs-parse-time-control (x)
  "Parse a time-control preset code (e.g. \"5+0\", \"3+2\", \"none\") or (base-sec . inc-sec) cons."
  (cond ((null x) nil)
        ((and (consp x) (integerp (car x)) (plusp (car x))
              (integerp (cdr x)) (>= (cdr x) 0))
         x)
        ((stringp x)
         (let ((entry (assoc (string-trim " " x) *cs-time-controls* :test #'string-equal)))
           (when entry (third entry))))
        (t nil)))

(defun cs-time-control-label (tc)
  "Human-readable label for time control TC."
  (let ((entry (find tc *cs-time-controls* :key #'third :test #'equal)))
    (cond (entry (second entry))
          (tc (format nil "~d+~d" (floor (car tc) 60) (cdr tc)))
          (t "No clock"))))

(defun cs-format-clock-ms (ms)
  "Format remaining milliseconds MS as M:SS, or 0:SS.t when under 10 seconds."
  (let ((ms (max 0 (round (or ms 0)))))
    (if (< ms 10000)
        (let* ((tenths (if (zerop ms) 0 (min 99 (ceiling ms 100))))
               (secs (floor tenths 10))
               (t1 (mod tenths 10)))
          (format nil "0:~2,'0d.~d" secs t1))
        (let* ((total-sec (ceiling ms 1000))
               (mins (floor total-sec 60))
               (secs (mod total-sec 60)))
          (format nil "~d:~2,'0d" mins secs)))))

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

(defparameter *cs-reply-pause* 0.9
  "The least seconds from a computer's search starting to its move being played.  The search
answers in hundredths of a second, and a reply that reaches a page together with the player's
own move is two plies at once, which the boards show with no slide and no last-move pulse; the
pause lets the player's move (a 0.4 s slide, a 0.8 s jump) be seen first.")

(defun cs-reply-pause (t0)
  "Sleep what is left of *cs-reply-pause* since T0 (internal real time)."
  (let ((left (- *cs-reply-pause*
                 (/ (- (get-internal-real-time) t0) internal-time-units-per-second))))
    (when (plusp left) (sleep left))))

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
   (resigned-by nil :settable)
   (timeout-loser nil :settable) ; :white or :black when flagged on time
   (time-control nil :settable)  ; nil or (base-sec . inc-sec)
   (white-ms nil :settable)      ; integer ms remaining for White (nil when untimed)
   (black-ms nil :settable)      ; integer ms remaining for Black (nil when untimed)
   (clock-started-at nil :settable) ; cs-now-ms when active side's clock began ticking, or nil
   (draw-agreed? nil :settable)
   (draw-offer nil :settable)    ; :white or :black while a draw offer awaits the opponent
   (undo-offer nil :settable)    ; :white or :black while an undo request awaits the opponent
   ;; public-30: the moves Undo took back, each undo's moves as a group, the latest first; any new
   ;; move or New game empties it.  REPLAYING is the generation of the replay putting them back
   ;; one by one, nil when none runs.  REDO-OFFER is (color all?) while a redo request awaits
   ;; the opponent.
   (redo nil :settable)
   (replaying nil :settable)
   (redo-offer nil :settable)
   (game-status
    (let* ((pos (the position-now))
           (st (the-object pos status)))
      (cond ((the resigned-by) :resigned)
            ((the timeout-loser) :timeout)
            ((the draw-agreed?) :draw-agreed)
            ((member st '(:checkmate :stalemate)) st)
            ((cs-insufficient-p (the-object pos placement)) :draw-material)
            ((>= (the-object pos halfmove-clock) 100) :draw-50-move)
            ((>= (the game repetition-count) 3) :draw-repetition)
            (t :playing))))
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
   (two-humans? ()
     (and (the both-seated?) (null (the (computer-seat)))))
   (computer-to-move? ()
     (let ((c (the (computer-seat))))
       (and c (the both-seated?)
            (not (the replaying))
            (eq (the-object c color) (the turn))
            (eq (the game-status) :playing))))
   (seat-computer-raw! (color strength)
     (cs-with-lock
       (let ((s (find color (list-elements (the seats)) :key (lambda (x) (the-object x color)))))
         (cond ((the-object s holder) :taken)
               (t (the-object s (set-slot! :holder "computer"))
                  (the-object s (set-slot! :computer-strength strength))
                  (the-object s (set-slot! :last-seen (get-universal-time)))
                  (the (settle-clock-raw!))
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
                                  (let* ((t0 (get-internal-real-time))
                                         (res (if (/= gen (the-object tbl generation))
                                                  nil
                                                  (handler-case (the-object copy (engine-move strength))
                                                    (error (e) (list :error (princ-to-string e)))))))
                                    (when (getf res :move) (cs-reply-pause t0))
                                    (the-object tbl (finish-think! gen moves res))))))))
           t))))
   (reset-clocks-raw! ()
     (let ((tc (the time-control)))
       (the (set-slot! :timeout-loser nil))
       (the (set-slot! :clock-started-at nil))
       (if tc
           (let ((ms (* 1000 (car tc))))
             (the (set-slot! :white-ms ms))
             (the (set-slot! :black-ms ms)))
           (progn
             (the (set-slot! :white-ms nil))
             (the (set-slot! :black-ms nil))))))
   (set-time-control-raw! (tc)
     (cs-with-lock
       (the (set-slot! :time-control (cs-parse-time-control tc)))
       (the (reset-clocks-raw!))
       :ok))
   (set-time-control! (tc)
     (prog1 (the (set-time-control-raw! tc)) (the (notify!))))
   (clock-remaining-ms (&optional (now (cs-now-ms)))
     (if (null (the time-control))
         (values nil nil nil)
         (let* ((running? (and (the clock-started-at)
                               (eq (the game-status) :playing)
                               (the both-seated?)
                               t))
                (elapsed (if running? (max 0 (- now (the clock-started-at))) 0))
                (turn (the turn))
                (w (max 0 (- (or (the white-ms) 0) (if (and running? (eq turn :white)) elapsed 0))))
                (b (max 0 (- (or (the black-ms) 0) (if (and running? (eq turn :black)) elapsed 0)))))
           (values w b running?))))
   (check-clock-raw! (&optional (now (cs-now-ms)))
     ;; Check if the active player has flagged; under lock. Returns :timeout if a flag fell, else nil.
     (when (and (the time-control) (the clock-started-at) (the both-seated?)
                (eq (the game-status) :playing))
       (let* ((turn (the turn))
              (elapsed (max 0 (- now (the clock-started-at))))
              (rem (- (or (if (eq turn :white) (the white-ms) (the black-ms)) 0) elapsed)))
         (when (<= rem 0)
           (if (eq turn :white)
               (the (set-slot! :white-ms 0))
               (the (set-slot! :black-ms 0)))
           (the (set-slot! :clock-started-at nil))
           (the (set-slot! :timeout-loser turn))
           (the (set-slot! :generation (1+ (the generation))))
           (the (set-slot! :draw-offer nil))
           (the (set-slot! :undo-offer nil))
           (the (set-slot! :moved-at (get-universal-time)))
           :timeout))))
   (check-clock! (&optional (now (cs-now-ms)))
     (let ((r (cs-with-lock (the (check-clock-raw! now)))))
       (when (eq r :timeout) (the (notify!)))
       r))
   (freeze-clock-raw! (&optional (now (cs-now-ms)))
     ;; Deduct elapsed time and stop the clock on game termination (resign / draw agreement).
     (when (and (the time-control) (the clock-started-at))
       (let* ((turn (the turn))
              (elapsed (max 0 (- now (the clock-started-at))))
              (rem (max 0 (- (or (if (eq turn :white) (the white-ms) (the black-ms)) 0) elapsed))))
         (if (eq turn :white)
             (the (set-slot! :white-ms rem))
             (the (set-slot! :black-ms rem)))
         (the (set-slot! :clock-started-at nil)))))
   (settle-clock-raw! (&optional (now (cs-now-ms)))
     ;; Called under lock wherever a seat is taken or freed and where a replay starts or ends.
     ;; The clock runs only while a move has been played, both seats are held, the game is on
     ;; and no replay is putting moves back.  When one of those ends the side to move is
     ;; charged for the time used so far and the clock stops; when all hold again it starts
     ;; from now.  Time with a seat empty, or with a replay running, is nobody's.
     (when (the time-control)
       (let ((run? (and (the game moves) (the both-seated?) (not (the replaying))
                        (eq (the game-status) :playing))))
         (cond ((and (the clock-started-at) (not run?)) (the (freeze-clock-raw! now)))
               ((and run? (null (the clock-started-at)))
                (the (set-slot! :clock-started-at now)))))))
   (clock-after-move-raw! (mover-color &optional (now (cs-now-ms)))
     ;; Called under lock right after MOVER-COLOR's move was appended to (the game moves).
     ;; Clock starts ticking after White's 1st move so nobody flags waiting for an opponent.
     (let ((tc (the time-control)))
       (when tc
         (let ((started (the clock-started-at)))
           (when started
             (let* ((elapsed (max 0 (- now started)))
                    (inc-ms (* 1000 (cdr tc)))
                    (cur (or (if (eq mover-color :white) (the white-ms) (the black-ms)) 0))
                    (nxt (max 1 (+ (- cur elapsed) inc-ms))))
               (if (eq mover-color :white)
                   (the (set-slot! :white-ms nxt))
                   (the (set-slot! :black-ms nxt))))))
         (if (eq (the game-status) :playing)
             (the (set-slot! :clock-started-at now))
             (the (set-slot! :clock-started-at nil))))))
   (finish-think-raw! (gen moves res)
     (cs-with-lock
       (the (set-slot! :busy nil))
       (let ((now (cs-now-ms)))
         (the (check-clock-raw! now))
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
                      (mover (the turn))
                      (strength (the-object (the (computer-seat)) computer-strength)))
                  (when mv
                    (the (set-slot! :draw-offer nil))
                    (the (set-slot! :undo-offer nil))
                    (the (set-slot! :redo nil))
                    (the (set-slot! :redo-offer nil))
                    (the game (set-slot! :moves (append moves (list mv))))
                    (the (clock-after-move-raw! mover now))
                    (the (set-slot! :moved-at (get-universal-time)))
                    (the (set-slot! :think-info
                                    (list :text (getf res :move-text) :seconds (getf res :seconds)
                                          :nodes (getf res :nodes) :score (getf res :score)
                                          :depth (getf res :depth) :strength strength)))))))
         ;; a search that failed has just freed the computer's seat
         (the (settle-clock-raw! now)))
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
     (dolist (pg (cs-with-lock (copy-list (the watchers))))
       (unless (and (not (ignore-errors (the-object pg (clear-now?))))
                    (ignore-errors (the-object pg (sync!)) (sheet-changed! pg) t))
         (cs-with-lock (the (set-slot! :watchers (remove pg (the watchers))))))))
   ;; every state change goes through a wrapper that notifies after the lock is released
   (take! (visitor color) (prog1 (the (take-raw! visitor color)) (the (notify!))))
   (leave! (visitor) (prog1 (the (leave-raw! visitor)) (the (notify!))))
   (play! (visitor from to &optional promo)
     (let ((r (the (play-raw! visitor from to promo))))
       (when (member r '(:ok :timeout)) (the (notify!)))
       r))
   (new-game! () (prog1 (the (new-game-raw!)) (the (notify!))))
   (undo! () (prog1 (the (undo-raw!)) (the (notify!))))
   (request-undo! (visitor) (prog1 (the (request-undo-raw! visitor)) (the (notify!))))
   (accept-undo! (visitor) (prog1 (the (accept-undo-raw! visitor)) (the (notify!))))
   (decline-undo! (visitor) (prog1 (the (decline-undo-raw! visitor)) (the (notify!))))
   ;; public-30: Redo puts back the moves of the last Undo (against the computer, the person's move
   ;; and its reply); Redo all, every move taken back.  One move at a time, 1.8 s apart, each pushed
   ;; to the pages as it is played, so both boards animate it as an arriving move.  Undo, New game,
   ;; a resignation or a leaving computer (each bumps the generation) stops it; the moves not yet
   ;; replayed stay.  Between two people Redo is asked for and agreed to, as Undo is.
   (request-redo! (visitor all?) (prog1 (the (request-redo-raw! visitor all?)) (the (notify!))))
   (accept-redo! (visitor) (prog1 (the (accept-redo-raw! visitor)) (the (notify!))))
   (decline-redo! (visitor) (prog1 (the (decline-redo-raw! visitor)) (the (notify!))))
   (resign! (visitor) (prog1 (the (resign-raw! visitor)) (the (notify!))))
   (offer-draw! (visitor) (prog1 (the (offer-draw-raw! visitor)) (the (notify!))))
   (accept-draw! (visitor) (prog1 (the (accept-draw-raw! visitor)) (the (notify!))))
   (decline-draw! (visitor) (prog1 (the (decline-draw-raw! visitor)) (the (notify!))))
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
                  (the (settle-clock-raw!))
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
       (the (tidy!))
       (the (settle-clock-raw!))))
   (take-raw! (visitor color)
     ;; the check and the take under one lock (public-17): two visitors taking the same open
     ;; seat from the Games list at once, one is seated and the other told it is taken
     (cs-with-lock
       (let ((s (find color (list-elements (the seats)) :key (lambda (x) (the-object x color)))))
         (cond ((and (the-object s holder) (not (equal (the-object s holder) visitor))) :taken)
               (t (the (leave-raw! visitor))
                  (the-object s (set-slot! :holder visitor))
                  (the-object s (set-slot! :last-seen (get-universal-time)))
                  (the (settle-clock-raw!))
                  :ok)))))
   (touch! (visitor)
     (the (set-slot! :last-watched (get-universal-time)))
     (let ((s (the (seat-of visitor))))
       (when s (the-object s (set-slot! :last-seen (get-universal-time))))))
   (sweep-raw! ()
     ;; seats are no longer freed by time: only Leave seat or a claim frees one
     (cs-with-lock
       (the (check-clock-raw!))
       (the (tidy!))))
   (play-raw! (visitor from to &optional promo)
     ;; the checks, the legal-move lookup and the append under one lock (public-22b): unlocked,
     ;; two moves sent at once (the same seat from two tabs), or a move beside Undo, New game or
     ;; the computer's reply, could each be checked against the old position and appended to
     ;; the new move list -- two moves for one side, and a list the game can no longer replay
     (cs-with-lock
       (let ((now (cs-now-ms))
             (s (the (seat-of visitor)))
             (want-promo (cond ((member promo '(:promo :promo-q :promo-r :promo-b :promo-n)) promo)
                               ((and (stringp promo) (string-equal promo "r")) :promo-r)
                               ((and (stringp promo) (string-equal promo "b")) :promo-b)
                               ((and (stringp promo) (string-equal promo "n")) :promo-n)
                               (t :promo-q))))
         (cond ((eq (the (check-clock-raw! now)) :timeout) :timeout)
               ((null s) :watcher)
               ((not (the both-seated?)) :waiting)
               ((the replaying) :replaying)
               ((not (eq (the-object s color) (the turn))) :not-your-turn)
               ((not (eq (the game-status) :playing)) :game-over)
               (t (let ((mv (find-if (lambda (m)
                                       (and (= (first m) from) (= (second m) to)
                                            (or (not (member (third m) '(:promo :promo-q :promo-r :promo-b :promo-n)))
                                                (eq (third m) want-promo)
                                                (and (eq want-promo :promo-q) (eq (third m) :promo)))))
                                     (the-object (the position-now) legal-moves))))
                    (cond (mv (let ((mover (the turn)))
                                (the (set-slot! :draw-offer nil))
                                (the (set-slot! :undo-offer nil))
                                (the (set-slot! :redo nil))
                                (the (set-slot! :redo-offer nil))
                                (the game (set-slot! :moves (append (the game moves) (list mv))))
                                (the (clock-after-move-raw! mover now))
                                (the (set-slot! :moved-at (get-universal-time)))
                                (the (maybe-think!))
                                :ok))
                          (t :illegal))))))))
   (new-game-raw! ()
     (cs-with-lock
       (the (set-slot! :generation (1+ (the generation))))
       (the (set-slot! :think-info nil))
       (the (set-slot! :resigned-by nil))
       (the (set-slot! :draw-agreed? nil))
       (the (set-slot! :draw-offer nil))
       (the (set-slot! :undo-offer nil))
       (the (reset-clocks-raw!))
       (the (set-slot! :redo nil))
       (the (set-slot! :replaying nil))
       (the (set-slot! :redo-offer nil))
       (the game (set-slot! :moves nil))
       (the (set-slot! :moved-at (get-universal-time)))
       (the (maybe-think!))
       :ok))
   (undo-raw! ()
     ;; against the computer: its reply and the person's move go together
     (cs-with-lock
       (let* ((n (length (the game moves)))
              (c (the (computer-seat)))
              (drop (if (and c (eq (the-object c color) (cs-other (the turn)))) 2 1))
              (gone (last (the game moves) (min drop n))))
         (the (set-slot! :generation (1+ (the generation))))
         (the (set-slot! :replaying nil))
         (the (set-slot! :redo-offer nil))
         (when gone (the (set-slot! :redo (cons gone (the redo)))))
         (the (set-slot! :think-info nil))
         (the (set-slot! :resigned-by nil))
         (the (set-slot! :timeout-loser nil))
         (the (set-slot! :draw-agreed? nil))
         (the (set-slot! :draw-offer nil))
         (the (set-slot! :undo-offer nil))
         (the game (set-slot! :moves (butlast (the game moves) (min drop n))))
         (when (the time-control)
           (when (and (the white-ms) (<= (the white-ms) 0)) (the (set-slot! :white-ms 1000)))
           (when (and (the black-ms) (<= (the black-ms) 0)) (the (set-slot! :black-ms 1000)))
           (the (set-slot! :clock-started-at
                           (if (and (the game moves) (eq (the game-status) :playing))
                               (cs-now-ms)
                               nil)))
           (the (settle-clock-raw!)))
         (the (set-slot! :moved-at (get-universal-time)))
         (the (maybe-think!))
         :ok)))
   (request-undo-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (cond ((null s) :watcher)
               ((null (the game moves)) :nothing)
               ((not (the (two-humans?))) (the (undo-raw!)))
               ((not (eq (the game-status) :playing)) :game-over)
               ((eq (the undo-offer) (cs-other (the-object s color))) (the (undo-raw!)))
               (t (the (set-slot! :undo-offer (the-object s color))) :offered)))))
   (accept-undo-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (if (and s (eq (the game-status) :playing)
                  (eq (the undo-offer) (cs-other (the-object s color))))
             (the (undo-raw!))
             :nothing))))
   (decline-undo-raw! (visitor)
     (cs-with-lock
       (if (and (the (seat-of visitor)) (the undo-offer))
           (progn (the (set-slot! :undo-offer nil)) :ok)
           :nothing)))
   (request-redo-raw! (visitor all?)
     (cs-with-lock
       (let ((s (the (seat-of visitor)))
             (o (the redo-offer)))
         (cond ((null s) :watcher)
               ((null (the redo)) :nothing)
               ((the replaying) :replaying)
               ((not (eq (the game-status) :playing)) :game-over)
               ((not (the (two-humans?))) (the (replay! all?)))
               ;; the opponent asked already: pressing Redo agrees to what they asked for
               ((and o (eq (first o) (cs-other (the-object s color)))) (the (replay! (second o))))
               (t (the (set-slot! :redo-offer (list (the-object s color) (and all? t)))) :offered)))))
   (accept-redo-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor)))
             (o (the redo-offer)))
         (if (and s o (eq (first o) (cs-other (the-object s color))))
             (the (replay! (second o)))
             :nothing))))
   (decline-redo-raw! (visitor)
     (cs-with-lock
       (if (and (the (seat-of visitor)) (the redo-offer))
           (progn (the (set-slot! :redo-offer nil)) :ok)
           :nothing)))
   (replay! (all?)
     ;; start the replay thread; it takes the lock for each move it puts back
     (cs-with-lock
       (cond ((or (null (the redo)) (the replaying) (not (eq (the game-status) :playing))) :nothing)
             (t (the (set-slot! :redo-offer nil))
                (the (set-slot! :generation (1+ (the generation))))
                (the (set-slot! :think-info nil))
                (let ((gen (the generation))
                      (tbl self))
                  (the (set-slot! :replaying gen))
                  ;; the clock stands still while the moves go back
                  (the (settle-clock-raw!))
                  (cs-spawn (lambda () (the-object tbl (replay-loop! gen all?)))))
                :ok))))
   (replay-loop! (gen all?)
     (unwind-protect
          (loop
            (let ((r (cs-with-lock
                       (if (or (/= gen (the generation)) (null (the redo)))
                           :stop
                           (let* ((grp (first (the redo)))
                                  (mv (find (first grp) (the-object (the position-now) legal-moves)
                                            :test #'equal)))
                             (cond ((null mv) (the (set-slot! :redo nil)) :stop)
                                   (t (the (set-slot! :draw-offer nil))
                                      (the (set-slot! :undo-offer nil))
                                      (the game (set-slot! :moves (append (the game moves) (list mv))))
                                      (the (set-slot! :moved-at (get-universal-time)))
                                      (the (set-slot! :redo (if (rest grp)
                                                                (cons (rest grp) (rest (the redo)))
                                                                (rest (the redo)))))
                                      (cond ((null (the redo)) :stop)
                                            ((and (null (rest grp)) (not all?)) :stop)
                                            ((not (eq (the game-status) :playing)) :stop)
                                            (t :more)))))))))
              (the (notify!))
              (when (eq r :stop) (return))
              (sleep 1.8)))
       ;; only this replay clears its own mark: a newer one may have started
       (cs-with-lock
         (when (eql (the replaying) gen)
           (the (set-slot! :replaying nil))
           (the (settle-clock-raw!))
           (the (maybe-think!))))
       (the (notify!))))
   (resign-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (cond ((null s) :watcher)
               ((not (the both-seated?)) :waiting)
               ((not (eq (the game-status) :playing)) :game-over)
               (t (the (freeze-clock-raw!))
                  (the (set-slot! :generation (1+ (the generation))))
                  (the (set-slot! :draw-offer nil))
                  (the (set-slot! :undo-offer nil))
                  (the (set-slot! :resigned-by (the-object s color)))
                  (the (set-slot! :moved-at (get-universal-time)))
                  :ok)))))
   (offer-draw-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (cond ((null s) :watcher)
               ((not (the both-seated?)) :waiting)
               ((not (eq (the game-status) :playing)) :game-over)
               ((not (the (two-humans?))) :not-two-humans)
               ((eq (the draw-offer) (cs-other (the-object s color)))
                (the (freeze-clock-raw!))
                (the (set-slot! :generation (1+ (the generation))))
                (the (set-slot! :draw-offer nil))
                (the (set-slot! :undo-offer nil))
                (the (set-slot! :draw-agreed? t))
                (the (set-slot! :moved-at (get-universal-time)))
                :agreed)
               (t (the (set-slot! :draw-offer (the-object s color))) :offered)))))
   (accept-draw-raw! (visitor)
     (cs-with-lock
       (let ((s (the (seat-of visitor))))
         (if (and s (eq (the game-status) :playing)
                  (eq (the draw-offer) (cs-other (the-object s color))))
             (progn (the (freeze-clock-raw!))
                    (the (set-slot! :generation (1+ (the generation))))
                    (the (set-slot! :draw-offer nil))
                    (the (set-slot! :undo-offer nil))
                    (the (set-slot! :draw-agreed? t))
                    (the (set-slot! :moved-at (get-universal-time)))
                    :ok)
             :nothing))))
   (decline-draw-raw! (visitor)
     (cs-with-lock
       (if (and (the (seat-of visitor)) (the draw-offer))
           (progn (the (set-slot! :draw-offer nil)) :ok)
           :nothing)))
   (snapshot ()
     (let ((ss (list-elements (the seats))))
       (list (the game moves)
             (mapcar (lambda (s) (the-object s holder)) ss)
             (mapcar (lambda (s) (the-object s (seat-state))) ss)
             (mapcar (lambda (s) (the-object s computer-strength)) ss)
             (the think-info)
             (the queued)
             (and (the (computer-to-move?)) t)
             (the resigned-by)
             (the timeout-loser)
             (the time-control)
             (the white-ms)
             (the black-ms)
             (and (the clock-started-at) t)
             (the draw-agreed?)
             (the draw-offer)
             (the undo-offer)
             (length (the redo))
             (the replaying)
             (the redo-offer)))))
  :objects
  ((game :type 'chess-game)
   (seats :type 'chess-seat :sequence (:size 2)
          :color (if (zerop (the-child index)) :white :black))))

;;; The registry: one TABLE object per name, reachable from every visitor's page.
(defvar *cs-tables* (make-hash-table :test 'equal))

(defun cs-clean-name (n)
  (let* ((raw (string-downcase (princ-to-string (or n ""))))
         (clean (with-output-to-string (o)
                  (let ((prev-dash nil))
                    (loop for c across raw
                          do (cond ((or (char<= #\a c #\z) (char<= #\0 c #\9))
                                    (write-char c o)
                                    (setf prev-dash nil))
                                   ((and (char= c #\-) (not prev-dash))
                                    (write-char #\- o)
                                    (setf prev-dash t)))))))
         (trimmed (string-trim "-" clean))
         (capped (string-right-trim "-" (subseq trimmed 0 (min 40 (length trimmed))))))
    (if (zerop (length capped)) "table-1" capped)))

(defun cs-lookup-table (name)
  (cs-with-lock (gethash name *cs-tables*)))

(defun cs-fresh-table-name ()
  (cs-with-lock
    (loop for n = (cs-random-table-name)
          unless (gethash n *cs-tables*) return n)))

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
  (cs-with-lock
    (when (> (- (get-universal-time) *cs-last-prune*) 60)
      (cs-prune-tables 0))
    (or (gethash name *cs-tables*)
        (progn
          (cs-prune-tables 1)
          (let ((tbl (make-object 'chess-table :name name)))
            (the-object tbl (set-slot! :last-watched (get-universal-time)))
            (setf (gethash name *cs-tables*) tbl))))))
