;;; table.lisp -- the shared table: locks and threads, the search slots, the seats, the table object and the registry of tables.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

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
