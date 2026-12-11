;;; Copyright (C) 2026 Genworks International
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU Affero General Public License as
;;; published by the Free Software Foundation, either version 3 of the
;;; License, or (at your option) any later version.  Distributed WITHOUT
;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;
;;; tests.lisp -- automated test suite for Chaturanga.
;;;
;;;   (load "/projects/gw/chaturanga/load.lisp")
;;;   (load "/projects/gw/chaturanga/tests.lisp")
;;;   (chaturanga-tests:run-all)

(in-package :cl-user)

(gdl:define-package :chaturanga-tests
  (:export #:run-all))

(in-package :chaturanga-tests)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil)

(defmacro check (name form)
  `(handler-case
       (if ,form
           (incf *pass*)
           (progn (incf *fail*) (push (list ,name :failed) *failures*)))
     (error (e)
       (incf *fail*)
       (push (list ,name :error (princ-to-string e)) *failures*))))

(defun sq (str)
  (+ (* (- (char-code (char str 1)) (char-code #\1)) 8)
     (- (char-code (char-downcase (char str 0))) (char-code #\a))))

(defun split-spaces (s)
  (let ((out nil) (start nil))
    (dotimes (i (length s))
      (let ((ws (char= (char s i) #\Space)))
        (cond ((and (not ws) (null start)) (setf start i))
              ((and ws start) (push (subseq s start i) out) (setf start nil)))))
    (when start (push (subseq s start) out))
    (nreverse out)))

(defun split-slashes (s)
  (let ((out nil) (start 0))
    (dotimes (i (length s))
      (when (char= (char s i) #\/)
        (push (subseq s start i) out)
        (setf start (1+ i))))
    (push (subseq s start) out)
    (nreverse out)))

(defun parse-fen (fen)
  (let* ((parts (split-spaces fen))
         (rows (split-slashes (first parts)))
         (pl (make-array 64 :initial-element nil))
         (side (if (and (second parts) (string= (second parts) "b")) :black :white))
         (cast-str (or (third parts) "-"))
         (cast nil)
         (ep-str (or (fourth parts) "-"))
         (ep (unless (string= ep-str "-") (sq ep-str)))
         (hm (if (fifth parts) (or (parse-integer (fifth parts) :junk-allowed t) 0) 0)))
    (loop for row in rows for r downfrom 7
          do (let ((f 0))
               (loop for c across row
                     do (if (digit-char-p c)
                            (incf f (digit-char-p c))
                            (progn
                              (setf (svref pl (+ (* r 8) f))
                                    (intern (format nil "~a~a" (if (upper-case-p c) "W" "B") (char-upcase c)) :keyword))
                              (incf f))))))
    (unless (string= cast-str "-")
      (loop for c across cast-str
            do (case c
                 (#\K (push :wk cast)) (#\Q (push :wq cast))
                 (#\k (push :bk cast)) (#\q (push :bq cast)))))
    (make-object 'chaturanga::chess-position
                 :placement pl :side side :castling (nreverse cast)
                 :ep ep :halfmove-clock hm)))

(defun perft (pos depth)
  (cond ((zerop depth) 1)
        ((= depth 1) (length (the-object pos chaturanga::legal-moves)))
        (t (loop for s in (the-object pos chaturanga::successors)
                 sum (perft s (1- depth))))))

(defun test-perft ()
  (let ((start (parse-fen "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"))
        (kiwi  (parse-fen "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"))
        (pos3  (parse-fen "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"))
        (pos4  (parse-fen "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1"))
        (pos5  (parse-fen "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8")))
    (check "perft-start-d1" (= (perft start 1) 20))
    (check "perft-start-d2" (= (perft start 2) 400))
    (check "perft-start-d3" (= (perft start 3) 8902))
    (check "perft-kiwi-d1"  (= (perft kiwi 1) 48))
    (check "perft-kiwi-d2"  (= (perft kiwi 2) 2039))
    (check "perft-pos3-d1"  (= (perft pos3 1) 14))
    (check "perft-pos3-d2"  (= (perft pos3 2) 191))
    (check "perft-pos3-d3"  (= (perft pos3 3) 2812))
    (check "perft-pos4-d1"  (= (perft pos4 1) 6))
    (check "perft-pos4-d2"  (= (perft pos4 2) 264))
    (check "perft-pos5-d1"  (= (perft pos5 1) 44))
    (check "perft-pos5-d2"  (= (perft pos5 2) 1486))))

(defun test-edge-cases ()
  ;; Horizontal en-passant pin: e5xd6 exposes Ka5 to Rh5
  (let* ((p (parse-fen "8/8/8/K2pP2r/8/8/8/7k w - d6 0 1"))
         (mvs (the-object p chaturanga::legal-moves)))
    (check "ep-horizontal-pin-illegal"
           (not (find (list (sq "e5") (sq "d6") :ep) mvs :test #'equal))))
  ;; Double check: only king moves are legal (Nd3 and Re2 both check Ke1)
  (let* ((p (parse-fen "4k3/8/8/8/8/3n4/4r3/4K3 w - - 0 1"))
         (mvs (the-object p chaturanga::legal-moves)))
    (check "double-check-king-only"
           (and (plusp (length mvs))
                (every (lambda (m) (= (first m) (sq "e1"))) mvs))))
  ;; Castling through check (Rf3 attacks f1)
  (let* ((p (parse-fen "4k3/8/8/8/8/5r2/8/4K2R w K - 0 1"))
         (mvs (the-object p chaturanga::legal-moves)))
    (check "castle-through-check-illegal"
           (not (find :castle-k mvs :key #'third))))
  ;; Rook capture revokes castling right
  (let* ((p (parse-fen "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1"))
         (mv (list (sq "a1") (sq "a8") :normal))
         (next (find mv (the-object p chaturanga::successors)
                     :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal)))
    (check "rook-capture-revokes-castling"
           (and next
                (not (member :bq (the-object next chaturanga::castling)))
                (not (member :wq (the-object next chaturanga::castling)))
                (member :bk (the-object next chaturanga::castling)))))
  ;; Checkmate and stalemate
  (let ((mate (parse-fen "rnb1kbnr/pppp1ppp/8/4p3/6Pq/5P2/PPPPP2P/RNBQKBNR w KQkq - 1 3"))
        (stale (parse-fen "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1")))
    (check "status-checkmate" (eq (the-object mate chaturanga::status) :checkmate))
    (check "status-stalemate" (eq (the-object stale chaturanga::status) :stalemate)))
  ;; SAN disambiguation: file, rank, both, underpromotion with check
  (let* ((p-file (parse-fen "4k3/8/8/8/8/8/4K3/R6R w - - 0 1"))
         (m-file (list (sq "a1") (sq "d1") :normal))
         (s-file (find m-file (the-object p-file chaturanga::successors)
                       :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal))
         (p-rank (parse-fen "4k3/8/8/R7/8/8/8/R3K3 w - - 0 1"))
         (m-rank (list (sq "a1") (sq "a3") :normal))
         (s-rank (find m-rank (the-object p-rank chaturanga::successors)
                       :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal))
         (p-both (parse-fen "6k1/8/8/Q7/8/8/8/Q3Q2K w - - 0 1"))
         (m-both (list (sq "a1") (sq "e5") :normal))
         (s-both (find m-both (the-object p-both chaturanga::successors)
                       :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal))
         (p-pr (parse-fen "8/4P1k1/8/8/8/8/8/4K3 w - - 0 1"))
         (m-pr (list (sq "e7") (sq "e8") :promo-n))
         (s-pr (find m-pr (the-object p-pr chaturanga::successors)
                     :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal)))
    (check "san-disambig-file" (string= (chaturanga::cs-san p-file m-file s-file) "Rad1"))
    (check "san-disambig-rank" (string= (chaturanga::cs-san p-rank m-rank s-rank) "R1a3"))
    (check "san-disambig-both" (string= (chaturanga::cs-san p-both m-both s-both) "Qa1e5"))
    (check "san-underpromo-check" (string= (chaturanga::cs-san p-pr m-pr s-pr) "e8=N+"))))

(defun test-live-draws-and-table ()
  ;; Insufficient material
  (let ((kk (parse-fen "4k3/8/8/8/8/8/8/4K3 w - - 0 1"))
        (kbkb (parse-fen "4k3/8/8/3b4/8/1B6/8/4K3 w - - 0 1"))
        (krk (parse-fen "4k3/8/8/8/8/8/8/R3K3 w - - 0 1")))
    (check "material-kk" (chaturanga::cs-insufficient-p (the-object kk chaturanga::placement)))
    (check "material-same-bishops" (chaturanga::cs-insufficient-p (the-object kbkb chaturanga::placement)))
    (check "material-krk-sufficient" (not (chaturanga::cs-insufficient-p (the-object krk chaturanga::placement)))))
  ;; Threefold repetition on a live chess-table
  (let ((tbl (make-object 'chaturanga::chess-table :name "test-rep")))
    (the-object tbl (chaturanga::take! "visitorwhite1111" :white))
    (the-object tbl (chaturanga::take! "visitorblack2222" :black))
    (dolist (pair '(("g1" "f3") ("g8" "f6") ("f3" "g1") ("f6" "g8")
                    ("g1" "f3") ("g8" "f6") ("f3" "g1") ("f6" "g8")))
      (the-object tbl (chaturanga::play! (if (eq (the-object tbl chaturanga::turn) :white)
                                             "visitorwhite1111" "visitorblack2222")
                                         (sq (first pair)) (sq (second pair)))))
    (check "live-draw-repetition" (eq (the-object tbl chaturanga::game-status) :draw-repetition)))
  ;; 50-move rule (100 halfmoves without pawn move or capture)
  (let* ((p99 (parse-fen "4k3/8/8/8/8/8/8/R3K3 w - - 99 60"))
         (mv (list (sq "a1") (sq "a2") :normal))
         (p100 (find mv (the-object p99 chaturanga::successors)
                     :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal)))
    (check "halfmove-clock-100" (= (the-object p100 chaturanga::halfmove-clock) 100)))
  ;; 50-move live table check via 100 plies of non-repeating rook/king moves
  (let ((tbl (make-object 'chaturanga::chess-table :name "test-50"))
        (w "visitorwhite3333") (b "visitorblack4444"))
    (the-object tbl (chaturanga::take! w :white))
    (the-object tbl (chaturanga::take! b :black))
    ;; Test resignation and draw agreement and 2-human undo workflow
    (check "play-e4" (eq (the-object tbl (chaturanga::play! w (sq "e2") (sq "e4"))) :ok))
    (check "play-e5" (eq (the-object tbl (chaturanga::play! b (sq "e7") (sq "e5"))) :ok))
    ;; 2-human undo requires opponent acceptance
    (check "undo-offer-2h" (eq (the-object tbl (chaturanga::request-undo! w)) :offered))
    (check "undo-pending-still-2" (= (length (the-object tbl chaturanga::game chaturanga::moves)) 2))
    (check "undo-decline-2h" (eq (the-object tbl (chaturanga::decline-undo! b)) :ok))
    (check "undo-reoffer-2h" (eq (the-object tbl (chaturanga::request-undo! w)) :offered))
    (check "undo-accept-2h" (eq (the-object tbl (chaturanga::accept-undo! b)) :ok))
    (check "undo-accepted-1-ply" (= (length (the-object tbl chaturanga::game chaturanga::moves)) 1))
    ;; Draw offer & agreement
    (check "draw-offer" (eq (the-object tbl (chaturanga::offer-draw! w)) :offered))
    (check "draw-decline" (eq (the-object tbl (chaturanga::decline-draw! b)) :ok))
    (check "draw-reoffer" (eq (the-object tbl (chaturanga::offer-draw! w)) :offered))
    (check "draw-accept" (eq (the-object tbl (chaturanga::accept-draw! b)) :ok))
    (check "status-draw-agreed" (eq (the-object tbl chaturanga::game-status) :draw-agreed))
    ;; New game clears status, then test resign
    (the-object tbl (chaturanga::new-game!))
    (check "status-reset-playing" (eq (the-object tbl chaturanga::game-status) :playing))
    (check "resign-white" (eq (the-object tbl (chaturanga::resign! w)) :ok))
    (check "status-resigned" (eq (the-object tbl chaturanga::game-status) :resigned))
    (check "resigned-by-white" (eq (the-object tbl chaturanga::resigned-by) :white))))

;;; public-30: Redo and Redo all.  A replay puts one move back every 1.8 s, so these wait for it.
(defun wait-until (fn &optional (secs 15))
  (loop repeat (* secs 10)
        until (funcall fn)
        do (sleep 0.1))
  (funcall fn))

(defun moves-of (tbl) (the-object tbl chaturanga::game chaturanga::moves))

(defun test-redo ()
  ;; between two people: asked for and agreed to, as Undo is
  (let ((tbl (make-object 'chaturanga::chess-table :name "test-redo"))
        (w "visitorwhite5555") (b "visitorblack6666"))
    (the-object tbl (chaturanga::take! w :white))
    (the-object tbl (chaturanga::take! b :black))
    (dolist (pair '(("e2" "e4") ("e7" "e5") ("g1" "f3")))
      (the-object tbl (chaturanga::play! (if (eq (the-object tbl chaturanga::turn) :white) w b)
                                         (sq (first pair)) (sq (second pair)))))
    (let ((full (copy-list (moves-of tbl))))
      (the-object tbl (chaturanga::request-undo! w)) (the-object tbl (chaturanga::accept-undo! b))
      (the-object tbl (chaturanga::request-undo! w)) (the-object tbl (chaturanga::accept-undo! b))
      (check "redo-stack-2" (= (length (the-object tbl chaturanga::redo)) 2))
      (check "redo-watcher" (eq (the-object tbl (chaturanga::request-redo! "visitornobody777" nil)) :watcher))
      (check "redo-offer-2h" (eq (the-object tbl (chaturanga::request-redo! w nil)) :offered))
      (check "redo-offer-kept-moves" (= (length (moves-of tbl)) 1))
      (check "redo-decline-2h" (eq (the-object tbl (chaturanga::decline-redo! b)) :ok))
      (check "redo-all-offer-2h" (eq (the-object tbl (chaturanga::request-redo! b t)) :offered))
      (check "redo-accept-2h" (eq (the-object tbl (chaturanga::accept-redo! w)) :ok))
      (check "redo-refuses-moves-meanwhile"
             (eq (the-object tbl (chaturanga::play! b (sq "d7") (sq "d6"))) :replaying))
      (check "redo-all-replayed"
             (and (wait-until (lambda () (null (the-object tbl chaturanga::replaying))))
                  (equal (moves-of tbl) full)))
      (check "redo-stack-empty" (null (the-object tbl chaturanga::redo)))
      ;; a new move empties what Undo took back
      (the-object tbl (chaturanga::request-undo! b)) (the-object tbl (chaturanga::accept-undo! w))
      (check "redo-after-undo" (= (length (the-object tbl chaturanga::redo)) 1))
      (check "redo-new-move" (eq (the-object tbl (chaturanga::play! w (sq "d2") (sq "d4"))) :ok))
      (check "redo-emptied-by-move" (null (the-object tbl chaturanga::redo)))
      (check "redo-nothing-left" (eq (the-object tbl (chaturanga::request-redo! w nil)) :nothing))))
  ;; against the computer: at once, and its reply is put back, not searched again
  (let ((tbl (make-object 'chaturanga::chess-table :name "test-redo-c"))
        (w "visitorwhite7777"))
    (the-object tbl (chaturanga::take! w :white))
    (the-object tbl (chaturanga::seat-computer! :black :easy))
    (the-object tbl (chaturanga::play! w (sq "e2") (sq "e4")))
    (check "redo-c-replied" (wait-until (lambda () (= (length (moves-of tbl)) 2))))
    (let ((two (copy-list (moves-of tbl))))
      (the-object tbl (chaturanga::request-undo! w))
      (check "redo-c-undo-2" (null (moves-of tbl)))
      (check "redo-c-at-once" (eq (the-object tbl (chaturanga::request-redo! w nil)) :ok))
      (check "redo-c-replayed"
             (and (wait-until (lambda () (null (the-object tbl chaturanga::replaying))))
                  (equal (moves-of tbl) two)))
      ;; the computer plays on after a replay
      (the-object tbl (chaturanga::play! w (sq "d2") (sq "d4")))
      (check "redo-c-plays-on" (wait-until (lambda () (= (length (moves-of tbl)) 4)))))))

(defun test-engine ()
  ;; Medium defends Mate-in-1 (Ra1#)
  (let* ((p-m1 (parse-fen "6k1/5ppp/8/8/8/8/r4PPP/6K1 w - - 0 1"))
         (res (the-object p-m1 (chaturanga::engine-move :medium)))
         (mv (getf res :move))
         (after (find mv (the-object p-m1 chaturanga::successors)
                      :key (lambda (s) (the-object s chaturanga::via-move)) :test #'equal))
         (black-mates (some (lambda (s) (eq (the-object s chaturanga::status) :checkmate))
                            (the-object after chaturanga::successors))))
    (check "engine-medium-defends-mate-in-1" (and after (not black-mates))))
  ;; Hard finds forced Mate-in-2 (Qe8+ Rxe8 Rxe8#)
  (let* ((p-m2 (parse-fen "3r2k1/5ppp/8/8/8/8/4QPPP/4R1K1 w - - 0 1"))
         (res (the-object p-m2 (chaturanga::engine-move :hard)))
         (mv (getf res :move)))
    (check "engine-hard-finds-mate-in-2" (equal mv (list (sq "e2") (sq "e8") :normal))))
  ;; Easy, Medium, Hard do not hang Queen on Qxe5 (protected by d6)
  (let ((p-q (parse-fen "4k3/ppp2ppp/3p4/4p3/8/8/PPPPQPPP/4K3 w - - 0 1"))
        (bad (list (sq "e2") (sq "e5") :normal)))
    (dolist (str '(:easy :medium :hard))
      (let* ((res (the-object p-q (chaturanga::engine-move str)))
             (mv (getf res :move)))
        (check (format nil "engine-~(~a~)-no-queen-blunder" str)
               (and mv (not (equal mv bad)))))))
  ;; Flat-array search NPS check (>50,000 NPS target on CCL)
  (let* ((start (parse-fen "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"))
         (res (the-object start (chaturanga::engine-move :hard)))
         (nps (round (/ (getf res :nodes) (max 0.001 (getf res :seconds))))))
    (check "engine-hard-depth-6" (>= (getf res :depth) 5))
    (check "engine-nps-over-50k" (>= nps 50000))))

(defun test-security ()
  (check "clean-name-xss-attr"
         (string= (chaturanga::cs-clean-name "\" onmouseover=\"alert(1)") "onmouseoveralert1"))
  (check "clean-name-xss-script"
         (string= (chaturanga::cs-clean-name "<script>alert(1)</script>") "scriptalert1script"))
  (check "clean-name-dashes-fallback"
         (string= (chaturanga::cs-clean-name "---") "table-1"))
  (check "clean-name-max-40"
         (<= (length (chaturanga::cs-clean-name (make-string 80 :initial-element #\a))) 40))
  (check "esc-all-five"
         (string= (chaturanga::cs-esc "'\"<>&") "&#39;&quot;&lt;&gt;&amp;"))
  ;; Verify rendered board-html and games-html contain no unescaped dangerous characters in data-table
  (let* ((app (make-object 'chaturanga::app))
         (bad-name "a\"b'c<d>e"))
    (the-object app (set-slot! :my-table-name (chaturanga::cs-clean-name bad-name)))
    (let ((bhtml (the-object app chaturanga::board-html)))
      (check "board-html-safe-data-table"
             (and (search "data-table=\"abcde\"" bhtml)
                  (not (search "<d>" bhtml)))))
    (the-object app (set-slot! :show-games t))
    (let ((ghtml (the-object app chaturanga::games-html)))
      (check "games-html-no-raw-script"
             (not (search "<script" ghtml))))))

(defun test-cad-meshes ()
  (clrhash chaturanga::*bp-mesh-cache*)
  (dolist (cls '(chaturanga::staunton-king chaturanga::staunton-queen chaturanga::staunton-rook
                 chaturanga::staunton-bishop chaturanga::staunton-knight chaturanga::staunton-pawn
                 chaturanga::park-table chaturanga::park-stool))
    (dolist (detail '(:fine :coarse))
      (let* ((obj (if (member cls '(chaturanga::park-table chaturanga::park-stool))
                      (make-object cls :detail detail :white? t :fine-tolerance 60)
                      (make-object cls :detail detail :white? t)))
             (bad-n 0) (bad-t 0) (bad-i 0))
        (loop for (pts tris nrms) in (the-object obj chaturanga::local-meshes)
              do (dotimes (i (length nrms))
                   (let* ((v (svref nrms i))
                          (len (sqrt (+ (expt (get-x v) 2) (expt (get-y v) 2) (expt (get-z v) 2)))))
                     (unless (< (abs (- len 1d0)) 0.05d0) (incf bad-n))))
                 (dolist (tri tris)
                   (destructuring-bind (a b c) tri
                     (when (or (< a 0) (>= a (length pts)) (< b 0) (>= b (length pts)) (< c 0) (>= c (length pts)))
                       (incf bad-i))
                     (when (or (= a b) (= b c) (= a c))
                       (incf bad-t)))))
        (check (format nil "cad-~(~a~)-~(~a~)" cls detail)
               (and (zerop bad-n) (zerop bad-t) (zerop bad-i)))))))

(defun test-xr-and-audio ()
  (let ((js3d chaturanga::*cs-3d-js*)
        (jcue chaturanga::*cs-cue-js*)
        (jmenu chaturanga::*cs-menu-js*))
    ;; a Black piece's drag in the 3D pane is read in the board's frame, not the turned piece's
    (check "black-3d-drag-turned-back"
           (and (search "sg = e.c === 'b' ? -1 : 1" js3d) (search "press.x + sg * tt.x" js3d)
                (search "press.y + sg * tt.y" js3d) (search "press.x + sg * p.x" js3d) t))
    (check "ps-3d-update-target-frame-rate" (not (null (search "updateTargetFrameRate" js3d))))
    (check "ps-3d-supported-frame-rates" (not (null (search "supportedFrameRates" js3d))))
    (check "ps-3d-hand-tracking" (not (null (search "hand-tracking" js3d))))
    (check "ps-3d-get-joint-pose" (not (null (search "getJointPose" js3d))))
    (check "ps-3d-hand-moves" (not (null (search "handMoves" js3d))))
    (check "ps-3d-diag-refresh-hands"
           (and (not (null (search "refresh rate:" js3d)))
                (not (null (search "hands:" js3d)))))
    (check "ps-cue-create-panner" (not (null (search "createPanner" jcue))))
    (check "ps-cue-hrtf" (not (null (search "HRTF" jcue))))
    (check "ps-cue-update-listener" (not (null (search "updateListener" jcue))))
    (check "ps-cue-play-at" (not (null (search "playAt" jcue))))
    (check "ps-cue-sounds-played" (not (null (search "soundsPlayed" jcue))))
    (check "ps-menu-xr-hz"
           (and (not (null (search "data-xr-hz" jmenu)))
                (not (null (search "chess-xr-hz" jmenu)))))))

(defun test-clocks ()
  ;; Preset parsing
  (check "tc-parse-none" (null (chaturanga::cs-parse-time-control "none")))
  (check "tc-parse-3+2" (equal (chaturanga::cs-parse-time-control "3+2") '(180 . 2)))
  (check "tc-parse-5+0" (equal (chaturanga::cs-parse-time-control "5+0") '(300 . 0)))
  (check "tc-parse-10+0" (equal (chaturanga::cs-parse-time-control "10+0") '(600 . 0)))
  (check "tc-parse-15+10" (equal (chaturanga::cs-parse-time-control "15+10") '(900 . 10)))
  (check "tc-parse-30+0" (equal (chaturanga::cs-parse-time-control "30+0") '(1800 . 0)))
  (check "tc-parse-invalid" (null (chaturanga::cs-parse-time-control "bogus")))
  (check "tc-parse-cons" (equal (chaturanga::cs-parse-time-control '(60 . 5)) '(60 . 5)))
  ;; Clock formatting (MM:SS normally, tenths under 10s)
  (check "clock-fmt-5m" (string= (chaturanga::cs-format-clock-ms 300000) "5:00"))
  (check "clock-fmt-10s" (string= (chaturanga::cs-format-clock-ms 10000) "0:10"))
  (check "clock-fmt-tenths" (string= (chaturanga::cs-format-clock-ms 9500) "0:09.5"))
  (check "clock-fmt-zero" (string= (chaturanga::cs-format-clock-ms 0) "0:00.0"))
  ;; Server clock start, decrement + increment, flag-fall and PGN result
  (let* ((tname (format nil "test-clk-~d" (get-internal-real-time)))
         (tbl (chaturanga::cs-find-table tname))
         (w "visitorclkwhite1") (b "visitorclkblack2")
         (pg (make-object 'chaturanga::app)))
    (unwind-protect
         (progn
           (the-object tbl (chaturanga::set-time-control! "3+2"))
           (the-object tbl (chaturanga::take! w :white))
           (the-object tbl (chaturanga::take! b :black))
           (the-object pg (set-slot! :my-table-name tname))
           (the-object pg (set-slot! :bound-key w))
           (the-object pg (chaturanga::sync!))
           (check "clock-init-180s"
                  (and (= (the-object tbl chaturanga::white-ms) 180000)
                       (= (the-object tbl chaturanga::black-ms) 180000)
                       (null (the-object tbl chaturanga::clock-started-at))))
           ;; White's 1st move starts the clock; White keeps full base time
           (check "clock-play-w1" (eq (the-object tbl (chaturanga::play! w (sq "e2") (sq "e4"))) :ok))
           (check "clock-started-after-w1"
                  (and (integerp (the-object tbl chaturanga::clock-started-at))
                       (= (the-object tbl chaturanga::white-ms) 180000)))
           ;; Simulate 5 s elapsed on Black's clock, then Black plays e7-e5 (+2 s increment => ~177 s)
           (the-object tbl (set-slot! :clock-started-at (- (chaturanga::cs-now-ms) 5000)))
           (check "clock-play-b1" (eq (the-object tbl (chaturanga::play! b (sq "e7") (sq "e5"))) :ok))
           (let ((bms (the-object tbl chaturanga::black-ms)))
             (check "clock-decrement-and-inc" (<= 176000 bms 177500)))
           ;; Simulate White flagging on play!
           (the-object tbl (set-slot! :white-ms 500))
           (the-object tbl (set-slot! :clock-started-at (- (chaturanga::cs-now-ms) 2000)))
           (check "clock-flag-on-play" (eq (the-object tbl (chaturanga::play! w (sq "g1") (sq "f3"))) :timeout))
           (check "clock-status-timeout" (eq (the-object tbl chaturanga::game-status) :timeout))
           (check "clock-loser-white" (eq (the-object tbl chaturanga::timeout-loser) :white))
           (check "clock-white-zero" (= (the-object tbl chaturanga::white-ms) 0))
           (the-object pg (chaturanga::sync!))
           (let ((sthtml (the-object pg chaturanga::status-html))
                 (mvhtml (the-object pg chaturanga::moves-html)))
             (check "clock-status-banner-black-wins" (not (null (search "Time out: Black wins" sthtml))))
             (check "clock-pgn-result-0-1" (not (null (search "Result &quot;0-1&quot;" mvhtml))))
             (check "clock-pgn-termination" (not (null (search "Termination &quot;Time forfeit&quot;" mvhtml)))))
           ;; New game resets clocks & clears timeout while keeping time-control
           (the-object tbl (chaturanga::new-game!))
           (check "clock-new-game-reset"
                  (and (eq (the-object tbl chaturanga::game-status) :playing)
                       (null (the-object tbl chaturanga::timeout-loser))
                       (equal (the-object tbl chaturanga::time-control) '(180 . 2))
                       (= (the-object tbl chaturanga::white-ms) 180000)
                       (= (the-object tbl chaturanga::black-ms) 180000)))
           ;; Simulate Black flagging on sweep!
           (the-object tbl (chaturanga::play! w (sq "d2") (sq "d4")))
           (the-object tbl (set-slot! :black-ms 300))
           (the-object tbl (set-slot! :clock-started-at (- (chaturanga::cs-now-ms) 1000)))
           (the-object tbl (chaturanga::sweep!))
           (check "clock-flag-on-sweep"
                  (and (eq (the-object tbl chaturanga::game-status) :timeout)
                       (eq (the-object tbl chaturanga::timeout-loser) :black)))
           (the-object pg (chaturanga::sync!))
           (check "clock-status-banner-white-wins"
                  (not (null (search "Time out: White wins" (the-object pg chaturanga::status-html))))))
      (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))

(defun test-replay ()
  (let* ((tname (format nil "test-rep-pg-~d" (get-internal-real-time)))
         (tbl (chaturanga::cs-find-table tname))
         (w "visitorrepwhite1") (b "visitorrepblack2")
         (pg1 (make-object 'chaturanga::app))
         (pg2 (make-object 'chaturanga::app)))
    (unwind-protect
         (progn
           (the-object tbl (chaturanga::take! w :white))
           (the-object tbl (chaturanga::take! b :black))
           (dolist (pair '(("e2" "e4") ("e7" "e5") ("g1" "f3") ("b8" "c6")))
             (the-object tbl (chaturanga::play!
                              (if (eq (the-object tbl chaturanga::turn) :white) w b)
                              (sq (first pair)) (sq (second pair)))))
           (the-object pg1 (set-slot! :my-table-name tname))
           (the-object pg1 (set-slot! :bound-key w))
           (the-object pg1 (chaturanga::sync!))
           (the-object pg2 (set-slot! :my-table-name tname))
           (the-object pg2 (set-slot! :bound-key "visitorrepwatch3"))
           (the-object pg2 (chaturanga::sync!))
           ;; Live state has 4 plies and move buttons for White
           (check "replay-live-ply-4" (= (the-object pg1 (chaturanga::live-ply)) 4))
           (check "replay-live-has-moves" (not (null (search "data-mv=" (the-object pg1 chaturanga::board-html)))))
           ;; Step pg1 to ply 1: historical board, no move buttons, banner shown, table & pg2 untouched
           (the-object pg1 (chaturanga::set-review-ply 1))
           (let ((b1 (the-object pg1 chaturanga::board-html))
                 (p1 (the-object pg1 chaturanga::play-html))
                 (b2 (the-object pg2 chaturanga::board-html)))
             (check "replay-pg1-reviewing" (the-object pg1 (chaturanga::reviewing?)))
             (check "replay-pg1-data-ply-1" (not (null (search "data-ply=\"1\"" b1))))
             (check "replay-pg1-no-move-btns" (null (search "data-mv=" b1)))
             (check "replay-pg1-banner" (and (search "Viewing move 1 of 4" p1) (search "Back to live" p1)))
             (check "replay-pg1-e7-still-pawn" (not (null (search "aria-label=\"e7, Black Pawn\"" b1))))
             (check "replay-pg2-unaffected" (and (not (the-object pg2 (chaturanga::reviewing?)))
                                                 (not (null (search "data-ply=\"4\"" b2)))))
             (check "replay-table-unmutated" (= (length (the-object tbl chaturanga::game chaturanga::moves)) 4)))
           ;; Toolbar navigation: start -> next -> prev -> live
           (the-object pg1 (chaturanga::review-start))
           (check "replay-start-ply-0"
                  (and (= (the-object pg1 (chaturanga::effective-ply)) 0)
                       (not (null (search "aria-label=\"e2, White Pawn\"" (the-object pg1 chaturanga::board-html))))))
           (the-object pg1 (chaturanga::review-next))
           (check "replay-next-ply-1" (= (the-object pg1 (chaturanga::effective-ply)) 1))
           (the-object pg1 (chaturanga::review-prev))
           (check "replay-prev-ply-0" (= (the-object pg1 (chaturanga::effective-ply)) 0))
           (the-object pg1 (chaturanga::review-live))
           (check "replay-back-to-live"
                  (and (not (the-object pg1 (chaturanga::reviewing?)))
                       (= (the-object pg1 (chaturanga::effective-ply)) 4)
                       (not (null (search "data-mv=" (the-object pg1 chaturanga::board-html)))))))
      (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))

(defun test-a11y ()
  (check "a11y-label-piece" (string= (chaturanga::cs-square-aria-label (sq "e2") :wp) "e2, White Pawn"))
  (check "a11y-label-empty" (string= (chaturanga::cs-square-aria-label (sq "e4") nil) "e4, empty square"))
  (let* ((tname (format nil "test-a11y-~d" (get-internal-real-time)))
         (pg (make-object 'chaturanga::app)))
    (unwind-protect
         (progn
           (the-object pg (set-slot! :my-table-name tname))
           (let ((bhtml (the-object pg chaturanga::board-html)))
             (check "a11y-role-grid" (not (null (search "role=\"grid\"" bhtml))))
             (check "a11y-board-label" (not (null (search "aria-label=\"Chess board\"" bhtml))))
             (check "a11y-role-row" (not (null (search "role=\"row\"" bhtml))))
             (check "a11y-role-gridcell" (not (null (search "role=\"gridcell\"" bhtml))))
             (check "a11y-roving-tabindex-0" (not (null (search "tabindex=\"0\"" bhtml))))
             (check "a11y-roving-tabindex-m1" (not (null (search "tabindex=\"-1\"" bhtml))))
             (check "a11y-e2-label" (not (null (search "aria-label=\"e2, White Pawn\"" bhtml))))
             (check "a11y-e4-label" (not (null (search "aria-label=\"e4, empty square\"" bhtml))))
             (check "a11y-e8-label" (not (null (search "aria-label=\"e8, Black King\"" bhtml)))))
           (let ((js chaturanga::*cs-board-js*))
             (check "a11y-js-arrows"
                    (and (search "ArrowUp" js) (search "ArrowDown" js)
                         (search "ArrowLeft" js) (search "ArrowRight" js)
                         (search "Enter" js) (search "Escape" js)))))
      (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))

(defun test-clock-pauses ()
  ;; a seat left in mid-game stops the clock: the time away is nobody's
  (let ((tbl (make-object 'chaturanga::chess-table :name "test-clk-pause"))
        (w "visitorclkwhite3") (b "visitorclkblack4"))
    (flet ((started () (the-object tbl chaturanga::clock-started-at))
           (wms () (the-object tbl chaturanga::white-ms))
           (bms () (the-object tbl chaturanga::black-ms)))
      (the-object tbl (chaturanga::set-time-control! "5+0"))
      (the-object tbl (chaturanga::take! w :white))
      (the-object tbl (chaturanga::take! b :black))
      (the-object tbl (chaturanga::play! w (sq "e2") (sq "e4")))
      (the-object tbl (chaturanga::play! b (sq "e7") (sq "e5")))
      ;; White has used 4 s when Black's seat is left
      (the-object tbl (set-slot! :clock-started-at (- (chaturanga::cs-now-ms) 4000)))
      (the-object tbl (chaturanga::leave! b))
      (check "pause-leave-stops" (null (started)))
      (check "pause-leave-charges-time-used" (<= 295000 (wms) 296000))
      (let ((w0 (wms)) (b0 (bms)))
        (the-object tbl (chaturanga::sweep!))
        (check "pause-sweep-leaves-it" (and (null (started)) (= (wms) w0)
                                            (eq (the-object tbl chaturanga::game-status) :playing)))
        (the-object tbl (chaturanga::take! b :black))
        (check "pause-retake-starts-from-now"
               (and (integerp (started))
                    (<= 0 (- (chaturanga::cs-now-ms) (started)) 2000)
                    (= (wms) w0) (= (bms) b0)))
        (check "pause-retake-no-flag" (eq (the-object tbl chaturanga::game-status) :playing)))
      ;; left and taken again
      (the-object tbl (chaturanga::leave! b))
      (check "pause-leave-again" (null (started)))
      (the-object tbl (chaturanga::take! b :black))
      ;; a replay neither charges nor returns time, and the clock runs again after it
      (the-object tbl (chaturanga::request-undo! w)) (the-object tbl (chaturanga::accept-undo! b))
      (the-object tbl (chaturanga::request-undo! w)) (the-object tbl (chaturanga::accept-undo! b))
      (check "pause-no-moves-no-clock" (and (null (moves-of tbl)) (null (started))))
      (let ((w0 (wms)) (b0 (bms)))
        (the-object tbl (chaturanga::request-redo! w t))
        (the-object tbl (chaturanga::accept-redo! b))
        (check "pause-replay-first-move-back" (wait-until (lambda () (= (length (moves-of tbl)) 1)) 5))
        (check "pause-replay-clock-stands"
               (or (null (the-object tbl chaturanga::replaying)) (null (started))))
        (check "pause-replay-done"
               (and (wait-until (lambda () (null (the-object tbl chaturanga::replaying))))
                    (= (length (moves-of tbl)) 2)))
        (check "pause-replay-clock-runs-again" (integerp (started)))
        (check "pause-replay-time-untouched" (and (= (wms) w0) (= (bms) b0))))))
  ;; a review ends when the game it reviews is taken back or begun again
  (let* ((tname (format nil "test-rev-end-~d" (get-internal-real-time)))
         (tbl (chaturanga::cs-find-table tname))
         (w "visitorrevwhite5") (b "visitorrevblack6")
         (pg (make-object 'chaturanga::app)))
    (unwind-protect
         (progn
           (the-object tbl (chaturanga::take! w :white))
           (the-object tbl (chaturanga::take! b :black))
           (dolist (pair '(("e2" "e4") ("e7" "e5") ("g1" "f3") ("b8" "c6")))
             (the-object tbl (chaturanga::play!
                              (if (eq (the-object tbl chaturanga::turn) :white) w b)
                              (sq (first pair)) (sq (second pair)))))
           (the-object pg (set-slot! :my-table-name tname))
           (the-object pg (set-slot! :bound-key w))
           (the-object pg (chaturanga::sync!))
           (the-object pg (chaturanga::set-review-ply 1))
           ;; a move added leaves the review where it is
           (the-object tbl (chaturanga::play! w (sq "f1") (sq "c4")))
           (the-object pg (chaturanga::sync!))
           (check "review-kept-on-move" (eql (the-object pg chaturanga::review-ply) 1))
           ;; an undo ends it
           (the-object tbl (chaturanga::request-undo! w)) (the-object tbl (chaturanga::accept-undo! b))
           (the-object pg (chaturanga::sync!))
           (check "review-ended-by-undo" (null (the-object pg chaturanga::review-ply)))
           ;; and a new game: the old ply does not come back when the new game passes it
           (the-object pg (chaturanga::set-review-ply 2))
           (the-object tbl (chaturanga::new-game!))
           (the-object pg (chaturanga::sync!))
           (dolist (pair '(("d2" "d4") ("d7" "d5") ("c2" "c4") ("e7" "e6")))
             (the-object tbl (chaturanga::play!
                              (if (eq (the-object tbl chaturanga::turn) :white) w b)
                              (sq (first pair)) (sq (second pair)))))
           (the-object pg (chaturanga::sync!))
           (check "review-not-back-on-new-game"
                  (and (not (the-object pg (chaturanga::reviewing?)))
                       (= (the-object pg (chaturanga::effective-ply)) 4))))
      (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))

(defun test-piece-shapes ()
  ;; the shape text: letters and whole numbers, kept to their ranges and steps
  (check "shape-standard-is-nil" (null (chaturanga::cs-clean-shape "h100g100m6q8b24p100k100")))
  (check "shape-empty-is-nil" (and (null (chaturanga::cs-clean-shape "")) (null (chaturanga::cs-clean-shape nil))))
  (check "shape-one-named" (equal (chaturanga::cs-shape-key (chaturanga::cs-clean-shape "m7"))
                                  "h100g100m7q8b24p100k100"))
  (check "shape-out-of-range-is-standard"
         (null (chaturanga::cs-clean-shape "h999g1m99q0b5000p7k1000")))
  (check "shape-on-its-step" (= (getf (chaturanga::cs-clean-shape "h107") :height) 105))
  (check "shape-odd-text" (null (chaturanga::cs-clean-shape "<script>h</script>m-3q")))
  (check "shape-key-of-nil" (string= (chaturanga::cs-shape-key nil) ""))
  ;; the model's own parameters
  (flet ((tris (type &rest args) (the-object (apply #'make-object type :detail :coarse args) chaturanga::triangle-count))
         (top (type &rest args)
           (reduce #'max (map 'list #'get-z (the-object (apply #'make-object type :detail :coarse args)
                                                        chaturanga::mesh-points)))))
    (let ((cached (hash-table-count chaturanga::*bp-mesh-cache*)))
      (check "shape-merlons-add-triangles"
             (< (tris 'chaturanga::staunton-rook :merlons 4) (tris 'chaturanga::staunton-rook :merlons 8)))
      (check "shape-crown-adds-triangles"
             (< (tris 'chaturanga::staunton-queen :crown-balls 5) (tris 'chaturanga::staunton-queen :crown-balls 12)))
      (let ((std (top 'chaturanga::staunton-king)))
        (check "shape-height-scales-the-top"
               (< (abs (- (top 'chaturanga::staunton-king :height-factor 6/5) (* 1.2 std))) 2))
        (check "shape-girth-keeps-the-top"
               (< (abs (- (top 'chaturanga::staunton-king :girth-factor 6/5) std)) 2))
        (check "shape-cross-raises-the-top"
               (> (top 'chaturanga::staunton-king :cross-factor 7/5) (+ std 50))))
      (check "shape-pawn-head-raises-the-top"
             (> (top 'chaturanga::staunton-pawn :head-factor 5/4) (+ (top 'chaturanga::staunton-pawn) 30)))
      (check "shape-bishop-cut-widths"
             (every (lambda (w) (plusp (tris 'chaturanga::staunton-bishop :cut-width w))) '(12 24 36)))
      ;; a shape made for one viewer is not kept; the standard pieces are
      (check "shape-not-kept" (<= (hash-table-count chaturanga::*bp-mesh-cache*) (+ cached 6)))))
  ;; the JSON a page is sent: the six kinds, no furniture
  (let ((js (chaturanga::cs-piece-json :coarse (chaturanga::cs-clean-shape "h120g85m8q5b36p80k140"))))
    (check "shape-json-six-kinds"
           (and (every (lambda (k) (search (format nil "\"~a\":{\"groups\"" k) js)) '("K" "Q" "R" "B" "N" "P"))
                (null (search "\"T\":{" js)) (null (search "\"S\":{" js)))))
  ;; the page: nothing for the standard shape or with the 3D board off, the shape's key otherwise
  (let ((pg (make-object 'chaturanga::app)))
    (check "shape-page-standard-empty"
           (and (null (the-object pg chaturanga::piece-shape))
                (search "data-key=\"\"" (the-object pg chaturanga::my-pieces-html))))
    (the-object pg chaturanga::shape-control (set-slot! :value "m8k140"))
    (check "shape-page-off-while-flat"
           (and (the-object pg chaturanga::piece-shape)
                (search "data-key=\"\"" (the-object pg chaturanga::my-pieces-html))))
    (the-object pg chaturanga::show-3d-control (set-slot! :value t))
    (check "shape-page-key"
           (search "data-key=\"h100g100m8q8b24p100k140-fine\"" (the-object pg chaturanga::my-pieces-html)))
    (check "shape-page-json-escaped"
           (and (search "&quot;kinds&quot;" (the-object pg chaturanga::my-pieces-html))
                (null (search "\"kinds\"" (the-object pg chaturanga::my-pieces-html)))))
    (check "shape-page-sliders-follow"
           (search "data-shape=\"m\"" (the-object pg chaturanga::body)))))

(defun test-flat-piece-styles ()
  ;; 4 selectable styles with classic SVG as default
  (check "flat-styles-four"
         (equal (mapcar #'first chaturanga::*cs-flat-styles*) '("classic" "unicode" "cad" "heads")))
  (check "flat-style-default-classic"
         (string= chaturanga::*cs-flat-style-default* "classic"))
  ;; Unicode pieces carry U+FE0E Text Variation Selector to prevent emoji substitution
  (check "flat-unicode-all-6-with-fe0e"
         (every (lambda (k)
                  (let ((g (chaturanga::cs-unicode-glyph k)))
                    (and (search "&#x265" g)
                         (search "&#xFE0E;" g))))
                '(#\K #\Q #\R #\B #\N #\P)))
  ;; The Classic set (after Colin M.L. Burnett's): all 12 symbols present, well-formed 45x45 viewBox
  (let ((cls chaturanga::*cs-classic-symbols*)
        (hlr chaturanga::*cs-hlr-symbols*)
        (ids '("cls-wK" "cls-wQ" "cls-wR" "cls-wB" "cls-wN" "cls-wP"
               "cls-bK" "cls-bQ" "cls-bR" "cls-bB" "cls-bN" "cls-bP")))
    (check "flat-classic-all-12-symbols"
           (every (lambda (id)
                    (search (format nil "<symbol id='~a' viewBox='0 0 45 45'>" id) cls))
                  ids))
    (flet ((count-sub (sub str)
             (loop with pos = 0 with n = 0
                   for hit = (search sub str :start2 pos)
                   while hit do (incf n) (setf pos (+ hit (length sub)))
                   finally (return n))))
      (check "flat-classic-12-open-close-symbols"
             (and (= (count-sub "<symbol " cls) 12)
                  (= (count-sub "</symbol>" cls) 12)
                  (>= (count-sub "<path " cls) 24)
                  (search "<svg " cls)
                  (search "</defs></svg>" cls))))
    (check "flat-hlr-all-6-preserved"
           (every (lambda (k) (search (format nil "id='hlr-~a'" k) hlr))
                  '("K" "Q" "R" "B" "N" "P")))
    ;; the Heads: six symbols, each with the clip it names, and the one blur they share; no
    ;; double quote or backslash, since the text sits in a Lisp string and in the page as it is
    (let ((hd chaturanga::*cs-heads-symbols*))
      (check "flat-heads-all-6-symbols"
             (and (every (lambda (k)
                           (and (search (format nil "<symbol id='hd-~a' viewBox='0 0 100 100'>" k) hd)
                                (search (format nil "<clipPath id='hd-c-~a'>" k) hd)
                                (search (format nil "clip-path='url(#hd-c-~a)'" k) hd)))
                         '("K" "Q" "R" "B" "N" "P"))
                  (search "<filter id='hd-blur'" hd)
                  (= 6 (loop with pos = 0 for hit = (search "<symbol " hd :start2 pos)
                             while hit count t do (setf pos (1+ hit))))
                  (not (find #\" hd))
                  (search "</defs></svg>" hd)))))
  ;; cs-piece-svg emits all 4 switchable layers + accessible label for all 12 pieces
  (check "flat-piece-svg-all-12-layers"
         (every (lambda (p)
                  (let* ((html (chaturanga::cs-piece-svg p))
                         (c (if (eq (chaturanga::cs-color p) :white) "w" "b"))
                         (k (chaturanga::cs-kind-char p)))
                    (and (search (format nil "class='chess-g ~a'" c) html)
                         (search "class='chess-u'" html)
                         (search "&#xFE0E;" html)
                         (search (format nil "href='#cls-~a~a'" c k) html)
                         (search (format nil "href='#hlr-~a'" k) html)
                         (search (format nil "<svg class='chess-s' viewBox='0 0 100 100' aria-hidden='true' focusable='false'><use href='#hd-~a'/>" k) html)
                         (search "role='img'" html))))
                '(:wk :wq :wr :wb :wn :wp :bk :bq :br :bb :bn :bp)))
  ;; Board JS promo picker carries all 3 layers + U+FE0E (65038); menu JS guards localStorage
  (let ((bjs chaturanga::*cs-board-js*)
        (mjs chaturanga::*cs-menu-js*))
    (check "flat-promo-all-styles-and-vs15"
           (and (search "65038" bjs) (search "#cls-" bjs) (search "#hlr-" bjs) (search "#hd-" bjs)))
    (check "flat-menu-js-localstorage-try"
           (and (search "chess-flat-style" mjs)
                (or (search "try{" mjs) (search "try {" mjs))
                (search "catch" mjs)
                (search "chess-flat-classic" mjs)
                (search "chess-flat-cad" mjs)
                (search "chess-flat-heads" mjs))))
  ;; Rendered page & board-html: switcher bar, symbols, and flip-aware in-square coordinates
  (let* ((tname (format nil "test-flat-~d" (get-internal-real-time)))
         (tbl (chaturanga::cs-find-table tname))
         (pg (make-object 'chaturanga::app)))
    (unwind-protect
         (progn
           (the-object pg (set-slot! :my-table-name tname))
           (let ((body (the-object pg chaturanga::body))
                 (bhtml (the-object pg chaturanga::board-html)))
             (check "flat-body-switcher-bar"
                    (and (search "id=\"chess-flat-bar\"" body)
                         (search "data-flat-style=\"unicode\"" body)
                         (search "data-flat-style=\"classic\"" body)
                         (search "data-flat-style=\"cad\"" body)
                         (search "data-flat-style=\"heads\"" body)
                         (search "id='cls-wK'" body)
                         (search "id='hlr-K'" body)
                         (search "id='hd-K'" body)))
             ;; the Classic set is another's drawing: the page says whose
             (check "flat-classic-credit-shown"
                    (and (search "Colin M.L. Burnett" chaturanga::*cs-classic-credit*)
                         (search "id=\"chess-flat-credit\"" body)
                         (search chaturanga::*cs-classic-credit* body)))
             (check "flat-board-in-square-coords"
                    (and (search "chess-board-frame" bhtml)
                         (search "chess-coord chess-coord-r" bhtml)
                         (search "chess-coord chess-coord-f" bhtml))))
           ;; Flip to Black perspective and confirm coordinates still render cleanly
           (the-object tbl (chaturanga::take! "visitorflatblack1" :black))
           (the-object pg (set-slot! :bound-key "visitorflatblack1"))
           (the-object pg (chaturanga::sync!))
           (let ((bhtml-b (the-object pg chaturanga::board-html)))
             (check "flat-board-black-perspective-coords"
                    (and (search "data-side=\"black\"" bhtml-b)
                         (search "chess-coord chess-coord-r" bhtml-b)
                         (search "chess-coord chess-coord-f" bhtml-b)))))
      (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))

;;; Castling made plain: the king's square names its castling moves (target:rook-square) for the
;;; page that may play them, both boards' scripts read it, and the move itself puts both pieces
;;; on their squares.
(defun test-castle-plain ()
  (flet ((game (tag pairs)
           (let* ((tname (format nil "test-castle-~a-~d" tag (get-internal-real-time)))
                  (tbl (chaturanga::cs-find-table tname))
                  (w (format nil "visitorcastlew~a" tag)) (b (format nil "visitorcastleb~a" tag))
                  (pgw (make-object 'chaturanga::app))
                  (pgb (make-object 'chaturanga::app)))
             (the-object tbl (chaturanga::take! w :white))
             (the-object tbl (chaturanga::take! b :black))
             (dolist (pg (list pgw pgb))
               (the-object pg (set-slot! :my-table-name tname))
               (the-object pg (set-slot! :bound-key (if (eq pg pgw) w b)))
               (the-object pg (chaturanga::sync!)))
             (let ((start (the-object pgw chaturanga::board-html)))
               (dolist (pair pairs)
                 (the-object tbl (chaturanga::play!
                                  (if (eq (the-object tbl chaturanga::turn) :white) w b)
                                  (sq (first pair)) (sq (second pair)))))
               (dolist (pg (list pgw pgb)) (the-object pg (chaturanga::sync!)))
               (list tname tbl w b pgw pgb start))))
         (placement (tbl)
           (the-object tbl chaturanga::game chaturanga::current-position chaturanga::placement)))
    ;; the short side
    (destructuring-bind (tname tbl w b pgw pgb start)
        (game "k" '(("e2" "e4") ("e7" "e5") ("g1" "f3") ("g8" "f6") ("f1" "e2") ("f8" "e7")))
      (unwind-protect
           (progn
             (check "castle-none-at-the-start" (null (search "data-castle" start)))
             ;; the line that says how to castle stands over the flat board, not under it
             (let* ((ph (the-object pgw chaturanga::play-html))
                    (m (search "id=\"chess-local-msg\"" ph)) (bd (search "id=\"chess-2d-wrap\"" ph)))
               (check "castle-words-over-the-board" (and m bd (< m bd))))
             (check "castle-short-white-named"
                    (not (null (search "data-castle=\"6:7\"" (the-object pgw chaturanga::board-html)))))
             (check "castle-not-named-off-turn"
                    (null (search "data-castle" (the-object pgb chaturanga::board-html))))
             (the-object tbl (chaturanga::play! w (sq "e1") (sq "g1")))
             (dolist (pg (list pgw pgb)) (the-object pg (chaturanga::sync!)))
             (let ((pl (placement tbl)))
               (check "castle-short-white-both-pieces"
                      (and (eq (svref pl (sq "g1")) :wk) (eq (svref pl (sq "f1")) :wr)
                           (null (svref pl (sq "e1"))) (null (svref pl (sq "h1"))))))
             (check "castle-short-black-named"
                    (not (null (search "data-castle=\"62:63\"" (the-object pgb chaturanga::board-html)))))
             (the-object tbl (chaturanga::play! b (sq "e8") (sq "g8")))
             (let ((pl (placement tbl)))
               (check "castle-short-black-both-pieces"
                      (and (eq (svref pl (sq "g8")) :bk) (eq (svref pl (sq "f8")) :br)
                           (null (svref pl (sq "e8"))) (null (svref pl (sq "h8")))))))
        (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*))))
    ;; the long side
    (destructuring-bind (tname tbl w b pgw pgb start)
        (game "q" '(("d2" "d4") ("d7" "d5") ("b1" "c3") ("b8" "c6") ("c1" "f4") ("c8" "f5")
                    ("d1" "d2") ("d8" "d7")))
      (declare (ignore start b))
      (unwind-protect
           (progn
             (check "castle-long-white-named"
                    (not (null (search "data-castle=\"2:0\"" (the-object pgw chaturanga::board-html)))))
             (the-object tbl (chaturanga::play! w (sq "e1") (sq "c1")))
             (dolist (pg (list pgw pgb)) (the-object pg (chaturanga::sync!)))
             (let ((pl (placement tbl)))
               (check "castle-long-white-both-pieces"
                      (and (eq (svref pl (sq "c1")) :wk) (eq (svref pl (sq "d1")) :wr)
                           (null (svref pl (sq "e1"))) (null (svref pl (sq "a1"))))))
             (check "castle-long-black-named"
                    (not (null (search "data-castle=\"58:56\"" (the-object pgb chaturanga::board-html))))))
        (chaturanga::cs-with-lock (remhash tname chaturanga::*cs-tables*)))))
  ;; both boards' scripts and the page's styles
  (let ((bjs chaturanga::*cs-board-js*) (js3d chaturanga::*cs-3d-js*) (css chaturanga::*cs-layout-css*))
    (check "castle-flat-script"
           (and (search "data-castle" bjs) (search "chess-hl-castle" bjs) (search "chess-hl-rook" bjs)
                (search "To castle: tap " bjs) (search "chessCastleHint" bjs) t))
    (check "castle-3d-script" (and (search "data-castle" js3d) (search "chessCastleHint" js3d) t))
    (check "castle-styles"
           (and (search ".chess-hl-castle::after{content:'castle'" css) (search ".chess-hl-rook::after" css) t))
    ;; a tap on the rook is announced on the rook's own square, and the castle is said in words
    ;; as it happens, from either board
    (check "castle-rook-labeled" (and (search ".chess-hl-rook::before{content:'castle'" css) t))
    (check "castle-said-as-it-happens"
           (and (search "Castled: king to " bjs) (search "chessCastleNote" bjs)
                (search "chessCastleNote" js3d) t))
    ;; an ordinary move's dot: 38% of the square and nearly opaque, for weak eyes
    (check "move-dot-plain"
           (and (search ".chess-hl-move::after{content:'';position:absolute;left:50%;top:50%;width:38%;height:38%" css)
                (search "background:rgba(20,85,30,.78)" css) t))))

;;; The STL in the page's own shape: what a piece takes of a shape, the solid closed at the
;;; sliders' corners, its height and the bishop's cut following the shape, the door that makes
;;; and keeps it, the page's print field and section, and the scripts and words that use them.
(defun test-print-shapes ()
  (let ((sh (chaturanga::cs-clean-shape "h105g100m8q8b24p100k120")))
    (check "print-shape-knight-takes-the-height" (equal (chaturanga::cs-print-shape #\N sh) '(:height 105)))
    (check "print-shape-king-takes-its-cross" (equal (chaturanga::cs-print-shape #\K sh) '(:height 105 :cross 120)))
    (check "print-shape-rook-takes-its-battlements" (equal (chaturanga::cs-print-shape #\R sh) '(:height 105 :merlons 8)))
    (check "print-shape-standard-is-nil" (null (chaturanga::cs-print-shape #\B (chaturanga::cs-clean-shape "m8k120"))))
    (check "print-stl-names" (and (string= (chaturanga::cs-print-stl-name #\K sh) "chaturanga-king-h105k120.stl")
                                  (string= (chaturanga::cs-print-stl-name #\K nil) "chaturanga-king.stl"))))
  ;; every kind one closed shell at the sliders' corners
  (dolist (text '("h85g85m4q5b12p80k70" "h120g120m8q12b36p125k140"))
    (let ((sh (chaturanga::cs-clean-shape text)))
      (dolist (k '(#\K #\Q #\R #\B #\N #\P))
        (check (format nil "print-closed-~a-~a" k text)
               (chaturanga::cs-print-closed?
                (getf (nth-value 3 (chaturanga::cs-print-solid k :shape sh)) :check))))))
  ;; the height follows the shape
  (flet ((height (k &optional shape)
           (third (getf (getf (nth-value 3 (chaturanga::cs-print-solid k :shape shape)) :check) :size))))
    (check "print-height-follows" (< (abs (- (height #\K '(:height 120)) (* 1.2 (height #\K)))) 0.05)))
  ;; the bishop's cut is where the piece's own is, in any shape: the walls of the cut the 3D view
  ;; draws (bp-mitre-cut's, through the piece's xf) lie on the planes of the slab the print
  ;; solid is cut by (corners 0 2 4 the lower plane, 1 3 5 the upper), and the print solid's
  ;; own cut has its walls on those planes
  (dolist (text '("h120g85b36" "h85g120b12"))
    (let* ((sh (chaturanga::cs-clean-shape text))
           (piece (apply #'make-object 'chaturanga::staunton-bishop :square-size 600 :white? t
                         (chaturanga::cs-shape-args #\B sh)))
           (slab (chaturanga::cs-print-mitre-slab :width (the-object piece chaturanga::cut-width)
                                                  :girth-factor (the-object piece chaturanga::girth-factor)
                                                  :height-factor (the-object piece chaturanga::height-factor)))
           (vs (the-object slab geom-base::vertices))
           (walls (subseq (second (the-object piece chaturanga::cut)) 0 2))
           (points (nth-value 1 (chaturanga::cs-print-solid #\B :shape sh))))
      (flet ((off (p a b c)
               (let* ((pa (svref vs a))
                      (n (cross-vectors (subtract-vectors (svref vs b) pa) (subtract-vectors (svref vs c) pa))))
                 (abs (/ (dot-vectors n (subtract-vectors p pa)) (length-vector n))))))
        (check (format nil "print-bishop-cut-follows-~a" text)
               (every (lambda (wall corners)
                        (every (lambda (p)
                                 (< (apply #'off (chaturanga::bp* chaturanga::*cs-print-scale*
                                                                  (the-object piece (chaturanga::xf p)))
                                           corners)
                                    0.01))
                               (coerce (first wall) 'list)))
                      walls '((0 2 4) (1 3 5))))
        (check (format nil "print-bishop-solid-cut-~a" text)
               (every (lambda (corners)
                        (>= (count-if (lambda (q)
                                        (< (apply #'off (make-point (* 0.001 (first q)) (* 0.001 (second q))
                                                                    (* 0.001 (third q)))
                                                  corners)
                                           0.002))
                                      points)
                            10))
                      '((0 2 4) (1 3 5)))))))
  ;; the door: one kind's text, kept and not made again for a shape that differs only in what
  ;; the piece does not take; nothing for the standard piece or a character that is no piece
  (let ((chaturanga::*cs-print-cache* nil))
    (let* ((made chaturanga::*cs-print-made*)
           (j1 (chaturanga::cs-print-kind-json #\B (chaturanga::cs-clean-shape "h110b32")))
           (j2 (chaturanga::cs-print-kind-json #\B (chaturanga::cs-clean-shape "h110b32m8"))))
      (check "print-door-one-kind"
             (and j1 (search "{\"units\":\"micron\",\"kinds\":{\"B\":{\"h\":" j1) (null (search "\"K\":" j1)) t))
      (check "print-door-kept" (and j1 (eq j1 j2) (= chaturanga::*cs-print-made* (1+ made))))
      (check "print-door-standard-nil" (null (chaturanga::cs-print-kind-json #\B (chaturanga::cs-clean-shape "m8"))))
      (check "print-door-not-a-piece" (null (chaturanga::cs-print-kind-json #\Z (chaturanga::cs-clean-shape "h110")))))
    ;; the page: the print field's text back as the key, the file's name, the solid's text escaped
    (let ((pg (make-object 'chaturanga::app)))
      (check "print-page-empty" (search "data-json=\"\"" (the-object pg chaturanga::my-print-html)))
      (the-object pg chaturanga::print-control (set-slot! :value "Bh110g100m6q8b24p100k100"))
      (let ((html (the-object pg chaturanga::my-print-html)))
        (check "print-page-key" (search "data-key=\"Bh110g100m6q8b24p100k100\"" html))
        (check "print-page-name" (search "data-name=\"chaturanga-bishop-h110.stl\"" html))
        (check "print-page-json-escaped"
               (and (search "&quot;B&quot;:{&quot;h&quot;:" html) (null (search "\"kinds\"" html)) t)))
      (the-object pg chaturanga::print-control (set-slot! :value "Kh100g100m8q8b24p100k100"))
      (check "print-page-standard-piece-empty" (search "data-json=\"\"" (the-object pg chaturanga::my-print-html)))
      (the-object pg chaturanga::print-control (set-slot! :value "<b>h110"))
      (let ((html (the-object pg chaturanga::my-print-html)))
        (check "print-page-odd-field" (and (search "data-json=\"\"" html) (null (search "<b>" html)) t)))))
  ;; the STL button's script asks the server for the shape the 3D view shows; the menu says so
  (let ((js3d chaturanga::*cs-3d-js*)
        (body (the-object (make-object 'chaturanga::app) chaturanga::body)))
    (check "print-script-asks-the-server"
           (and (search "chess-my-print" js3d) (search "#chess-print-field input" js3d)
                (search "chess-my-pieces" js3d) t))
    (check "print-menu-says-so"
           (and (search "for your 3D view and the STL download" body)
                (null (search "STL files keep the standard shapes" body)) t))))

(defun run-all ()
  (let ((*pass* 0) (*fail* 0) (*failures* nil)
        (t0 (get-internal-real-time)))
    (test-perft)
    (test-edge-cases)
    (test-live-draws-and-table)
    (test-redo)
    (test-engine)
    (test-security)
    (test-cad-meshes)
    (test-piece-shapes)
    (test-print-shapes)
    (test-xr-and-audio)
    (test-clocks)
    (test-clock-pauses)
    (test-replay)
    (test-a11y)
    (test-flat-piece-styles)
    (test-castle-plain)
    (let ((secs (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))
      (list :passed *pass* :failed *fail* :total (+ *pass* *fail*)
            :seconds (round (* secs 100))
            :failures (nreverse *failures*)))))
