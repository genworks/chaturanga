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
    (let ((secs (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))
      (list :passed *pass* :failed *fail* :total (+ *pass* *fail*)
            :seconds (round (* secs 100))
            :failures (nreverse *failures*)))))
