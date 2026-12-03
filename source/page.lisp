;;; page.lisp -- the page's parts: the landing, the Games list, the bar, the menu, the check cue, and the page's script.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

(defparameter *cs-btn* "padding:10px 16px;min-height:44px;font-size:15px;background:#2563eb;color:#fff;border-radius:8px;border:0;cursor:pointer;margin-right:8px"
  "The page's buttons: 44 px tall at least, a finger's width on a phone.")

(defvar *cs-names* (make-hash-table :test 'equal))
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

(defun cs-holder-name (key) (and key (cs-with-lock (gethash key *cs-names*))))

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
player, beside Watch (the user, 2026-11-28: 'Also open seats').")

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
                         :resigned-by (the-object tbl resigned-by)
                         :timeout-loser (the-object tbl timeout-loser)
                         :time-control (the-object tbl time-control)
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

(defparameter *cs-sky-thumbs* *sky-thumbs-file-name*
  "One strip of the skies' thumbnails (public-21; the sky-textures library's), 160 x 100 px
each in *cs-skies* order (the passthrough choice has none), for the menu's sky tiles; shown at
96 x 60.")

(defparameter *cs-menu-icon*
  "<svg width=\"24\" height=\"24\" viewBox=\"0 0 24 24\" aria-hidden=\"true\"><g fill=\"currentColor\"><rect x=\"3\" y=\"5\" width=\"4.5\" height=\"3\"/><rect x=\"12\" y=\"5\" width=\"4.5\" height=\"3\"/><rect x=\"7.5\" y=\"10.5\" width=\"4.5\" height=\"3\"/><rect x=\"16.5\" y=\"10.5\" width=\"4.5\" height=\"3\"/><rect x=\"3\" y=\"16\" width=\"4.5\" height=\"3\"/><rect x=\"12\" y=\"16\" width=\"4.5\" height=\"3\"/></g><g fill=\"none\" stroke=\"currentColor\" stroke-width=\"1\"><rect x=\"3\" y=\"5\" width=\"18\" height=\"3\"/><rect x=\"3\" y=\"10.5\" width=\"18\" height=\"3\"/><rect x=\"3\" y=\"16\" width=\"18\" height=\"3\"/></g></svg>"
  "The menu button's icon (public-21): three ranks of a board, which also read as a menu's bars.")

(defparameter *cs-layout-css*
  ":root{--sq:min(11.5vw,max(64px,calc((100vh - 150px)/8.4)))}
@media (min-width:900px){:root{--sq:max(64px,min(calc((100vw - 420px)/8.6),calc((100vh - 200px)/8.4)))}.chess-wrap{max-width:max(64rem,calc(var(--sq)*8.6 + 360px)) !important}}
.chess-board-frame{display:inline-block;border:2px solid #7c5c3e;border-radius:6px;overflow:hidden;box-shadow:0 4px 16px rgba(0,0,0,.16);line-height:0}
.chess-board{border-collapse:collapse;border-spacing:0;touch-action:none;user-select:none;-webkit-user-select:none}
.chess-board td[data-sq]{position:relative;width:var(--sq);height:var(--sq);padding:0;text-align:center;vertical-align:middle;line-height:1}
.chess-coord{position:absolute;font-family:system-ui,-apple-system,sans-serif;font-size:clamp(12px,calc(var(--sq)*.165),13px);font-weight:700;line-height:1;pointer-events:none;user-select:none;z-index:2}
.chess-coord-r{top:2px;left:3px}
.chess-coord-f{bottom:1px;right:3px}
.chess-sq-l .chess-coord{color:#8c6239}
.chess-sq-d .chess-coord{color:#f5e4c8}
.chess-board td.chess-hl-sel::before{content:'';position:absolute;inset:0;background:rgba(246,232,76,.56);pointer-events:none;z-index:0}
.chess-board td.chess-hl-move::after{content:'';position:absolute;left:50%;top:50%;width:38%;height:38%;transform:translate(-50%,-50%);border-radius:50%;background:rgba(20,85,30,.78);box-shadow:0 0 0 max(2px,calc(var(--sq)*.035)) rgba(255,255,255,.8);pointer-events:none;z-index:2;transition:transform .1s}
.chess-board td.chess-hl-move:hover::after{transform:translate(-50%,-50%) scale(1.18);background:rgba(20,85,30,.9)}
.chess-board td.chess-hl-cap::after{content:'';position:absolute;inset:4%;border-radius:50%;box-sizing:border-box;border:max(5px,calc(var(--sq)*.1)) solid rgba(20,85,30,.8);box-shadow:0 0 0 max(2px,calc(var(--sq)*.03)) rgba(255,255,255,.75);pointer-events:none;z-index:2}
.chess-board td.chess-hl-cap:hover::after{border-color:rgba(185,28,28,.65)}
.chess-board td.chess-hl-castle::after{content:'castle';position:absolute;inset:2%;letter-spacing:-.04em;box-sizing:border-box;display:flex;align-items:center;justify-content:center;border-radius:14%;border:max(3px,calc(var(--sq)*.06)) solid #1d4ed8;background:rgba(255,255,255,.86);color:#1e3a8a;font-family:system-ui,-apple-system,sans-serif;font-size:clamp(12px,calc(var(--sq)*.2),32px);font-weight:700;line-height:1;pointer-events:none;z-index:2}
.chess-board td.chess-hl-rook::after{content:'';position:absolute;inset:2%;box-sizing:border-box;border-radius:14%;border:max(3px,calc(var(--sq)*.07)) dashed #1d4ed8;pointer-events:none;z-index:2}
.chess-board td.chess-hl-rook::before{content:'castle';position:absolute;left:50%;top:3%;transform:translateX(-50%);padding:.1em .3em;border-radius:.3em;background:#1d4ed8;color:#fff;font-family:system-ui,-apple-system,sans-serif;font-size:clamp(12px,calc(var(--sq)*.18),28px);font-weight:700;line-height:1.1;pointer-events:none;z-index:3}
#chess-local-msg{font-size:max(16px,calc(var(--sq)*.26));line-height:1.25;min-height:2.5em;max-width:calc(var(--sq)*8 + 4px);box-sizing:border-box}
@media (max-width:899px){#chess-local-msg{margin-left:auto !important;margin-right:auto !important}}
.chess-g{display:inline-flex;align-items:center;justify-content:center;width:var(--sq);height:var(--sq);font-size:calc(var(--sq)*.82);margin:0 auto;position:relative;z-index:1;line-height:1;pointer-events:none;overflow:visible}
.chess-board td[data-sq]>.chess-g{vertical-align:top}
.chess-g .chess-u{display:none;font-size:1em;line-height:1;font-family:'DejaVu Sans','Noto Sans Symbols 2','Segoe UI Symbol','Apple Symbols','FreeSerif',serif;font-variant-emoji:text;user-select:none}
.chess-g.w .chess-u{color:#fffdf8;-webkit-text-stroke:.065em #181411;paint-order:stroke fill;filter:drop-shadow(0 1.5px 1.6px rgba(0,0,0,.35))}
.chess-g.b .chess-u{color:#181411;-webkit-text-stroke:.035em rgba(255,248,236,.58);paint-order:stroke fill;filter:drop-shadow(0 1.2px 1.5px rgba(0,0,0,.32))}
.chess-g .chess-c{display:block;width:88%;height:88%;overflow:visible}
.chess-g.w .chess-c{filter:drop-shadow(0 1.5px 1.6px rgba(0,0,0,.28))}
.chess-g.b .chess-c{filter:drop-shadow(0 0 .9px rgba(255,248,236,.52)) drop-shadow(0 1.5px 1.8px rgba(0,0,0,.34))}
.chess-g .chess-h{display:none;width:100%;height:100%;overflow:visible}
body.chess-flat-unicode .chess-g .chess-c{display:none}
body.chess-flat-unicode .chess-g .chess-u{display:block}
body.chess-flat-cad .chess-g .chess-c{display:none}
body.chess-flat-cad .chess-g .chess-h{display:block}
.chess-g .chess-s{display:none;width:100%;height:100%;overflow:visible}
body.chess-flat-heads .chess-g .chess-c{display:none}
body.chess-flat-heads .chess-g .chess-s{display:block}
.chess-g.w{--hf:#f0ece3;--h1:#c2bcb0;--h2:#8f897d;--hh:#fff;--ho:#141414}
.chess-g.b{--hf:#4b4743;--h1:#2a2826;--h2:#0e0d0d;--hh:#9a948a;--ho:#080808}
.chess-g.w{--pf:#fff;--po:#111;--pl:#111;--pw:.9px;--plw:.9px}
.chess-g.b{--pf:#2b2b2b;--po:#111;--pl:#e8e8e8;--pw:.9px;--plw:.72px}
.chess-flat-bar{display:flex;align-items:center;justify-content:space-between;gap:8px;flex-wrap:wrap;max-width:calc(var(--sq)*8 + 4px);margin:0 0 8px}
@media (max-width:899px){.chess-flat-bar{margin:0 auto 8px}#chess-2d-wrap{text-align:center}}
.chess-flat-credit{font-size:12px;color:#6b7280;margin:-4px 0 8px;line-height:1.3}
body.chess-flat-unicode .chess-flat-credit,body.chess-flat-cad .chess-flat-credit,body.chess-flat-heads .chess-flat-credit{display:none}
.chess-flat-lbl{font-size:12px;font-weight:700;color:#6b7280;text-transform:uppercase;letter-spacing:.05em}
.chess-seg-sm button{min-height:36px;min-width:0;padding:0 11px;font-size:13px;font-weight:600;color:#374151}
.chess-seg-sm button.on{background:#1f2937;color:#fff}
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
.chess-slide{display:grid;grid-template-columns:1fr auto;gap:0 10px;align-items:center;margin:4px 0;font-size:14px}
.chess-slide input{grid-column:1/3;width:100%;min-height:44px;margin:0}
.chess-slide output{color:#6b7280;font-variant-numeric:tabular-nums}
.chess-tiles{display:grid;grid-template-columns:repeat(2,1fr);gap:6px;margin:4px 0 8px}
.chess-tiles button{width:100%;height:68px;border-radius:8px;border:2px solid transparent;position:relative;cursor:pointer;padding:0;color:#fff;font-size:12px;text-align:left;background-repeat:no-repeat}
.chess-tiles button span{position:absolute;left:4px;right:2px;bottom:2px;text-shadow:0 0 3px #000,0 0 2px #000;line-height:1.1}
.chess-tiles button.on{border-color:#2563eb;box-shadow:0 0 0 2px #2563eb}
.chess-clocks{display:flex;gap:8px;align-items:center;justify-content:space-between;max-width:calc(var(--sq)*8 + 30px);margin:0 0 8px;flex-wrap:wrap}
.chess-clock{flex:1 1 130px;display:flex;align-items:center;justify-content:space-between;gap:8px;padding:6px 12px;border-radius:10px;border:2px solid #d1d5db;background:#fff;color:#111827;font-variant-numeric:tabular-nums;transition:border-color .15s,background-color .15s}
.chess-clock-side{display:inline-flex;align-items:center;gap:6px;font-size:13px;font-weight:600;color:#4b5563}
.chess-clock-dot{width:12px;height:12px;border-radius:50%;border:1.5px solid #374151;flex:none}
.chess-clock-w .chess-clock-dot{background:#fff}
.chess-clock-b .chess-clock-dot{background:#1f2937}
.chess-clock-val{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:20px;font-weight:700;letter-spacing:.02em}
.chess-clock.active{border-color:#2563eb;background:#eff6ff}
.chess-clock.low{border-color:#f59e0b;background:#fef3c7;color:#92400e}
.chess-clock.low .chess-clock-side{color:#92400e}
.chess-clock.crit{border-color:#dc2626;background:#fee2e2;color:#991b1b}
.chess-clock.crit .chess-clock-side{color:#991b1b}
.chess-review-banner{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;max-width:calc(var(--sq)*8 + 30px);padding:8px 12px;margin:0 0 8px;background:#fef3c7;border:2px solid #f59e0b;border-radius:10px;color:#78350f;font-size:14px;font-weight:600}
.chess-review-live-btn{min-height:36px;padding:4px 12px;border:0;border-radius:8px;background:#1d4ed8;color:#fff;font-size:13px;font-weight:600;cursor:pointer}
.chess-review-live-btn:hover{background:#1e40af}
.chess-replay-bar{display:flex;gap:4px;margin:4px 0 8px}
.chess-replay-bar button{flex:1;min-height:38px;border:1px solid #d1d5db;border-radius:8px;background:#fff;color:#111827;font-family:ui-monospace,monospace;font-size:14px;font-weight:700;cursor:pointer;padding:0 6px}
.chess-replay-bar button:hover:not(:disabled){background:#eff6ff;border-color:#2563eb}
.chess-replay-bar button:disabled{opacity:.4;cursor:default}
.chess-moves-list td{padding:1px 6px 1px 0;font:13px ui-monospace,monospace}.chess-mn{color:#6b7280}
.chess-move-btn{border:0;background:transparent;font:inherit;color:inherit;cursor:pointer;padding:2px 6px;border-radius:5px;text-align:left}
.chess-move-btn:hover{background:#eff6ff;color:#1d4ed8}
.chess-move-btn.on{background:#1f2937;color:#fff;font-weight:700}
.chess-board td[data-sq]:focus{outline:none}
.chess-board td[data-sq]:focus-visible{outline:3px solid #2563eb;outline-offset:-3px;box-shadow:inset 0 0 0 2px #fff;position:relative;z-index:2}
.chess-captured{display:flex;flex-wrap:wrap;gap:12px;align-items:center;margin:6px 0 10px;padding:6px 10px;background:#f9fafb;border:1px solid #e5e7eb;border-radius:8px;font-size:13px;color:#374151}
.chess-cap-side{display:inline-flex;align-items:center;flex-wrap:wrap;gap:2px}
.chess-cap-lbl{font-weight:600;margin-right:4px;color:#4b5563}
.chess-cap-side .chess-g{width:24px;height:24px;font-size:20px;display:inline-flex;margin:0}
.chess-mat-diff{font-weight:700;color:#047857;margin-left:4px}
.chess-pgn-box{margin-top:8px;border-top:1px solid #e5e7eb;padding-top:4px}
.chess-pgn-box>summary{cursor:pointer;font-size:13px;font-weight:600;color:#374151;min-height:36px;display:flex;align-items:center}
.chess-pgn-box textarea{width:100%;font-family:ui-monospace,monospace;font-size:12px;border:1px solid #d1d5db;border-radius:6px;padding:6px;box-sizing:border-box;margin:4px 0}
.chess-promo-backdrop{position:fixed;inset:0;background:rgba(0,0,0,.45);display:flex;align-items:center;justify-content:center;z-index:10050}
.chess-promo-box{background:#fff;border-radius:12px;padding:16px;box-shadow:0 10px 30px rgba(0,0,0,.25);max-width:360px;width:92vw;text-align:center}
.chess-promo-title{font-weight:700;font-size:16px;color:#111827;margin-bottom:12px}
.chess-promo-row{display:grid;grid-template-columns:repeat(4,1fr);gap:8px;margin-bottom:12px}
.chess-promo-btn{display:flex;flex-direction:column;align-items:center;gap:4px;padding:8px 4px;border:1px solid #d1d5db;border-radius:10px;background:#f9fafb;cursor:pointer;font-size:13px;color:#111827;min-height:44px}
.chess-promo-btn:hover{background:#eff6ff;border-color:#2563eb}
.chess-promo-btn .chess-g{width:48px;height:48px;font-size:40px}
.chess-promo-cancel{padding:8px 16px;min-height:40px;border:1px solid #d1d5db;border-radius:8px;background:#fff;cursor:pointer;font-size:14px;color:#374151}
.chess-under p{margin:4px 0}
.chess-note{font-size:13px;color:#6b7280}
body:not(.chess-at) .chess-at-table{display:none}
body:not(.chess-3don) .chess-3d-only{display:none}
body.chess-3don .chess-flat-only{display:none}"
  "The page's layout (public-21): the bar, the board column and the menu, a drawer under 900 px.
public-29: the board grows to fit the window, for everyone (the player's list, item 6: \"Board
larger\"): --sq, the square's side, from the window's width and height together, never under
today's 64 px where it was 64 px; the squares, the drawings, the slide and drag copies, the labels
and the 3D view's height follow it, and the page widens to hold the board beside the menu.
On a wide window the height allows 200 px for what stands over the board (150 px until the board's
line of words moved there, two lines tall), so the last rank stays on the first screen.")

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
       (defun valid-flat-style (v)
         (if (or (= v "classic") (= v "unicode") (= v "cad") (= v "heads")) v "classic"))
       (defun stored-flat-style ()
         (valid-flat-style
          (or (ps:try (ps:chain local-storage (get-item "chess-flat-style")) (:catch (x) nil))
              "classic")))
       (defun apply-flat-style (v)
         (let ((st (valid-flat-style v))
               (cl (ps:@ document body class-list)))
           (ps:chain cl (toggle "chess-flat-unicode" (= st "unicode")))
           (ps:chain cl (toggle "chess-flat-classic" (= st "classic")))
           (ps:chain cl (toggle "chess-flat-cad" (= st "cad")))
           (ps:chain cl (toggle "chess-flat-heads" (= st "heads")))
           (ps:chain (qa "button[data-flat-style]")
                     (for-each (lambda (b) (press b (= (ps:chain b (get-attribute "data-flat-style")) st)))))))
       (apply-flat-style (stored-flat-style))
       (ps:chain document
                 (add-event-listener
                  "click"
                  (lambda (e)
                    (let ((el (ps:@ e target)))
                      (when (and el (ps:@ el closest))
                        (let ((mb (ps:chain el (closest "#chess-menu-btn")))
                              (sc (ps:chain el (closest "#chess-scrim")))
                              (pk (ps:chain el (closest "[data-pick-for]")))
                              (pc (ps:chain el (closest "[data-pick-check]")))
                              (fs (ps:chain el (closest "[data-flat-style]")))
                              (hz (ps:chain el (closest "[data-xr-hz]")))
                              (rs (ps:chain el (closest "#chess-shape-reset"))))
                          (cond (mb (set-open (not (is-open))))
                                (rs (ps:chain (qa "input[data-shape]")
                                              (for-each (lambda (r)
                                                          (setf (ps:@ r value) (ps:chain r (get-attribute "data-default")))
                                                          (shape-label r))))
                                    (shape-send))
                                (sc (set-open false))
                                (pk (let ((s (q (ps:chain pk (get-attribute "data-pick-for"))))
                                          (v (ps:chain pk (get-attribute "data-pick-value"))))
                                      (when (and s (not (= (ps:@ s value) v)))
                                        (setf (ps:@ s value) v)
                                        (ps:chain s (dispatch-event (ps:new (-event "change" (ps:create :bubbles t))))))))
                                (pc (let ((c (cb3d)) (want (= (ps:chain pc (get-attribute "data-pick-check")) "1")))
                                      (when (and c (not (= (ps:@ c checked) want)))
                                        (ps:chain c (click)))))
                                (fs (let ((v (valid-flat-style (ps:chain fs (get-attribute "data-flat-style")))))
                                      (ps:try (ps:chain local-storage (set-item "chess-flat-style" v)) (:catch (x) nil))
                                      (apply-flat-style v)))
                                (hz (let ((v (ps:chain hz (get-attribute "data-xr-hz"))))
                                      (ps:try (ps:chain local-storage (set-item "chess-xr-hz" v)) (:catch (x) nil))
                                      (when (and (ps:@ window chess3d) (ps:@ window chess3d set-xr-hz))
                                        (ps:chain window chess3d (set-xr-hz v)))
                                      (sync))))))))))
       (ps:chain document
                 (add-event-listener "keydown"
                                     (lambda (e) (when (and (= (ps:@ e key) "Escape") (is-open)) (set-open false)))))
       ;; the Piece shapes sliders: the number beside a slider follows it as it moves; when it is
       ;; let go, every slider's letter and value go into the shape field, whose change the
       ;; server answers with the pieces in that shape
       (defun shape-label (r)
         (let ((o (and (ps:@ r parent-node) (ps:chain r parent-node (query-selector "output")))))
           (when o (setf (ps:@ o text-content) (+ (ps:@ r value) (or (ps:chain r (get-attribute "data-unit")) ""))))))
       (defun shape-send ()
         (let ((f (q "#chess-shape-field input")) (v ""))
           (ps:chain (qa "input[data-shape]")
                     (for-each (lambda (r) (setf v (+ v (ps:chain r (get-attribute "data-shape")) (ps:@ r value))))))
           (when (and f (not (= (ps:@ f value) v)))
             (setf (ps:@ f value) v)
             (ps:chain f (dispatch-event (ps:new (-event "change" (ps:create :bubbles t))))))))
       (defun shape-slider (e)
         (let ((r (ps:@ e target)))
           (if (and r (ps:@ r matches) (ps:chain r (matches "input[data-shape]"))) r nil)))
       (ps:chain document (add-event-listener "input" (lambda (e) (let ((r (shape-slider e))) (when r (shape-label r))))))
       (ps:chain document (add-event-listener "change" (lambda (e) (let ((r (shape-slider e))) (when r (shape-label r) (shape-send))))))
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
                       (for-each (lambda (b) (press b (= (ps:chain b (get-attribute "data-camera")) cam))))))
           (let ((hz (or (ps:try (ps:chain local-storage (get-item "chess-xr-hz")) (:catch (x) nil)) "auto")))
             (ps:chain (qa "button[data-xr-hz]")
                       (for-each (lambda (b) (press b (= (ps:chain b (get-attribute "data-xr-hz")) hz))))))
           (apply-flat-style (stored-flat-style))))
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
       ;; copy PGN from the Game menu disclosure
       (setf (ps:@ window chess-copy-pgn)
             (lambda (btn)
               (let ((ta (q "#chess-pgn-text")))
                 (when ta
                   (ps:try (if (ps:@ navigator clipboard)
                               (ps:chain navigator clipboard (write-text (ps:@ ta value)))
                               (progn (ps:chain ta (select)) (ps:chain document (exec-command "copy"))))
                           (:catch (x) nil))
                   (when btn
                     (let ((old (ps:@ btn text-content)))
                       (setf (ps:@ btn text-content) "Copied")
                       (set-timeout (lambda () (setf (ps:@ btn text-content) old)) 2000)))))))
       ;; the first press arms a button (New game, Resign) for 4 s; the second goes ahead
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
       (let ((store-key "chess-sound") (on t) (ctx nil) (nbuf nil) (last-key nil) (t0 0) (steady t)
             (lx 0) (ly 0.45) (lz 0.65) (lfx 0) (lfy -0.5) (lfz -0.866) (lux 0) (luy 1) (luz 0)
             (marked (array)) (marked-nodes (array))
             (cue (ps:create :on t :check "" :checkers "" :ply "" :chimes 0 :marked 0
                             spatial t sounds-played 0 last-move-ply nil)))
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
         ;; 3D HRTF spatial WebAudio synthesizer
         (defun apply-listener ()
           (when (and ctx (ps:@ ctx listener))
             (ps:try
              (let ((l (ps:@ ctx listener)) (now (ps:@ ctx current-time)))
                (if (ps:@ l position-x)
                    (progn
                      (ps:chain l position-x (set-value-at-time lx now))
                      (ps:chain l position-y (set-value-at-time ly now))
                      (ps:chain l position-z (set-value-at-time lz now))
                      (ps:chain l forward-x (set-value-at-time lfx now))
                      (ps:chain l forward-y (set-value-at-time lfy now))
                      (ps:chain l forward-z (set-value-at-time lfz now))
                      (ps:chain l up-x (set-value-at-time lux now))
                      (ps:chain l up-y (set-value-at-time luy now))
                      (ps:chain l up-z (set-value-at-time luz now)))
                    (progn
                      (when (ps:@ l set-position) (ps:chain l (set-position lx ly lz)))
                      (when (ps:@ l set-orientation) (ps:chain l (set-orientation lfx lfy lfz lux luy luz))))))
              (:catch (e) nil))))
         (defun update-listener (px py pz fx fy fz ux uy uz)
           (setf lx px ly py lz pz lfx fx lfy fy lfz fz lux ux luy uy luz uz)
           (apply-listener))
         (setf (ps:@ cue update-listener) update-listener)
         (defun audio ()
           (unless ctx
             (let ((ac (or (ps:@ window -audio-context) (ps:@ window webkit-audio-context))))
               (when ac
                 (ps:try (progn (setf ctx (ps:new (ac)) nbuf nil) (apply-listener))
                         (:catch (e) (setf ctx nil))))))
           (when (and ctx (= (ps:@ ctx state) "suspended"))
             (ps:try (ps:chain ctx (resume)) (:catch (e) nil)))
           ctx)
         (defun noise-buf ()
           (when (and ctx (not nbuf) (ps:@ ctx create-buffer))
             (ps:try
              (let* ((sr (or (ps:@ ctx sample-rate) 44100))
                     (len (ps:chain -math (max 1 (ps:chain -math (floor (* sr 0.25))))))
                     (b (ps:chain ctx (create-buffer 1 len sr)))
                     (d (ps:chain b (get-channel-data 0))))
                (dotimes (i len) (setf (aref d i) (- (* (ps:chain -math (random)) 2) 1)))
                (setf nbuf b))
              (:catch (e) (setf nbuf nil))))
           nbuf)
         (defun is-outdoor ()
           (and (ps:@ window chess3d) (= (ps:@ window chess3d stone-board) "stone")))
         (defun sq-pos (sq)
           (let ((s3 (and (ps:@ window chess3d) (ps:@ window chess3d sq-to-room)
                          (ps:try (ps:chain window chess3d (sq-to-room sq)) (:catch (e) nil)))))
             (if (and s3 (= (ps:@ s3 length) 3))
                 s3
                 (let ((q (if (and (not (= sq nil)) (not (is-na-n sq))) (parse-int sq 10) -1)))
                   (if (and (>= q 0) (< q 64))
                       (let* ((f (rem q 8)) (r (floor (/ q 8)))
                              (x (* (- f 3.5) 0.16)) (z (* (- 3.5 r) 0.16))
                              (tb (ps:chain document (query-selector "table.chess-board")))
                              (blk (and tb (= (ps:chain tb (get-attribute "data-side")) "black"))))
                         (array (if blk (- x) x) 0 (if blk (- z) z)))
                       (array 0 0 0))))))
         (defun make-panner (sq)
           (let ((p nil))
             (when (and ctx (ps:@ ctx create-panner))
               (ps:try
                (let ((pn (ps:chain ctx (create-panner)))
                      (pos (sq-pos sq))
                      (now (ps:@ ctx current-time)))
                  (setf (ps:@ pn panning-model) "HRTF"
                        (ps:@ pn distance-model) "inverse"
                        (ps:@ pn ref-distance) 0.5
                        (ps:@ pn max-distance) 20
                        (ps:@ pn rolloff-factor) 1)
                  (if (ps:@ pn position-x)
                      (progn
                        (ps:chain pn position-x (set-value-at-time (aref pos 0) now))
                        (ps:chain pn position-y (set-value-at-time (aref pos 1) now))
                        (ps:chain pn position-z (set-value-at-time (aref pos 2) now)))
                      (when (ps:@ pn set-position)
                        (ps:chain pn (set-position (aref pos 0) (aref pos 1) (aref pos 2)))))
                  (ps:chain pn (connect (ps:@ ctx destination)))
                  (setf p pn))
                (:catch (e) (setf p nil))))
             (or p (ps:@ ctx destination))))
         (defun tone-to (f at len dest)
           (let ((o (ps:chain ctx (create-oscillator)))
                 (g (ps:chain ctx (create-gain)))
                 (s (+ (ps:@ ctx current-time) at)))
             (setf (ps:@ o type) "triangle")
             (ps:chain o frequency (set-value-at-time f s))
             (ps:chain g gain (set-value-at-time 0.0001 s))
             (ps:chain g gain (exponential-ramp-to-value-at-time 0.25 (+ s 0.015)))
             (ps:chain g gain (exponential-ramp-to-value-at-time 0.0001 (+ s len)))
             (ps:chain o (connect g))
             (ps:chain g (connect (or dest (ps:@ ctx destination))))
             (ps:chain o (start s))
             (ps:chain o (stop (+ s len 0.05)))))
         (defun tap-to (at vol body-hz drop-hz cut-hz dur dest)
           (let ((s (+ (ps:@ ctx current-time) at))
                 (out (or dest (ps:@ ctx destination)))
                 (nb (noise-buf)))
             (when (and nb (ps:@ ctx create-buffer-source) (ps:@ ctx create-biquad-filter))
               (let ((src (ps:chain ctx (create-buffer-source)))
                     (flt (ps:chain ctx (create-biquad-filter)))
                     (gn (ps:chain ctx (create-gain))))
                 (setf (ps:@ src buffer) nb
                       (ps:@ flt type) "lowpass")
                 (ps:chain flt frequency (set-value-at-time cut-hz s))
                 (ps:chain flt -q (set-value-at-time 1.2 s))
                 (ps:chain gn gain (set-value-at-time 0.0001 s))
                 (ps:chain gn gain (exponential-ramp-to-value-at-time (* vol 0.55) (+ s 0.003)))
                 (ps:chain gn gain (exponential-ramp-to-value-at-time 0.0001 (+ s dur)))
                 (ps:chain src (connect flt))
                 (ps:chain flt (connect gn))
                 (ps:chain gn (connect out))
                 (ps:chain src (start s))
                 (ps:chain src (stop (+ s dur 0.02)))))
             (let ((o (ps:chain ctx (create-oscillator)))
                   (g (ps:chain ctx (create-gain))))
               (setf (ps:@ o type) "triangle")
               (ps:chain o frequency (set-value-at-time body-hz s))
               (ps:chain o frequency (exponential-ramp-to-value-at-time drop-hz (+ s dur)))
               (ps:chain g gain (set-value-at-time 0.0001 s))
               (ps:chain g gain (exponential-ramp-to-value-at-time vol (+ s 0.004)))
               (ps:chain g gain (exponential-ramp-to-value-at-time 0.0001 (+ s dur)))
               (ps:chain o (connect g))
               (ps:chain g (connect out))
               (ps:chain o (start s))
               (ps:chain o (stop (+ s dur 0.02))))))
         (defun whoosh-to (at dur dest)
           (let ((nb (noise-buf)))
             (when (and nb (ps:@ ctx create-buffer-source) (ps:@ ctx create-biquad-filter))
               (let ((s (+ (ps:@ ctx current-time) at))
                     (src (ps:chain ctx (create-buffer-source)))
                     (flt (ps:chain ctx (create-biquad-filter)))
                     (gn (ps:chain ctx (create-gain))))
                 (setf (ps:@ src buffer) nb
                       (ps:@ flt type) "bandpass")
                 (ps:chain flt frequency (set-value-at-time 340 s))
                 (ps:chain flt frequency (exponential-ramp-to-value-at-time 920 (+ s (* dur 0.5))))
                 (ps:chain flt frequency (exponential-ramp-to-value-at-time 300 (+ s dur)))
                 (ps:chain flt -q (set-value-at-time 1.8 s))
                 (ps:chain gn gain (set-value-at-time 0.0001 s))
                 (ps:chain gn gain (exponential-ramp-to-value-at-time 0.09 (+ s (* dur 0.45))))
                 (ps:chain gn gain (exponential-ramp-to-value-at-time 0.0001 (+ s dur)))
                 (ps:chain src (connect flt))
                 (ps:chain flt (connect gn))
                 (ps:chain gn (connect (or dest (ps:@ ctx destination))))
                 (ps:chain src (start s))
                 (ps:chain src (stop (+ s dur 0.02)))))))
         (defun play-at (kind sq)
           ;; a step through the move list is not a move: no sound while the board shows a review
           (let ((tb (ps:chain document (query-selector "table.chess-board"))))
             (when (and tb (= (ps:chain tb (get-attribute "data-reviewing")) "1"))
               (return-from play-at false)))
           (unless (and on (audio)) (return-from play-at false))
           (ps:try
            (let* ((k (ps:chain (-string (or kind "move")) (to-lower-case)))
                   (dest (make-panner sq))
                   (stone (is-outdoor)))
              (incf (ps:@ cue sounds-played))
              (setf (ps:@ cue audio) (ps:@ ctx state))
              (cond ((= k "capture")
                     (tap-to 0 0.24 (if stone 240 185) (if stone 155 115) (if stone 1550 850) 0.085 dest)
                     (tap-to 0.055 0.19 (if stone 195 148) (if stone 130 95) (if stone 1200 680) 0.09 dest))
                    ((= k "jump")
                     (whoosh-to 0 0.22 dest)
                     (tap-to 0.2 0.22 (if stone 255 205) (if stone 170 130) (if stone 1650 920) 0.075 dest))
                    ((= k "check")
                     (tone-to 784 0 0.18 dest)
                     (tone-to 1047 0.12 0.3 dest))
                    ((= k "mate")
                     (tone-to 784 0 0.18 dest)
                     (tone-to 1047 0.12 0.3 dest)
                     (tone-to 523 0.34 0.7 dest))
                    (t
                     (tap-to 0 0.2 (if stone 255 205) (if stone 170 130) (if stone 1650 920) 0.075 dest)))
              t)
            (:catch (e) false)))
         (setf (ps:@ cue play-at) play-at)
         (defun chime (mate sq)
           (when (and on (audio))
             (incf (ps:@ cue chimes))
             (play-at (if mate "mate" "check") sq)))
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
                     (when (and last-key chk (not (= (attr tb "data-reviewing") "1"))
                                (> (parse-int ply 10) (parse-int (ps:@ cue ply) 10)))
                       (chime (= (attr tb "data-status") "mate") (parse-int chk 10)))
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

;;; Client-side smooth 100 ms chess clock display, synced to server-rendered data-clock-* attributes.
;;; Displays MM:SS normally, turns amber below 30 s, turns red and shows tenths below 10 s, and
;;; nudges the server poll once when a running clock reaches 0 so flag-fall is confirmed promptly.
(defparameter *cs-clock-js*
  (cs-ps
   '((lambda ()
       (let ((last-key nil) (base-w 0) (base-b 0) (synced-at 0) (poked-key nil)
             (st (setf (ps:@ window chess-clock)
                       (ps:create :w nil :b nil :turn "" :run false :ticks 0))))
         (defun fmt (ms)
           (let ((m (if (< ms 0) 0 ms)))
             (if (< m 10000)
                 (let* ((tenths (if (= m 0) 0 (ps:chain -math (min 99 (ps:chain -math (ceil (/ m 100)))))))
                        (secs (ps:chain -math (floor (/ tenths 10))))
                        (t1 (rem tenths 10)))
                   (+ "0:" (if (< secs 10) "0" "") secs "." t1))
                 (let* ((tot (ps:chain -math (ceil (/ m 1000))))
                        (mins (ps:chain -math (floor (/ tot 60))))
                        (secs (rem tot 60)))
                   (+ mins ":" (if (< secs 10) "0" "") secs)))))
         (defun paint-pill (el ms active run)
           (when el
             (let ((v (ps:chain el (query-selector ".chess-clock-val"))))
               (when v (setf (ps:@ v text-content) (fmt ms))))
             (ps:chain el class-list (toggle "active" (and active run)))
             (ps:chain el class-list (toggle "low" (and (< ms 30000) (>= ms 10000))))
             (ps:chain el class-list (toggle "crit" (< ms 10000)))))
         (defun tick ()
           (let ((box (ps:chain document (get-element-by-id "chess-clocks"))))
             (if (not box)
                 (setf last-key nil (ps:@ st w) nil (ps:@ st b) nil (ps:@ st turn) "" (ps:@ st run) false)
                 (let* ((sw (parse-int (or (ps:chain box (get-attribute "data-clock-w")) "0") 10))
                        (sb (parse-int (or (ps:chain box (get-attribute "data-clock-b")) "0") 10))
                        (turn (or (ps:chain box (get-attribute "data-clock-turn")) "white"))
                        (run (= (ps:chain box (get-attribute "data-clock-run")) "1"))
                        (stamp (or (ps:chain box (get-attribute "data-clock-stamp")) ""))
                        (key (+ sw "|" sb "|" turn "|" (if run "1" "0") "|" stamp)))
                   (unless (= key last-key)
                     (setf last-key key base-w sw base-b sb synced-at (ps:chain -date (now))))
                   (let* ((elapsed (if run (ps:chain -math (max 0 (- (ps:chain -date (now)) synced-at))) 0))
                          (cw (if (and run (= turn "white")) (ps:chain -math (max 0 (- base-w elapsed))) base-w))
                          (cb (if (and run (= turn "black")) (ps:chain -math (max 0 (- base-b elapsed))) base-b)))
                     (setf (ps:@ st w) cw (ps:@ st b) cb (ps:@ st turn) turn (ps:@ st run) run)
                     (incf (ps:@ st ticks))
                     (paint-pill (ps:chain box (query-selector ".chess-clock-w")) cw (= turn "white") run)
                     (paint-pill (ps:chain box (query-selector ".chess-clock-b")) cb (= turn "black") run)
                     (when (and run (or (and (= turn "white") (<= cw 0)) (and (= turn "black") (<= cb 0)))
                                (not (= poked-key key)))
                       (setf poked-key key)
                       (set-timeout (lambda () (when (ps:@ window chess-poll) (ps:chain window (chess-poll)))) 150)))))))
         (tick)
         (set-interval tick 100)))))
  "Client-side smooth 100 ms countdown for chess clocks, written in Parenscript.")

(defparameter *cs-page-body-js*
  (cs-ps
   '(progn
     (defun ls-get (k) (ps:try (ps:chain local-storage (get-item k)) (:catch (x) nil)))
     (defun ls-set (k v) (ps:try (ps:chain local-storage (set-item k v)) (:catch (x) nil)))
     (defun ss-get (k) (ps:try (ps:chain session-storage (get-item k)) (:catch (x) nil)))
     (defun ss-set (k v) (ps:try (ps:chain session-storage (set-item k v)) (:catch (x) nil)))
     (defun ss-del (k) (ps:try (ps:chain session-storage (remove-item k)) (:catch (x) nil)))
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
               (ls-set "chess-table" tt)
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
             (parse-int (or (ss-get "chess-reload") "0") 10))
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
                                       (ss-set "chess-reload" (-string (ps:chain -date (now))))
                                       (ps:chain location (reload)))))
                             (catch (lambda ())))))))))
     ;; no gdlAjax: a script of the page did not arrive; reload up to three times, slower each time
     (if (not (eql (typeof gdl-ajax) "function"))
         (let ((tries (or (parse-int (or (ss-get "chess-retry") "0") 10) 0)))
           (if (>= tries 3)
               (banner (+ "The page did not load completely" (why) ". Please reload in a minute."))
               (progn
                 (banner (+ "The page did not load completely" (why) ". Reloading..."))
                 (ss-set "chess-retry" (-string (+ tries 1)))
                 (set-timeout (lambda () (ps:chain location (reload)))
                              (aref (array 8000 20000 45000) tries)))))
         (progn
           (ss-del "chess-retry")
           ;; the visitor key: 16 random characters, kept in the browser
           (let ((k (ls-get "chess-visitor")))
             (when (or (not k) (not (ps:chain (ps:regex "/^[a-z0-9]{16}$/") (test k))))
               (setf k "")
               (let ((c "abcdefghijklmnopqrstuvwxyz0123456789")
                     (a (ps:new (-uint8-array 16))))
                 (ps:chain crypto (get-random-values a))
                 (dotimes (i 16) (setf k (+ k (aref c (rem (aref a i) 36))))))
               (ls-set "chess-visitor" k))
             (when (ps:@ window chess-sync-act-key) (ps:chain window (chess-sync-act-key)))
             (let* ((p (ps:new (-u-r-l-search-params (ps:@ location search))))
                    (tt (or (ps:chain p (get "table")) (ls-get "chess-table") "")))
               (when tt (ls-set "chess-table" tt))
               (let ((nm (or (ls-get "chess-name") "")))
                 (put (ps:@ ids key) k)
                 (let ((ne (ps:chain document (get-element-by-id (ps:@ ids name)))))
                   (when ne
                     (setf (ps:@ ne value) nm)
                     (ps:chain ne (add-event-listener
                                   "input"
                                   (lambda () (ls-set "chess-name" (ps:@ ne value)))))))
                 (when nm (put (ps:@ ids name) nm))
                 (set-timeout (lambda ()
                                (when tt (put (ps:@ ids table) tt))
                                (set-timeout (if (ps:chain p (get "table")) arrive-link arrive) 400))
                              300))))
           (setf (ps:@ window chess-link-for) link-for
                 (ps:@ window chess-poll) poll)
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
