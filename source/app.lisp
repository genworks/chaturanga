;;; app.lisp -- the app: the page object, the one form that names the Prompt Lab (prompt-lab:web-app).
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

(defparameter *cs-favicon-data-uri*
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 64 64'%3E%3Crect width='64' height='64' rx='14' fill='%23133024'/%3E%3Crect x='4' y='4' width='28' height='28' rx='8' fill='%231b4534'/%3E%3Crect x='32' y='32' width='28' height='28' rx='8' fill='%231b4534'/%3E%3Cpath fill='%23fbf6ec' stroke='%230b1e16' stroke-width='2' stroke-linejoin='round' d='M17 45C19 38 27 33 26 27L18 29C15 30 12 28 12 24L19 16L22 9L27 13L30 8L33 13C44 14 50 25 47 45Z'/%3E%3Crect x='16' y='45' width='32' height='4' rx='1.5' fill='%23d4a644'/%3E%3Cpath fill='%23fbf6ec' stroke='%230b1e16' stroke-width='1.5' d='M15 49L49 49L51 55C51 56 50 57 48 57L16 57C14 57 13 56 13 55Z'/%3E%3Ccircle cx='23' cy='19' r='2.1' fill='%23133024'/%3E%3C/svg%3E"
  "Inline SVG favicon data URI for Chaturanga.")

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Chess")
   (favicon-type "image/svg+xml")
   (favicon-path *cs-favicon-data-uri*)
   ;; the skies, the landing's picture of the 3D board, the sky tiles' sprite, the board's
   ;; textures, the pieces' meshes, (public-24) their texture atlases and the pieces as print
   ;; solids, shown to the browser by the lab's files door (at most 24 files and 10 MB a
   ;; deployment: 24 files, 8,893,564 bytes, sky-atlas-25; the door has room for no more files)
   (public-files (append (cs-sky-files) (list "chess-3d.jpg" *cs-sky-thumbs*) *cs-board-files* (mapcar #'cdr *cs-piece-files*)
                         *cs-piece-tex-files* (list *cs-print-file*)))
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
   (review-ply nil :settable)  ; nil = live; integer 0..(live-ply-1) = per-page historical ply inspection
   (notice "" :settable)
   ;; the Games list (public-17): shown or not; what it last showed (cs-games-key), refreshed by
   ;; the heartbeat; and, for a watcher who arrived past the 3D cap, no 3D pieces
   (show-games nil :settable)
   (games-seen "" :settable)
   (games-message "" :settable)
   (watch-3d-blocked nil :settable)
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
                                 (if p (str (cs-piece-svg p "width:34px;height:34px;font-size:28px;margin:auto")) (str (string (code-char 160)))))))))))))))))))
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
                (:div :style "margin-top:10px" (str (the friend-clock-form)))
                (:button :type "button" :style (concatenate 'string *cs-big-btn* ";margin-top:12px")
                         :onclick (the (gdl-ajax-call :function-key :new-table :form-controls (list (the act-key-control) (the friend-clock-control))))
                         "New table")
                (:p :class "chess-note" "You get a link to send. Your friend opens it and takes the other seat; until they do, anyone on the public Games list can take it.")
                (:details
                  (:summary "Join a table by its name")
                  (:div :style "font-size:14px;color:#555"
                    (str (the join-form))
                    (:p :style "margin-top:8px;display:flex;flex-wrap:wrap;gap:8px"
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :sit-white :form-controls (list (the act-key-control))))
                                 "Play White")
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :sit-black :form-controls (list (the act-key-control))))
                                 "Play Black")
                        (:button :type "button" :style *cs-btn*
                                 :onclick (the (gdl-ajax-call :function-key :watch))
                                 "Watch"))))))
            (:div :class "chess-card"
              (:h2 "Play the computer")
              (str (the computer-form))
              (:p :style "margin-top:12px;display:flex;flex-wrap:wrap;gap:8px"
                  (:button :type "button" :style *cs-btn*
                           :onclick (the (gdl-ajax-call :function-key :play-white-vs-computer :form-controls (list (the act-key-control) (the strength-control) (the computer-clock-control))))
                           "I play White")
                  (:button :type "button" :style *cs-btn*
                           :onclick (the (gdl-ajax-call :function-key :play-black-vs-computer :form-controls (list (the act-key-control) (the strength-control) (the computer-clock-control))))
                           "I play Black"))
              (:p :class "chess-note" "Easy, Medium or Hard, at a table of your own.")))
          (:figure :class "chess-feature"
            (:img :src (cs-amp (cs-sky-url "chess-3d.jpg")) :width "960" :height "568" :loading "lazy"
                  :alt "The 3D board seen from White's side, life size, on a lawn in a park under a summer sky")
            (:figcaption
              (:strong "The 3D board.")
              (fmt " Life size in a Meta Quest headset: stand at the board and walk around it, or play it at table-top size. Drag the pieces with a mouse or a headset's controller, under ~d skies or in passthrough."
                   (count-if-not (lambda (s) (eq (fourth s) :ar)) *cs-skies*))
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
            (:div :id "chess-flat-bar" :class "chess-flat-bar chess-at-table chess-flat-only" :role "region" :aria-label "Flat board pieces"
              (:span :class "chess-flat-lbl" "Pieces")
              (:div :class "chess-seg chess-seg-sm" :role "group" :aria-label "Piece style"
                (dolist (st *cs-flat-styles*)
                  (let ((on (string= (first st) *cs-flat-style-default*)))
                    (htm (:button :type "button" :data-flat-style (first st)
                                  :class (if on "on" "")
                                  :aria-pressed (if on "true" "false")
                                  (str (second st))))))))
            ;; whose drawing the Classic pieces are, shown while they are the style on the board
            (:p :id "chess-flat-credit" :class "chess-flat-credit chess-at-table chess-flat-only"
                (str *cs-classic-credit*))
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
              (:div :class "chess-label" "Headset refresh rate")
              (:div :class "chess-row" :id "chess-xr-hz-row"
                (dolist (r '(("auto" "Auto") ("72" "72 Hz") ("90" "90 Hz") ("120" "120 Hz")))
                  (htm (:button :type "button" :data-xr-hz (first r)
                                (str (second r))))))
              (:div :class "chess-label" "Sky")
              (:div :class "chess-tiles"
                (let ((i 0)
                      (n-skies (max 1 (count-if-not (lambda (s) (eq (fourth s) :ar)) *cs-skies*))))
                  (dolist (s *cs-skies*)
                    (htm (:button :type "button" :data-pick-for "#chess-sky-field select" :data-pick-value (first s)
                                  :aria-label (second s) :title (second s)
                                  :style (if (eq (fourth s) :ar)
                                             "background:#4b5563"
                                             (format nil "background-image:url(~a);background-size:~d00% 100%;background-position:~,4f% 0"
                                                     (cs-amp (cs-sky-url *cs-sky-thumbs*)) n-skies
                                                     (if (> n-skies 1) (* 100.0 (/ i (1- n-skies))) 0.0)))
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
            ;; the pieces' shapes, for this page's own 3D view: each slider is a parameter of the
            ;; pieces' model (*cs-shape-spec*); the menu's script writes them into the shape
            ;; field, and the server makes the six kinds again (my-pieces-html)
            (:details :class "chess-group chess-3d-only" :id "chess-shapes"
              (:summary "Piece shapes")
              (dolist (spec *cs-shape-spec*)
                (destructuring-bind (name letter label lo hi step default unit) spec
                  (let ((v (getf (the piece-shape) name default)))
                    (htm (:label :class "chess-slide"
                           (:span (str label))
                           (:output (str (format nil "~d~a" v unit)))
                           (:input :type "range" :min (format nil "~d" lo) :max (format nil "~d" hi)
                                   :step (format nil "~d" step) :value (format nil "~d" v)
                                   :data-shape letter :data-default (format nil "~d" default)
                                   :data-unit unit :aria-label label))))))
              (:div :class "chess-row"
                (:button :type "button" :id "chess-shape-reset" "Standard shapes"))
              (:p :class "chess-note"
                  "The server models the pieces again in the shape you set, for your 3D view and the STL download (More). The flat board keeps the standard shapes."))
            (:details :class "chess-group"
              (:summary "More")
              (:div :class "chess-label" "3D-printable STL (mm)")
              (:div :class "chess-row" :style "align-items:center"
                (:select :id "chess-stl-kind" :aria-label "Piece to export as STL"
                         :style "min-height:44px;padding:0 10px;border:1px solid #d1d5db;border-radius:10px;background:#fff;font:inherit"
                  (:option :value "K" "King (100 mm)")
                  (:option :value "Q" "Queen (89 mm)")
                  (:option :value "R" "Rook (64 mm)")
                  (:option :value "B" "Bishop (80 mm)")
                  (:option :value "N" "Knight (75 mm)")
                  (:option :value "P" "Pawn (51 mm)"))
                ;; the closed solids (cs-write-print-files), from which the script writes the STL
                (:button :type "button" :id "chess-stl-btn" :data-print (cs-amp (cs-sky-url *cs-print-file*))
                         :onclick "window.chessDownloadStl&&window.chessDownloadStl(document.getElementById('chess-stl-kind').value,this)"
                         "Download piece STL"))
              (:p :class "chess-note"
                  "Sizes are the standard set's. With piece shapes of your own in the 3D view, the STL is the piece in that shape.")
              ;; public-22: how often this server re-synced a stale board (heal-board!)
              (:p :class "chess-note" "Board re-syncs on this server: " (:span :id "chess-heals" "0"))
              ;; for a headset's reading: what the page's 3D runs on, and the lighting to try (public-14)
              (:details :id "chess-3d-diag" :style *cs-details-style*
                (:summary :style "cursor:pointer;font-weight:bold" "3D diagnostics and lighting")
                (:div :style "max-width:420px;margin-top:8px" (str (the light-form)))
                (:pre :id "chess-3d-diag-out" :style "white-space:pre-wrap;font-size:13px;color:#374151;margin-top:8px"))
        (:details :style *cs-details-style*
          :ontoggle (concatenate 'string "if(this.open){" (the (gdl-ajax-call :function-key :watch-experiment :quiet? t)) "}")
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
                                   (setf (ps:@ window chess-sync-act-key) f)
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
        ;; public-27: the flat board's piece drawings (CAD HLR, the Heads, and the Classic set after Colin M.L. Burnett's), once, outside the board
        (str *cs-hlr-symbols*)
        (str *cs-heads-symbols*)
        (str *cs-classic-symbols*)
        (:script (str *cs-board-js*))
        (:script (str *cs-3d-js*))
        (:script (str *cs-cue-js*))
        (:script (str *cs-piece-tex-js*))
        (:script (str *cs-menu-js*))
        (:script (str *cs-clock-js*)))))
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
        (str (the (param-field "3D detail" (the detail-control)))))
      (:div :id "chess-shape-field"
        (str (the (param-field "Piece shapes" (the shape-control)))))
      ;; the piece the STL button asks for in the page's own shape (three-d.lisp's print-shaped)
      (:div :id "chess-print-field"
        (str (the (param-field "Print" (the print-control)))))))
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
                             (t (format nil "you stand ~a behind ~a side. Walk with the thumbstick; to teleport, hold the grip, aim at the ground and let go; A or X takes you back to your seat."
                                        (if (the room-size?) "85 cm" "1 m")
                                        (if (the scene-black?) "Black's" "White's")))))))
      ;; passthrough (public-20): what it is, and the board's controls there
      (when (the passthrough?)
        (htm (:p :id "chess-ar-note" :class "text-sm" :style "color:#1e40af;margin-top:4px"
                 "Passthrough shows your real room around the board, best on a Meta Quest 3 (the Quest 2 shows it in black and white). Choose Room, 1:2 for most rooms. Not available on a desktop or phone.")))))
   ("Plist or nil. This page's own piece shapes (cs-clean-shape of the shape field); nil is the
standard set, which every page fetches from the files door."
    piece-shape (cs-clean-shape (the shape-control value)))
   (my-pieces-html
    ;; the six kinds in this page's shape, at its detail, as the page's script reads them
    ;; (three-d.lisp's shaped): made when the shape or the detail changes, sent to this page
    ;; alone and kept nowhere.  Empty for the standard shape, with the 3D board off, and for a
    ;; watcher past the 3D cap
    (let* ((shape (and (the show-3d-control value) (not (the watch-3d-blocked)) (the piece-shape)))
           (coarse? (equal (the detail-control value) "coarse")))
      (with-lhtml-string ()
        (:div :id "chess-my-pieces" :style "display:none"
              :data-key (if shape (format nil "~a-~:[fine~;coarse~]" (cs-shape-key shape) coarse?) "")
              :data-json (if shape (cs-esc (cs-piece-json (if coarse? :coarse :fine) shape)) "")))))
   (my-print-html
    ;; the piece the page last asked to print in its own shape, as the STL button's script reads
    ;; it (three-d.lisp's print-shaped): the print field holds a kind letter and the shape's text
    ;; (the my-pieces key's, Kh100g100m6q8b24p100k120); data-key gives the field back, data-name
    ;; the file's name, data-json cs-print-kind-json's text.  The json is empty while the field
    ;; is, for an odd field, and for a shape that leaves that piece standard (the script writes
    ;; that one from the print file)
    (let* ((text (the print-control value))
           (text (if (and (stringp text) (<= (length text) 40)) text ""))
           (kind (and (plusp (length text)) (char text 0)))
           (shape (and kind (cs-clean-shape (subseq text 1))))
           (json (and kind (cs-print-kind-json kind shape))))
      (with-lhtml-string ()
        (:div :id "chess-my-print" :style "display:none"
              :data-key (cs-esc text)
              :data-name (if json (cs-print-stl-name kind shape) "")
              :data-json (if json (cs-esc json) "")))))
   (view3d-card
    ;; the card's own frame, its heading a section so it follows the size menu
    (with-lhtml-string ()
      (:div :class "bg-white rounded-lg shadow-lg overflow-hidden mb-8"
        (:div :class "px-6 py-4 bg-gray-50 border-b border-gray-200"
          (str (the view3d-head-section div))
          (str (the my-pieces-section div))
          (str (the my-print-section div)))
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
   (friend-clock-form
    (with-form-string (:class "grid gap-6")
      (str (the (param-field "Time control" (the friend-clock-control))))))
   (computer-form
    (with-form-string (:class "grid gap-4")
      (str (the (param-field "Computer strength" (the strength-control))))
      (str (the (param-field "Time control" (the computer-clock-control))))))
   (board-html
    (let* ((tbl (the shared))
           (all-moves (the-object tbl game moves))
           (lp (length all-moves))
           (ep (the (effective-ply)))
           (rev? (the (reviewing?)))
           (pos (nth ep (the-object tbl game positions)))
           (pl (the-object pos placement))
           (me (the visitor-id))
           (mover? (and (not rev?) (the (my-color)) (the-object tbl (may-move? me))))
           (my-moves (when mover? (the-object pos legal-moves)))
           (note (cond (mover? "")
                       (rev? "Viewing move history. Click Back to live to play.")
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
           (last-mv (when (plusp ep) (nth (1- ep) all-moves)))
           (default-focus-sq (or (and last-mv (second last-mv)) (if black? 52 12)))
           (ranks (if black? '(0 1 2 3 4 5 6 7) '(7 6 5 4 3 2 1 0)))
           (files (if black? '(7 6 5 4 3 2 1 0) '(0 1 2 3 4 5 6 7))))
      (the seen)
      (the review-ply)
      (with-lhtml-string ()
        (:div :class "chess-moves" :style "display:none"
          (dolist (m my-moves)
            (let ((pk (case (third m)
                        ((:promo :promo-q) "q") (:promo-r "r") (:promo-b "b") (:promo-n "n"))))
              (if pk
                  (htm (:button :type "button" :data-mv (format nil "~d-~d-~a" (first m) (second m) pk)
                                :onclick (the (gdl-ajax-call :function-key :play-move
                                                             :arguments (list (first m) (second m) pk)
                                                             :form-controls (list (the act-key-control))))))
                  (htm (:button :type "button" :data-mv (format nil "~d-~d" (first m) (second m))
                                :onclick (the (gdl-ajax-call :function-key :play-move
                                                             :arguments (list (first m) (second m))
                                                             :form-controls (list (the act-key-control))))))))))
        (:div :class "chess-board-frame"
         (:table :class "chess-board" :role "grid" :aria-label "Chess board"
                 :data-note note :data-side (if black? "black" "white")
                 :data-watcher (if (the (my-color)) "" "1")
                 :data-table (cs-esc (or (the my-table-name) ""))
                 :data-ply (format nil "~d" ep)
                 :data-live-ply (format nil "~d" lp)
                 :data-reviewing (if rev? "1" "")
                 :data-last (if last-mv (format nil "~d ~d" (first last-mv) (second last-mv)) "")
                 :data-check (if hot-king (format nil "~d" hot-king) "")
                 :data-checkers (format nil "~{~d~^ ~}" checkers)
                 :data-status (if (eq (the-object pos status) :checkmate) "mate" "")
           (let ((left-file (first files))
                 (bottom-rank (car (last ranks))))
             (dolist (r ranks)
               (htm
                (:tr :role "row"
                 (dolist (f files)
                   (let* ((i (+ (* r 8) f))
                          (p (svref pl i))
                          (light? (oddp (+ f r)))
                          (dests (remove-duplicates (mapcan (lambda (m) (when (= (first m) i) (list (second m)))) my-moves)))
                          ;; castling made plain: the king's square names each castling move it has,
                          ;; "target:rook-square", so both boards can light the two and take a tap on
                          ;; the rook for the move
                          (castles (mapcan (lambda (m)
                                             (when (= (first m) i)
                                               (case (third m)
                                                 (:castle-k (list (format nil "~d:~d" (second m) (+ i 3))))
                                                 (:castle-q (list (format nil "~d:~d" (second m) (- i 4)))))))
                                           my-moves))
                          ;; public-28: the last move's two squares under an amber tint
                          (base (let ((sq (if light? "#f0d9b5" "#b58863")))
                                  (if (and last-mv (or (eql i (first last-mv)) (eql i (second last-mv))))
                                      (format nil "linear-gradient(rgba(255,166,0,.38),rgba(255,166,0,.38)),~a" sq)
                                      sq)))
                          ;; the king in check: a red glow over its square (public-18b)
                          (bg (if (eql i hot-king)
                                  (format nil "radial-gradient(ellipse at center,rgba(255,0,0,1) 0%,rgba(231,0,0,1) 25%,rgba(169,0,0,0) 89%,rgba(158,0,0,0) 100%),~a" base)
                                  base)))
                     (htm
                      (:td :role "gridcell"
                           :class (if light? "chess-sq-l" "chess-sq-d")
                           :tabindex (if (eql i default-focus-sq) "0" "-1")
                           :aria-label (cs-square-aria-label i p)
                           :data-sq (format nil "~d" i) :data-bg bg
                           :data-p (if p "1" "")
                           :data-k (if p (string (cs-kind-char p)) "")
                           :data-c (cond ((null p) "") ((eq (cs-color p) :white) "w") (t "b"))
                           :data-dests (format nil "~{~d~^ ~}" dests)
                           :data-castle (when castles (format nil "~{~a~^ ~}" castles))
                           :style (format nil "cursor:~a;background:~a;~a"
                                          (if dests "grab" "pointer") bg
                                          ;; a piece giving check: a thin red outline (public-18b)
                                          (if (member i checkers) "box-shadow:inset 0 0 0 3px rgba(220,38,38,.9);" ""))
                           (when (eql f left-file)
                             (htm (:span :class "chess-coord chess-coord-r" :aria-hidden "true" (fmt "~d" (1+ r)))))
                           (when (eql r bottom-rank)
                             (htm (:span :class "chess-coord chess-coord-f" :aria-hidden "true" (str (string (code-char (+ 97 f)))))))
                           (when p
                             (str (cs-piece-svg p))))))))))))))))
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
                         ((eq st :draw-material) (str "Draw: insufficient material"))
                         ((eq st :draw-repetition) (str "Draw: threefold repetition"))
                         ((eq st :draw-50-move) (str "Draw: 50-move rule"))
                         ((eq st :draw-agreed) (str "Draw by agreement"))
                         ((eq st :resigned)
                          (let ((rb (the-object tbl resigned-by)))
                            (fmt "~a resigned: ~a wins"
                                 (if (eq rb :white) "White" "Black")
                                 (if (eq rb :white) "Black" "White"))))
                         ((eq st :timeout)
                          (let ((tl (the-object tbl timeout-loser)))
                            (fmt "Time out: ~a wins"
                                 (if (eq tl :white) "Black" "White"))))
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
        (let* ((tbl (the shared))
               (texts (the-object tbl game san-texts))
               (seats (list-elements (the-object tbl seats)))
               (w-lbl (or (cs-seat-label (first seats)) "White"))
               (b-lbl (or (cs-seat-label (second seats)) "Black"))
               (st (the-object tbl game-status))
               (turn (the-object tbl turn))
               (rb (the-object tbl resigned-by))
               (tl (the-object tbl timeout-loser))
               (lp (length texts))
               (ep (the (effective-ply)))
               (res (case st
                      (:checkmate (if (eq turn :white) "0-1" "1-0"))
                      (:resigned (if (eq rb :white) "0-1" "1-0"))
                      (:timeout (if (eq tl :white) "0-1" "1-0"))
                      ((:stalemate :draw-material :draw-repetition :draw-50-move :draw-agreed) "1/2-1/2")
                      (t "*")))
               (reason (case st
                         (:checkmate "checkmate")
                         (:stalemate "stalemate")
                         (:draw-material "insufficient material")
                         (:draw-repetition "threefold repetition")
                         (:draw-50-move "50-move rule")
                         (:draw-agreed "agreement")
                         (:resigned "resignation")
                         (:timeout "Time forfeit")
                         (t "unterminated")))
               (pgn (cs-pgn-text 1 w-lbl b-lbl res reason texts lp
                                 :event "Chaturanga" :site (or (the my-table-name) "?"))))
          (the seen)
          (the review-ply)
          (with-lhtml-string ()
            (if (null texts)
                (htm (:p :class "chess-note" "No moves yet."))
                (htm (:div :class "chess-replay-bar" :role "group" :aria-label "Move replay controls"
                       (:button :type "button" :id "chess-rev-start" :aria-label "Start position" :title "Start position"
                                :disabled (when (zerop ep) "disabled")
                                :onclick (the (gdl-ajax-call :function-key :review-start))
                                "|<")
                       (:button :type "button" :id "chess-rev-prev" :aria-label "Previous move" :title "Previous move (Left arrow)"
                                :disabled (when (zerop ep) "disabled")
                                :onclick (the (gdl-ajax-call :function-key :review-prev))
                                "<")
                       (:button :type "button" :id "chess-rev-next" :aria-label "Next move" :title "Next move (Right arrow)"
                                :disabled (when (>= ep lp) "disabled")
                                :onclick (the (gdl-ajax-call :function-key :review-next))
                                ">")
                       (:button :type "button" :id "chess-rev-live" :aria-label "Live position" :title "Back to live"
                                :disabled (when (>= ep lp) "disabled")
                                :onclick (the (gdl-ajax-call :function-key :review-live))
                                ">|"))
                     (:table :class "chess-moves-list"
                       (loop for tail on texts by #'cddr
                             for n from 1
                             for wp = (1- (* 2 n))
                             for bp = (* 2 n)
                             do (htm (:tr (:td :class "chess-mn" (fmt "~d." n))
                                          (:td (:button :type "button"
                                                        :class (if (= ep wp) "chess-move-btn on" "chess-move-btn")
                                                        :data-ply (format nil "~d" wp)
                                                        :aria-current (when (= ep wp) "step")
                                                        :onclick (the (gdl-ajax-call :function-key :set-review-ply :arguments (list wp)))
                                                        (str (cs-esc (first tail)))))
                                          (:td (when (second tail)
                                                 (htm (:button :type "button"
                                                               :class (if (= ep bp) "chess-move-btn on" "chess-move-btn")
                                                               :data-ply (format nil "~d" bp)
                                                               :aria-current (when (= ep bp) "step")
                                                               :onclick (the (gdl-ajax-call :function-key :set-review-ply :arguments (list bp)))
                                                               (str (cs-esc (second tail)))))))))))
                     (:details :class "chess-pgn-box"
                       (:summary "PGN")
                       (:textarea :id "chess-pgn-text" :readonly "readonly" :rows "6" (str (cs-esc pgn)))
                       (:div :class "chess-row"
                         (:button :type "button" :onclick "window.chessCopyPgn&&window.chessCopyPgn(this)"
                                  "Copy PGN")))))))))
   (info-html
    (let* ((tbl (the shared))
           (me (the visitor-id)))
      (the seen)
      (with-lhtml-string ()
        (let* ((cap (the-object tbl game captured-info))
               (by-w (getf cap :by-white))
               (by-b (getf cap :by-black))
               (diff (getf cap :diff)))
          (when (or by-w by-b (not (zerop diff)))
            (htm (:div :class "chess-captured" :aria-label "Captured pieces"
                   (:span :class "chess-cap-side"
                          (:span :class "chess-cap-lbl" "White:")
                          (dolist (p by-w) (htm (str (cs-piece-svg p))))
                          (when (plusp diff) (htm (:span :class "chess-mat-diff" (fmt "+~d" diff)))))
                   (:span :class "chess-cap-side"
                          (:span :class "chess-cap-lbl" "Black:")
                          (dolist (p by-b) (htm (str (cs-piece-svg p))))
                          (when (minusp diff) (htm (:span :class "chess-mat-diff" (fmt "+~d" (- diff))))))))))
        (:p :style "color:#666"
            (str (format nil "Table: ~a~@[ · ~a~]"
                         (cs-esc (the my-table-name))
                         (when (the-object tbl time-control)
                           (cs-time-control-label (the-object tbl time-control))))))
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
        (let ((mine (the (my-color)))
              (uo (the-object tbl undo-offer))
              (dof (the-object tbl draw-offer)))
          (when (and mine uo (eq (the-object tbl game-status) :playing))
            (if (eq uo mine)
                (htm (:p :style "color:#1d4ed8;font-weight:600"
                         "Undo requested (waiting for opponent). "
                         (:button :type "button" :style *cs-btn*
                                  :onclick (the (gdl-ajax-call :function-key :decline-undo :form-controls (list (the act-key-control))))
                                  "Cancel")))
                (htm (:p :style "color:#1d4ed8;font-weight:600"
                         (fmt "~a requests an undo. " (if (eq uo :white) "White" "Black"))
                         (:button :type "button" :style (concatenate 'string *cs-btn* ";background:#047857")
                                  :onclick (the (gdl-ajax-call :function-key :accept-undo :form-controls (list (the act-key-control))))
                                  "Accept undo")
                         (:button :type "button" :style *cs-btn*
                                  :onclick (the (gdl-ajax-call :function-key :decline-undo :form-controls (list (the act-key-control))))
                                  "Decline")))))
          (when (and mine dof (eq (the-object tbl game-status) :playing))
            (if (eq dof mine)
                (htm (:p :style "color:#1d4ed8;font-weight:600"
                         "Draw offered (waiting for opponent). "
                         (:button :type "button" :style *cs-btn*
                                  :onclick (the (gdl-ajax-call :function-key :decline-draw :form-controls (list (the act-key-control))))
                                  "Cancel")))
                (htm (:p :style "color:#1d4ed8;font-weight:600"
                         (fmt "~a offers a draw. " (if (eq dof :white) "White" "Black"))
                         (:button :type "button" :style (concatenate 'string *cs-btn* ";background:#047857")
                                  :onclick (the (gdl-ajax-call :function-key :accept-draw :form-controls (list (the act-key-control))))
                                  "Accept draw")
                         (:button :type "button" :style *cs-btn*
                                  :onclick (the (gdl-ajax-call :function-key :decline-draw :form-controls (list (the act-key-control))))
                                  "Decline")))))
          ;; public-30: a redo asked for, as an undo is
          (let ((ro (the-object tbl redo-offer)))
            (when (and mine ro (eq (the-object tbl game-status) :playing))
              (if (eq (first ro) mine)
                  (htm (:p :style "color:#1d4ed8;font-weight:600"
                           "Redo requested (waiting for opponent). "
                           (:button :type "button" :style *cs-btn*
                                    :onclick (the (gdl-ajax-call :function-key :decline-redo :form-controls (list (the act-key-control))))
                                    "Cancel")))
                  (htm (:p :style "color:#1d4ed8;font-weight:600"
                           (fmt "~a asks to redo ~:[the last undo~;every move taken back~]. "
                                (if (eq (first ro) :white) "White" "Black") (second ro))
                           (:button :type "button" :style (concatenate 'string *cs-btn* ";background:#047857")
                                    :onclick (the (gdl-ajax-call :function-key :accept-redo :form-controls (list (the act-key-control))))
                                    "Accept redo")
                           (:button :type "button" :style *cs-btn*
                                    :onclick (the (gdl-ajax-call :function-key :decline-redo :form-controls (list (the act-key-control))))
                                    "Decline")))))))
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
                   ;; public-30: shown while there are moves Undo took back
                   (cond ((the-object tbl replaying)
                          (htm (:span :class "chess-replaying" :style "margin-right:8px;color:#2563eb;font-weight:600" "Replaying...")))
                         ((and (the-object tbl redo) (null (the-object tbl redo-offer))
                               (eq (the-object tbl game-status) :playing))
                          (htm (:button :type "button" :style *cs-btn*
                                        :onclick (the (gdl-ajax-call :function-key :redo-move :form-controls (list (the act-key-control))))
                                        "Redo")
                               (:button :type "button" :style *cs-btn*
                                        :onclick (the (gdl-ajax-call :function-key :redo-all :form-controls (list (the act-key-control))))
                                        "Redo all"))))
                   (when (and (the-object tbl both-seated?) (eq (the-object tbl game-status) :playing))
                     (htm (:button :type "button" :style (concatenate 'string *cs-btn* ";background:#b91c1c")
                                   :onclick (concatenate 'string
                                                         "if(window.chessArm&&!window.chessArm(this,'Resign? Tap again'))return false;"
                                                         (the (gdl-ajax-call :function-key :resign-game :form-controls (list (the act-key-control)))))
                                   "Resign")
                          (when (and (the-object tbl (two-humans?)) (null (the-object tbl draw-offer)))
                            (htm (:button :type "button" :style *cs-btn*
                                          :onclick (the (gdl-ajax-call :function-key :offer-draw :form-controls (list (the act-key-control))))
                                          "Offer draw")))))
                   (:button :type "button" :style *cs-btn*
                            :onclick (the (gdl-ajax-call :function-key :leave-seat :form-controls (list (the act-key-control))))
                            "Leave seat")))
            (let ((free (find-if (lambda (x) (null (the-object x holder))) (list-elements (the-object tbl seats)))))
              (when (and free (not (the (my-color))) me (not (the (held-here?))))
                (htm (:button :type "button" :style *cs-btn*
                              :onclick (the (gdl-ajax-call :function-key :take-free :form-controls (list (the act-key-control))))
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
                                       (t (case (getf r :status)
                                            (:checkmate (format nil "Checkmate: ~a won" (if (eq (getf r :turn) :white) "Black" "White")))
                                            (:stalemate "Stalemate: a draw")
                                            (:draw-material "Draw: insufficient material")
                                            (:draw-repetition "Draw: threefold repetition")
                                            (:draw-50-move "Draw: 50-move rule")
                                            (:draw-agreed "Draw by agreement")
                                            (:resigned (format nil "~a resigned: ~a won"
                                                               (if (eq (getf r :resigned-by) :white) "White" "Black")
                                                               (if (eq (getf r :resigned-by) :white) "Black" "White")))
                                            (:timeout (format nil "Time out: ~a won"
                                                              (if (eq (getf r :timeout-loser) :white) "Black" "White")))
                                            (t "Finished"))))))
                          (htm (:div :class "chess-game-row" :data-table (cs-esc name)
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
                                                   :onclick (the (gdl-ajax-call :function-key :take-seat :arguments (list name) :form-controls (list (the act-key-control))))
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
          (the review-ply)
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
                         :data-table (cs-esc (or (the my-table-name) ""))
                         :style "width:100%;max-width:560px;padding:8px;font-size:16px;border:1px solid #93c5fd;border-radius:6px;box-sizing:border-box")
                 (:p :style "margin-top:10px"
                     (:button :type "button" :style *cs-btn* :onclick "window.chessCopy()" "Copy"))
                 (:p :class "chess-local-note" :style "display:none;color:#b91c1c;margin-top:6px"
                     "This link works only on this computer. Open this page by the computer's network address instead, then send the new link."))))
            ;; chess clocks (when a time control is active on this table)
            (when (the-object tbl time-control)
              (multiple-value-bind (w-ms b-ms run?) (the-object tbl (clock-remaining-ms))
                (let* ((turn (the-object tbl turn))
                       (w-cls (format nil "chess-clock chess-clock-w~a~a~a"
                                      (if (and run? (eq turn :white)) " active" "")
                                      (if (and (< w-ms 30000) (>= w-ms 10000)) " low" "")
                                      (if (< w-ms 10000) " crit" "")))
                       (b-cls (format nil "chess-clock chess-clock-b~a~a~a"
                                      (if (and run? (eq turn :black)) " active" "")
                                      (if (and (< b-ms 30000) (>= b-ms 10000)) " low" "")
                                      (if (< b-ms 10000) " crit" ""))))
                  (htm (:div :id "chess-clocks" :class "chess-clocks" :role "region" :aria-label "Chess clocks"
                             :data-clock-w (format nil "~d" w-ms)
                             :data-clock-b (format nil "~d" b-ms)
                             :data-clock-turn (if (eq turn :white) "white" "black")
                             :data-clock-run (if run? "1" "0")
                             :data-clock-stamp (format nil "~d" (cs-now-ms))
                             :data-clock-tc (cs-esc (cs-time-control-label (the-object tbl time-control)))
                             (:div :class w-cls :data-clock-side "white"
                                   (:span :class "chess-clock-side"
                                          (:span :class "chess-clock-dot" :aria-hidden "true")
                                          (:span "White"))
                                   (:span :class "chess-clock-val" (str (cs-format-clock-ms w-ms))))
                             (:div :class b-cls :data-clock-side "black"
                                   (:span :class "chess-clock-side"
                                          (:span :class "chess-clock-dot" :aria-hidden "true")
                                          (:span "Black"))
                                   (:span :class "chess-clock-val" (str (cs-format-clock-ms b-ms)))))))))
            ;; move-history replay banner (per-page; does not affect opponent or live game)
            (when (the (reviewing?))
              (let ((ep (the (effective-ply))) (lp (the (live-ply))))
                (htm (:div :id "chess-review-banner" :class "chess-review-banner" :role "status"
                           (:span (fmt "Viewing move ~d of ~d" ep lp))
                           (:button :type "button" :id "chess-review-live-btn" :class "chess-review-live-btn"
                                    :onclick (the (gdl-ajax-call :function-key :review-live))
                                    "Back to live")))))
            ;; a short message from the board (the Check pill moved to the bar in public-21), over
            ;; the board in both views, where a hand on the board does not cover it; two lines
            ;; tall always (the layout's #chess-local-msg), so the castling hint does not shift
            ;; the board under the finger
            (:p :id "chess-local-msg" :role "status" :style "color:#b91c1c;margin:0")
            ;; the flat board; hidden while the 3D board is shown in its place (public-16)
            (:div :id "chess-2d-wrap" (str (the board-html)))))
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
       (cond ((and (stringp k) (the visitor-id) (string= k (the visitor-id))) t)
             ((and (null (the bound-key)) (cs-valid-key? k))
              (the (set-slot! :bound-key k))
              t)
             (t nil))))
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
           ;; a review ends when the game is no longer the one being reviewed with moves
           ;; added (an undo, a new game): its ply would otherwise come back into force,
           ;; on another game, once that game grew past it
           (let ((old (first (the seen))) (new (first snap)))
             (when (and (the review-ply)
                        (or (< (length new) (length old))
                            (not (equal old (subseq new 0 (length old))))))
               (the (set-slot! :review-ply nil))))
           (the (set-slot! :selected nil))
           (the (set-slot! :notice "")))
         (the (set-slot! :seen snap)))
       (the (update-scene-side!))))
   (live-ply ()
     (if (the shared) (length (the-object (the shared) game moves)) 0))
   (effective-ply ()
     (let ((rp (the review-ply)) (lp (the (live-ply))))
       (if (and (integerp rp) (<= 0 rp) (< rp lp)) rp lp)))
   (reviewing? ()
     (and (the shared) (integerp (the review-ply)) (< (the review-ply) (the (live-ply)))))
   (set-review-ply (ply)
     (when (the shared)
       (let ((n (cs-int ply)) (lp (the (live-ply))))
         (the (set-slot! :selected nil))
         (the (set-slot! :review-ply (if (and n (>= n 0) (< n lp)) n nil)))))
     nil)
   (step-review (delta)
     (when (the shared)
       (let* ((d (or (cs-int delta) 0))
              (lp (the (live-ply)))
              (cur (the (effective-ply)))
              (nxt (max 0 (min lp (+ cur d)))))
         (the (set-slot! :selected nil))
         (the (set-slot! :review-ply (if (< nxt lp) nxt nil)))))
     nil)
   (review-start () (the (set-review-ply 0)))
   (review-prev () (the (step-review -1)))
   (review-next () (the (step-review 1)))
   (review-live () (the (set-review-ply nil)))
   (heal-board! ()
     ;; public-21: a page whose cached board disagrees with the table about its move buttons (a
     ;; table change that raced the board's computation; seen in a game against the computer) is
     ;; re-synced.  *cs-board-heals* counts them
     (let* ((tbl (the shared))
            (should (and tbl (not (the (reviewing?))) (the (my-color)) (the-object tbl (may-move? (the visitor-id))) t))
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
     (the (set-slot! :review-ply nil))
     (the (set-slot! :my-table-name name)))
   (register-name! ()
     ;; remember the visitor's typed name under the visitor key; true when it changed
     (let ((me (the visitor-id))
           (n (string-trim " " (or (the name-control value) ""))))
       (when (and me (plusp (length n)))
         (let ((n (subseq n 0 (min 24 (length n)))))
           (unless (equal n (cs-holder-name me))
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
     (when (the (act-ok?))
       (the (register-name!))
       (the (set-slot! :watch-only nil))
       (let ((me (the visitor-id)))
         (when me
           (let ((name (cs-fresh-table-name)))
             (when (the shared) (the-object (the shared) (leave! me)))
             (the (switch-table! name))
             (the-object (the table-control) (set-slot! :value name))
             (let ((tbl (the shared)))
               (the-object tbl (watch! self))
               (the-object tbl (set-time-control! (the friend-clock-control value)))
               (the-object tbl (take! me :white))
               (the (set-slot! :selected nil))
               (the (set-slot! :review-ply nil))
               (the (set-slot! :notice ""))
               (the (sync!)))))))
     nil)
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
     (when (or (null color) (the (act-ok?)))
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
           (the (sync!)))))
     nil)
   (sit-white () (the (join-table :white)))
   (play-computer (color)
     (when (the (act-ok?))
       (the (register-name!))
       (the (set-slot! :watch-only nil))
       ;; with a table named in the join field, or the visitor's own table, the game is there;
       ;; with neither, a new table of its own (public-13: an empty field meant the shared
       ;; "table-1", where a second visitor found the seat taken)
       (let ((name (let ((raw (string-trim " " (or (the table-control value) ""))))
                     (cond ((plusp (length raw)) (cs-clean-name raw))
                           ((the my-table-name))
                           (t (let ((fresh (cs-fresh-table-name)))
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
           (when (null (the-object tbl game moves))
             (the-object tbl (set-time-control! (the computer-clock-control value))))
           (the (set-slot! :review-ply nil))
           (the (set-slot! :notice
                           (cond ((eq :taken (the-object tbl (take! me color))) "That seat is taken.")
                                 ((eq :taken (the-object tbl (seat-computer! (cs-other color) strength)))
                                  "The other seat is taken.")
                                 (t ""))))
           (the (sync!))
           (the (heal-board!)))))
     nil)
   (play-white-vs-computer () (the (play-computer :white)))
   (sync-exp! ()
     (let* ((e (cs-current-experiment))
            (live (and e (the-object e live)))
            (live-snap (and e (list e (the-object e state) (getf live :game) (getf live :plies))))
            (log-snap (and e (list e (the-object e state) (length (the-object e records))))))
       (unless (equal live-snap (the exp-live-seen)) (the (set-slot! :exp-live-seen live-snap)))
       (unless (equal log-snap (the exp-log-seen)) (the (set-slot! :exp-log-seen log-snap)))))
   (watch-experiment ()
     (cs-exp-watch! self)
     (the (sync-exp!))
     nil)
   (run-experiment ()
     (cs-exp-watch! self)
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
     (cs-exp-watch! self)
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
         (dolist (pg (cs-with-lock (copy-list (the-object tbl watchers))))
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
     (when (and (stringp name) (cs-lookup-table (cs-clean-name name)))
       (the-object (the table-control) (set-slot! :value (cs-clean-name name)))
       (the (set-slot! :show-games nil))
       (the (watch)))
     nil)
   (take-seat (name)
     ;; Take the open seat from the Games list: the one free seat if it is still free (the
     ;; take is under the table's lock); else back to the list, saying so, with Watch there
     (when (the (act-ok?))
       (let ((tbl (and (stringp name) (cs-lookup-table (cs-clean-name name)))) (me (the visitor-id)))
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
                   (the (sync!))))))))
     nil)
   (leave-seat ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (leave! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (poll ()
     ;; heartbeat: count it, refresh active table and (only when subscribed) experiment
     (the (set-slot! :beat (1+ (the beat))))
     (when (the show-games) (the (refresh-games!)))
     (when (cs-with-lock (member self *cs-exp-watchers*))
       (the (sync-exp!)))
     (when (the shared)
       (the-object (the shared) (watch! self))
       (the-object (the shared) (touch! (the visitor-id)))
       (the-object (the shared) (sweep!))
       (the-object (the shared) (maybe-think!))
       (the (sync!))
       (the (heal-board!)))
     (ignore-errors (sheet-changed! self))
     (when (and (the (register-name!)) (the shared))
       (the-object (the shared) (notify!)))
     nil)
   (play-move (from to &optional promo)
     ;; a move chosen on the page (click-click or drag); the table checks legality and turn
     (let ((from (cs-int from)) (to (cs-int to)))
       (when (and (the shared) (the (act-ok?)) (the (my-color)) from to (<= 0 from 63) (<= 0 to 63))
         (the (sync!))
         (let ((r (the-object (the shared) (play! (the visitor-id) from to promo))))
           (the (set-slot! :notice (case r (:ok "") (:timeout "Time expired.") (t "Move refused."))))
           (the (set-slot! :review-ply nil))
           (the (set-slot! :selected nil)))
         (the (sync!))))
     nil)
   ;; New game and Undo are for the two seated players only: a watcher (anyone on the Games
   ;; list) could otherwise wipe or take back moves in another person's game (public-18c)
   (new-game ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (new-game!))
       (the (set-slot! :selected nil))
       (the (set-slot! :review-ply nil))
       (the (sync!)))
     nil)
   (undo-move ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (request-undo! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (accept-undo ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (accept-undo! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (decline-undo ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (decline-undo! (the visitor-id)))
       (the (sync!)))
     nil)
   ;; public-30: Redo and Redo all, for the two seated players as Undo is
   (redo-move ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (request-redo! (the visitor-id) nil))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (redo-all ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (request-redo! (the visitor-id) t))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (accept-redo ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (accept-redo! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (decline-redo ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (decline-redo! (the visitor-id)))
       (the (sync!)))
     nil)
   (resign-game ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (resign! (the visitor-id)))
       (the (set-slot! :selected nil))
       (the (sync!)))
     nil)
   (offer-draw ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (offer-draw! (the visitor-id)))
       (the (sync!)))
     nil)
   (accept-draw ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (accept-draw! (the visitor-id)))
       (the (sync!)))
     nil)
   (decline-draw ()
     (when (and (the shared) (the (act-ok?)) (the (my-color)))
       (the-object (the shared) (decline-draw! (the visitor-id)))
       (the (sync!)))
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
   (friend-clock-control :type 'menu-form-control
                         :default "none" :domain :string :size 1 :ajax-submit-on-change? t
                         :choice-plist (loop for tc in *cs-time-controls* append (list (first tc) (second tc))))
   (computer-clock-control :type 'menu-form-control
                           :default "none" :domain :string :size 1 :ajax-submit-on-change? t
                           :choice-plist (loop for tc in *cs-time-controls* append (list (first tc) (second tc))))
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
   (shape-control :type 'text-form-control
                  :default "" :domain :string :ajax-submit-on-change? t)
   (my-pieces-section :type 'base-html-div :inner-html (the my-pieces-html))
   (print-control :type 'text-form-control
                  :default "" :domain :string :ajax-submit-on-change? t)
   (my-print-section :type 'base-html-div :inner-html (the my-print-html))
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
