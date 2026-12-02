;;; doors.lisp -- the files the page fetches through the files door: skies, board and piece textures, the pieces' meshes, and their addresses.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

(defparameter *cs-skies*
  '(("park-midday" "Park, midday" "0.585 0.67 0.36")
    ("park-golden-hour" "Park, golden hour" "0.384 0.393 0.213")
    ("park-overcast" "Park, overcast" "0.459 0.615 0.292")
    ("mountains" "Mountain meadow" "0.401 0.499 0.27")
    ("ocean" "Headland over the sea" "0.523 0.548 0.364")
    ("lake-garden-morning" "Lake garden, morning" "0.352 0.45 0.286")
    ("charbagh-garden" "Charbagh garden" "0.458 0.531 0.362")
    ("canal-city" "Canal quay" "0.372 0.421 0.474")
    ;; public-19: space, a ship's bridge, Mars
    ("deep-space" "Deep space" "0.2 0.2 0.22" :space)
    ("orbit" "High orbit" "0.2 0.2 0.22" :space)
    ("starship-bridge" "Starship bridge" "0.159 0.136 0.155" :indoor
     "Sky based on artwork made with Grok (xAI).")
    ("mars-dust-sky" "Mars, dusty sky" "0.45 0.365 0.303" nil
     "Sky based on a NASA/JPL-Caltech/MSSS image (Curiosity, PIA20332).")
    ("mars-violet-sky" "Mars, violet sky" "0.609 0.368 0.347" nil
     "Sky based on a NASA/JPL-Caltech/MSSS image (Curiosity, PIA20332).")
    ;; public-20: no sky at all -- the headset's passthrough shows the real room
    ("room" "Your room: passthrough (best on Quest 3)" "0 0 0" :ar))
  "The skies of the 3D board: the set's name, its label in the menu, the ground's
diffuseColor measured from the set's own ground (two raised after the in-page look, where
the page's lights made the plane read darker than the photo ground), then optionally its
kind and its credit line.  Kind :space has no ground: at life size the lawn goes and the
board stands on a round stone platform; :indoor gives a round floor of the room's color that
fades into the sky's own; :ar (public-20) has no file and no ground: the headset session is
asked as immersive-ar, and the passthrough shows the real room around the board.  A
credit line shows under the 3D board while a set made from someone else's image is chosen.
Each set is one file, <set>-sky.jpg: its six 1024 px faces in a 3 x 2 grid (front back
left, then right top bottom), which the page's script cuts apart.  Made by us with an
open-weights model (FLUX.2 klein 4B, Apache-2.0); the seeded ones are credited.")

(defparameter *cs-board-files* '("board-light.jpg" "board-dark.jpg" "board-border.jpg" "table-baize.jpg")
  "The 3D board's textures (public-16, from tmp-shots/chess-textures, tileable, 1024 px): maple
for the light squares, walnut for the dark, mahogany for the border, green baize for the
ground at table-top size.  The page's script puts them on the board's boxes.")

;;; public-24: the pieces' textures.  Two atlas files, one per side, each 1024 x 2048: the indoor
;;; material on top, the outdoor one below (White boxwood over carrara, Black walnut over
;;; nero-marquina with its levels lifted, out = 46 + 0.82 v); each half holds its material tiled
;;; K x K (wood 4, stone 3), so a tile is about 350 mm (wood) or 467 mm (stone) on a piece.
;;; Outdoor skies take the stone, indoor ones (the starship bridge, passthrough, no sky) the wood.
;;; The size heading's data-tex gives the two files and the mode; the script below binds them.
(defparameter *cs-piece-tex-files* '("pieces-white.jpg" "pieces-black.jpg")
  "The pieces' texture atlases (public-24), made by tmp-shots/chess-lab/mkatlas.js.")

(defun cs-tex-indoor? (key)
  "True for a sky the pieces take their indoor (wood) texture under: a set of kind :indoor,
passthrough (:ar), or no sky."
  (let ((s (assoc key *cs-skies* :test #'equal)))
    (or (null s) (member (fourth s) '(:indoor :ar)))))

(defun cs-tex-data (key)
  "The size heading's data-tex for sky KEY: the White and the Black atlas's addresses, then
indoor or outdoor."
  (cs-amp (format nil "~{~a~^ ~} ~:[outdoor~;indoor~]"
                  (mapcar #'cs-sky-url *cs-piece-tex-files*) (cs-tex-indoor? key))))

(defparameter *cs-piece-files* '((:fine . "pieces-fine.json") (:coarse . "pieces-coarse.json"))
  "The pieces' meshes by detail (public-18): (cs-piece-json DETAIL) written to the file, which
the lab's files door serves; cs-write-piece-files in piece-files.lisp makes them in-house.")

(defun cs-piece-data ()
  "The size heading's data-pieces: the fine and the coarse meshes' addresses, space-separated."
  (cs-amp (format nil "~{~a~^ ~}" (mapcar (lambda (f) (cs-sky-url (cdr f))) *cs-piece-files*))))

(defun cs-board-data ()
  "The size heading's data-board: the four textures' addresses, space-separated."
  (cs-amp (format nil "~{~a~^ ~}" (mapcar #'cs-sky-url *cs-board-files*))))

(defun cs-sky-files ()
  "Every sky's file name, for the app's public-files (the passthrough choice has none)."
  (loop for s in *cs-skies* unless (eq (fourth s) :ar) collect (format nil "~a-sky.jpg" (first s))))

(defun cs-sky-url (name)
  "The address of the uploaded file NAME: the lab's own-file-url when this file is
compiled in a session or deployment (found at run time, so the file also loads in-house
under an older lab), else the in-house folder."
  (let ((f (and (find-package :prompt-lab) (find-symbol "OWN-FILE-URL-FOR" :prompt-lab))))
    (or (and f (fboundp f)
             (ignore-errors (funcall f (package-name (symbol-package 'cs-sky-url)) name)))
        (format nil "/chaturanga-files/~a" name))))

(defun cs-sky-data (key)
  "The size heading's data-sky for sky KEY: the set's file's address, the ground's r g b,
then its kind (space, indoor, or nothing), space-separated, & written as &amp; (the page
writes attributes as they are); empty for no sky."
  (let ((s (assoc key *cs-skies* :test #'equal)))
    (cond ((null s) "")
          ;; passthrough: no file; the fifth word tells the page's script
          ((eq (fourth s) :ar) "- 0 0 0 ar")
          (t (cs-amp (format nil "~a ~a~@[ ~(~a~)~]" (cs-sky-url (format nil "~a-sky.jpg" (first s))) (third s)
                             (fourth s)))))))

(defun cs-sky-credit (key)
  "The credit line of sky KEY, or nil."
  (fifth (assoc key *cs-skies* :test #'equal)))

(defun cs-amp (s)
  "S with each & written as &amp;."
  (with-output-to-string (o)
    (loop for c across s do (if (char= c #\&) (write-string "&amp;" o) (write-char c o)))))
