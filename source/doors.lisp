;;; doors.lisp -- the files the page fetches through the files door: skies, board and piece textures, the pieces' meshes, and their addresses.
;;; Chaturanga, chess in Gendl.  AGPL-3.0-or-later.  The deployable single file is these files
;;; joined in file-ordering.sexp order, each from the line after its in-package form (build/handover.lisp).

(in-package :chaturanga)

(defparameter *cs-skies*
  (append (copy-tree *sky-sets*)
          ;; public-20: no sky at all -- the headset's passthrough shows the real room
          (list (list "room" "Your room: passthrough (best on Quest 3)" "0 0 0" :ar)))
  "The skies of the 3D board: the sky-textures library's sets (*sky-sets*: the set's name, its
label in the menu, the ground's diffuseColor, then optionally its kind and its credit line),
then the passthrough choice.  Kind :space has no ground: at life size the lawn goes and the
board stands on a round stone platform; :indoor gives a round floor of the room's color that
fades into the sky's own; :ar (public-20) has no file and no ground: the headset session is
asked as immersive-ar, and the passthrough shows the real room around the board.  A credit
line shows under the 3D board while a set made from someone else's image is chosen.  Each
set is one file, <set>-sky.jpg: its six 1024 px faces in a 3 x 2 grid, which the page's
script cuts apart.")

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

(defparameter *cs-print-file* "pieces-print.json"
  "The pieces as closed solids for 3D printing, one file the lab's files door serves beside the
piece meshes: each kind's height in mm, its vertices in whole microns and its triangles.
cs-write-print-files in print-files.lisp makes it in-house; the page writes a kind's STL from it.")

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
