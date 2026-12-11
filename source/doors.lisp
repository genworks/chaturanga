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
cs-write-print-files in print-files.lisp makes it in-house; the page writes a kind's STL from it.
The standard set only: a piece in a page's own shape comes from cs-print-kind-json.")

;;; A piece in a page's own shape, for its STL: the page's 3D view shows the pieces in the
;;; shape its Piece shapes sliders set (the app's my-pieces section), and its STL is that piece.
;;; The server makes the solid when the page asks (the app's print field and my-print section),
;;; from what that piece takes of the shape, keeps the last few it made, and makes one at a
;;; time.  About a quarter of a second a piece, half a second for the largest queen.

(defun cs-print-kind-name (kind)
  "KIND's name in *cs-print-kinds* (king for #\\K), or nil for a character that is not a piece."
  (cdr (assoc kind *cs-print-kinds*)))

(defun cs-print-shape (kind shape)
  "What KIND's piece takes of SHAPE (cs-clean-shape's plist), as a plist in *cs-shape-spec*'s
order: its height and girth and its own parameter (the king's cross, the queen's crown, the
rook's battlements, the bishop's cut, the pawn's head), each only when it is not the standard;
nil when the piece stays standard."
  (let ((own (case kind (#\K :cross) (#\Q :crown) (#\R :merlons) (#\B :cut) (#\P :pawn-head))))
    (loop for (name nil nil nil nil nil default) in *cs-shape-spec*
          for value = (getf shape name default)
          when (and (member name (list :height :girth own)) (/= value default))
            append (list name value))))

(defun cs-print-shape-text (shape)
  "SHAPE's letters and numbers, only the parameters it names, in *cs-shape-spec*'s order
(h105k120): cs-print-shape's plist written as the shape field writes it."
  (format nil "~{~a~}" (loop for (name letter) in *cs-shape-spec*
                             for value = (getf shape name)
                             when value collect (format nil "~a~d" letter value))))

(defun cs-print-stl-name (kind shape)
  "The file name a page gives KIND's STL in SHAPE: chaturanga-king.stl for the standard piece,
chaturanga-king-h105k120.stl for a shape (only what the piece takes of it)."
  (let ((sh (cs-print-shape kind shape)))
    (cs-print-file-name (format nil "~a~@[-~a~]" (or (cs-print-kind-name kind) "piece")
                                (and sh (cs-print-shape-text sh))))))

(defvar *cs-print-lock* (bt:make-lock "chess-print")
  "Held while a shaped solid is looked up or made: one at a time, so a burst of asks waits in
line rather than running Manifold side by side.")

(defvar *cs-print-cache* nil
  "The shaped solids made lately, newest first: (key . text), the key the kind and the text of
what it takes of the shape (Kh105k120), the text cs-print-kind-json's.")

(defparameter *cs-print-cache-size* 48
  "How many shaped solids the server keeps, about 130 KB of text each.")

(defvar *cs-print-made* 0
  "How many shaped solids this server has made, kept or not (the tests count them).")

(defvar *cs-print-error* nil
  "The last error making a shaped solid, as text (Manifold's library missing, say), or nil.")

(defun cs-print-kind-json (kind shape)
  "The text a page writes KIND's STL from when its pieces are in SHAPE (cs-clean-shape's
plist): cs-print-json's, for that one kind, its solid made here by cs-print-solid and kept
among the last *cs-print-cache-size*.  Nil for a KIND that is not one of *cs-print-kinds*, for
a shape that leaves the piece standard (the page has the standard piece in its file), and when
the solid cannot be made or is not closed (*cs-print-error* says why)."
  (let ((sh (and (cs-print-kind-name kind) (cs-print-shape kind shape))))
    (when sh
      (let ((key (format nil "~a~a" kind (cs-print-shape-text sh))))
        (bt:with-lock-held (*cs-print-lock*)
          (let ((hit (assoc key *cs-print-cache* :test #'string=)))
            (if hit
                (progn (setq *cs-print-cache* (cons hit (remove hit *cs-print-cache* :test #'eq)))
                       (cdr hit))
                (let ((text (handler-case
                                (multiple-value-bind (solid points tris report) (cs-print-solid kind :shape sh)
                                  (incf *cs-print-made*)
                                  (if (cs-print-closed? (getf report :check))
                                      (cs-print-json (list (list kind (cs-print-kind-name kind) solid points tris report)))
                                      (progn (setq *cs-print-error* (format nil "~a is not closed: ~s" key (getf report :check)))
                                             nil)))
                              (error (e) (setq *cs-print-error* (format nil "~a: ~a" key e)) nil))))
                  (when text
                    (push (cons key text) *cs-print-cache*)
                    (when (> (length *cs-print-cache*) *cs-print-cache-size*)
                      (setq *cs-print-cache* (subseq *cs-print-cache* 0 *cs-print-cache-size*))))
                  text))))))))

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
