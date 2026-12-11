# Chaturanga

Chess written in Gendl: two people in two browsers, or one against the
computer, on a flat board, a 3D park board, or in a headset (WebXR).
AGPL-3.0-or-later.

The flat board's Classic pieces are adapted from the chess set by
Colin M.L. Burnett (Wikimedia Commons) and are used under the 3-clause
BSD license; his notice is in `source/flat-board.lisp`, beside the
drawings.

## The code

A cl-lite codebase.  The files in `source/`, in the order
`source/file-ordering.sexp` gives:

| File | What it holds |
|---|---|
| `package.lisp` | the `chaturanga` package |
| `rules.lisp` | squares and moves, the pieces as objects, attacks, pins, checks |
| `engine.lisp` | the computer player: evaluation, move ordering, the search |
| `position.lisp` | a position as a tree of Gendl objects, and the game |
| `table.lisp` | the shared table: seats, locks, the search slots, the registry |
| `experiment.lisp` | computer against computer: games, records, PGN |
| `solids.lisp` | the 3D pieces as NURBS solids, their mesh generator, and the closed solids for printing |
| `flat-board.lisp` | the flat board: piece drawings and its script |
| `three-d.lisp` | the 3D board and the headset: its script, piece textures |
| `doors.lisp` | the files the page fetches: skies, textures, meshes; a piece's print solid in a page's own shape |
| `page.lisp` | the page's parts: landing, Games list, bar, menu, scripts |
| `app.lisp` | the app object, the one form that names the Prompt Lab |

`chaturanga.asd` is generated from the `.sexp` files beside it by
`(gdl:cl-lite "<this directory>/" :create-asd-file? t)`.  Never edit
it by hand: change the `.sexp` files and generate it again.

## Loading it

In a Gendl image with the Prompt Lab loaded (`prompt-lab` from the
genworks/demos repository; the app object is a `prompt-lab:web-app`),
with a checkout of genworks/sky-textures (the skies) beside this one:

```lisp
(load "<this directory>/load.lisp")   ; compiles and loads source/, publishes /chaturanga
```

or through ASDF, with this directory on the source registry:
`(asdf:load-system :chaturanga)`.

## The single file

The Prompt Lab deploys one model file with no package forms.
`build/handover.lisp` makes it from `source/`: the files in order,
`package.lisp` left out, each from the line after its `in-package`
form, with one comment line naming the commit first.  The libraries'
files the app needs come ahead of them (today sky-textures'
`sets.lisp`), each the same way.  It is a build
product, never committed:

```lisp
(load "build/handover.lisp")
(chaturanga-build:write-handover "/tmp/chaturanga.lisp" :commit "<sha>")
```

`admit.lisp` runs the lab's admission checks on such a file.

## The pieces' files

The page loads the skies, the board and piece textures, the pieces'
meshes and the print solids from `/chaturanga-files/`.  The skies come
from genworks/sky-textures; the rest are in `assets/`: the board and
table textures, the pieces' texture atlases, `pieces-fine.json` and
`pieces-coarse.json` (written by `piece-files.lisp` from `solids.lisp`),
`pieces-print.json` (the closed solids a visitor's STL is written from,
by `print-files.lisp`) and `chess-3d.jpg`.  A visitor whose 3D view shows
the pieces in a shape of their own (the Piece shapes sliders) gets the
STL in that shape: the server makes that piece's solid when the page
asks (`cs-print-kind-json`), joining its patches with Manifold, so the
server's image must carry Manifold's library (`libmanifoldc.so.3`).  `hlr-pieces.lisp` and
`heads-pieces.lisp` draw the flat board's CAD HLR and Heads pieces from
the meshes.  A commit that changes a piece writes its meshes and print
solids again; the CI gate refuses one that does not.

## CI

`.gitlab-ci.yml` runs `ci/cold-load.lisp` in a fresh
`genworks/gendl:devo-ccl` container: the cold load, the skies' and the
3D board's files, the page and the tests.  Nothing deploys from here;
the Games Room builds Chess into its own saved image.
