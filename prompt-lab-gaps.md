# What in-house chess work uses that a Prompt Lab agent lacks

A running list, kept beside the chess repository since chess moved in-house
(2026-11-27).  Each entry names a capability that was used, what it allowed
that a lab prompt could not, and how it might be offered to a lab agent at
each of three levels: the **free public lab**, **private sessions**, and
**session ships** (a ship with its own readymax, the basilisk prompt-lab
deploy shape).  Safety notes follow each entry where they matter.  The Prompt
Lab session is building `look_at_page` (a headless-browser look); overlaps
with it are noted.

## 1. A scripted browser over the DevTools protocol, with a network log

- **Used for:** every proof since P2 (`tmp-shots/chess-lab/two.js`): real
  clicks and drags on the 3D canvas, a scan for which piece is under each
  pixel, two or three browsers at one table, reloads mid-game, and a log of
  every response at 400 or above, failed loads and exceptions.  It found
  public-8's fault's shape in one load: every request 200, gdlAjax present.
- **A prompt couldn't:** `check_app` renders the page on the server and never
  runs its scripts, so the agent reported "not tried in a browser" after
  every 3D prompt.
- **Offer:** `look_at_page` covers the screenshot, the console and refused
  requests.  The missing parts are *scripted steps with values read back*
  (eval in the page, click at a computed point, wait for a condition) and a
  *second browser on the same app*.  Public lab: screenshots and the
  console only.  Private: scripted steps, capped in count and time.  Ships:
  the whole driver.
- **Safety:** a scripted browser can be pointed anywhere.  Pin it to the
  session's own app address and give it no stored credentials.

## 2. A WebXR emulator in the test browser

- **Used for:** every headset proof (Immersive Web Emulator 1.3.0's polyfill
  injected before load, driven by its own window events): entering a
  session, aiming the ray, the trigger and grip, the thumbstick, the head's
  pose, the reference space granted.
- **A prompt couldn't:** nothing in the lab can enter an immersive session,
  so headset behaviour was untestable there.
- **Offer:** an option of the scripted browser ("as a Quest").  Private and
  ships only; it is heavy, and only 3D apps want it.
- **Safety:** none beyond entry 1.  The polyfill stays in the test browser
  and never reaches a served page.

## 3. A frame-by-frame watch of the page (overlay, frame gaps, DOM changes)

- **Used for:** the blink after a move (P3c), traced to the lab shell's busy
  overlay in one run.  Screenshots had missed it three times.
- **A prompt couldn't:** a still picture cannot show a 300 ms veil.
- **Offer:** a `watch_page` mode of `look_at_page` returning a timeline
  (frame gaps over 70 ms, overlay shown or hidden, elements replaced).
  Private and ships.

## 4. lisp_eval in the running app, and loading the file in a package of its own

- **Used for:** loading public-8 in the bridge outside any lab package
  (`load.lisp`), reading the page's own slots (`use-x3dom?`,
  `use-svgpanzoom?`) on a live instance, and checking what a dead
  `/sessions/` address answers.
- **A prompt couldn't:** the lab's `evaluate` runs in the session's package
  against the model object; it cannot see the page shell's slots or the
  server's session table.
- **Offer:** a read-only inspector for the session's own app instance.
  Private: read only.  Ships: full.  Public: no.
- **Safety:** a full REPL is the whole server.  Read-only inspection of the
  session's own objects is the safe slice.

## 4b. Clicking every control the page shows, on purpose

- **Used for:** a ten-step check of the 3D pane's own buttons found that
  the shell's Shaded | Wireframe | Hidden line toggle moves the pane off
  X_ITE (to x3dom, or to an SVG), after which the chess board can't be
  played until a reload.  It was on every public build since the 3D work
  began, and no prompt's proof had pressed those buttons.
- **A prompt couldn't:** the agent never saw the toolbar the lab shell adds
  around its viewport, so it couldn't know the toggle was there.
- **Offer:** a `look_at_page` step that lists every clickable control on
  the page, including the shell's own, and clicks each in turn, reporting
  exceptions and what changed.  All levels, capped.

## 5. Edits by exact text or by form, with git per change

- **Used for:** the public-9 fix: three exact-text edits, each written only
  if the old text occurs once, balance-checked, then one commit.
- **A prompt couldn't:** the lab's `edit_model` is similar.  The gap is
  history: the lab keeps numbered versions but no message saying *why* each
  changed.
- **Offer:** a commit message per Save or prompt, shown in the version list.
  All levels.

## 6. Reading the deployed page from outside

- **Used for:** one fetch of chess.gen.works showed the deployed page loads
  x3dom.js and svg-pan-zoom.  The newer gendl on the public VM turns them on
  by default; narad's lab runs an older gendl that does not.  That
  difference was invisible from inside the lab.
- **A prompt couldn't:** the agent sees its session's page, not the deployed
  one.
- **Offer:** `look_at_page` pointed at the session's *deployed* address
  after a Deploy, under the same rate limits as a visitor.  Private and
  ships.
- **Safety:** the public site's flood guard counts these requests against
  the visitor's address.  Count them and keep them few.

## 7. weblook (look_at_page v1), and the request order it does not show

- **Used for:** the public-9 proof (2026-11-27), run in the ready room's
  container against the bridge: public-8 and public-9 at desktop and phone
  widths, each in a fresh browser.  Both loaded, settled, drew the X_ITE
  scene (28,844 triangles a frame), with no console errors, no failed or
  refused requests and no sideways overflow.  Both draw the 3D checkbox
  as a checkbox (the page's own rule overrides the shell's full-width
  text-box styling from the head, so from the first paint).
- **What it lacked:** a request waterfall.  The flood-guard question --
  how many requests a fresh load makes, and how many are in flight when
  the gdlajax script is asked -- needed `tmp-shots/chess-lab/reqorder.js`,
  a thin caller of the shared `webshot-cdp.js`.  It found: public-8 asks
  gdlajax as request 9, after 8 others (2,448 KB), with 8 in flight;
  public-9 as request 6, after 5 others (1,577 KB), with 5 in flight.  A
  whole load: 19 requests and 2,523 KB for public-8, 16 and 1,652 KB for
  public-9; at most 9 and 6 in flight at once.
- **Offer:** a `requests` section in weblook's report: every request in
  order, its type, size and status, and the count in flight when each was
  asked.  All levels; it is read-only and already in the browser's log.
- **Safety:** none beyond entry 1.
- **Two more gaps, found at P4b (2026-11-27):**
  - weblook measures the 3D scene BEFORE its one click, so a pane behind a
    checkbox (the chess board) is measured hidden, and nothing is measured
    after the click.  `tmp-shots/chess-lab/tris3d.js` (on webshot-cdp.js)
    seats a player, shows the pane, then counts.  Offer: let `probe3d` run
    after the click too.
  - On the chess landing page (no table yet) the shown 3D pane comes out
    black in a headless picture, with weblook's flags and with the chess
    rig's software-GL flags alike (`--use-gl=angle --use-angle=swiftshader
    --enable-unsafe-swiftshader --ignore-gpu-blocklist`), for public-8 and
    public-10 both; seated at a table it draws in color.  Not yet
    explained.  So a look at a 3D page should be taken where a user
    would play, which weblook's one click cannot reach.  Offer: a short
    list of steps (click, wait, click) before the 3D probe and picture.
  - weblook starts `chromium` with only `--headless=new` (the software-GL
    flags go to headless-shell alone); whether that changes what X_ITE
    draws is untested here.

## 8. Short targeted probes in the scripted browser, and the stack of a page error

- **Used for:** P4b's faults, each found in minutes instead of a 20-minute
  game run: `mkpick.js` (which pieces answer the pointer: 2 of 10 with any
  DEF/USE between pieces, 10 of 10 without), `mkredraw2.js` (where a
  redraw's seconds go: DOM arrival, X_ITE's scene gone and back),
  `mkpromo.js` (the promotion, Undo and New game redraws watched for 30 s
  each), and `chess3d.lastStack`, which named X_ITE's own resize handler
  as the source of the page's 'Last 3D error'.  In the bridge, timing each
  slot of the X_ITE renderer and sampling backtraces of a render thread.
- **A prompt couldn't:** the lab agent sees one screenshot and the console
  after `check_app`; a fault that needs a seated pair, a move and a timed
  watch is out of its reach, and a minified stack needs the page's own
  error hook to be read at all.
- **Offer:** in `look_at_page`, a page-side watch that a step arms
  (mutations, a named global polled each frame) and the console's errors
  WITH their stacks.  Private and ships; the backtrace sampling is
  ships only (it is the whole server).

## 9. The server's heap and sessions, read and expired on purpose

- **Used for:** public-11's leak check and per-page memory.  In the
  bridge: the heap after a full GC, the big strings by size and first
  characters (which named two retained scenes as public-11's), the
  watcher lists' lengths, and every chess session's `expires-at` set
  into the past and gwl's reaper step run on them, so twenty minutes'
  expiry took a second.  That found the leak (101 pages kept, about
  1.5 GB), proved its fix, and measured a 3D page at 6.4 MB and a 3D-off
  page under 0.1 MB.
- **And under load:** the in-house bridge's slow requests (4-5 s, from
  GC) exposed a start-up race that a fast lab VM never shows: a page
  sent its visitor key, its table and its arrival as three requests,
  and the arrival could run first and seat no one.
- **A prompt couldn't:** a lab agent has no heap reading, no session
  list and no clock to move; it cannot see that pages outlive their
  sessions, and its VM is too fast and too idle to show the race.
- **Offer:** a read-only `app_memory` tool (heap after GC, live
  sessions of the app, the app's largest objects by kind), and an
  `expire_sessions` switch for the agent's own private deployment.  A
  `slow_server` setting for check_app (a delay on each request) would
  bring ordering faults into view.  Private and ships.

## 10. The lab's admission checks, which in-house work skipped (the other way round)

- **What happened:** public-11 was refused at Dave's Deploy (2026-11-27):
  "the source defines x3d, which is a name Lisp, Gendl or GWL already
  has".  The file's `(define-lens (x3d bp-piece) ...)`, from P4b, gives
  GWL's x3d format a lens for our own type; the lab's
  `foreign-definitions` (kinds.lisp) takes the first element of a
  defining form's list name, so for define-lens it reads the format as
  what is defined.  `write-model` refuses before compiling.  The
  in-house load never runs that guard, so twenty proofs passed a file
  the lab would not take.
- **Now:** `admit.lisp` in this repository mirrors the lab's two
  refusals (an in-package line; for a web app, a defined name the
  session package does not own), read in a fresh package made as the
  lab makes one.  Every public-N goes through
  `(chaturanga-admit:check FILE)` before it is handed over; public-9
  passes, public-11 is refused for x3d, as at the Deploy.
- **The gap here runs the other way:** a lab agent meets this refusal
  at its first write_model; in-house work met it only at the Deploy.
- **Offer:** `pl-deploy --check` (or a `check_admission` call) that runs
  write-model's refusals on a file without saving it, so a file made
  outside the lab learns before the Deploy.  And for the guard: read a
  define-lens's TYPE, the list's second element, as what it defines
  (done, demos 69e8052).
- **And its compile:** public-11's Deploy compiled with four warnings the
  in-house load never showed (undefined gdl-output::group-content and
  ifs-shape: a lens's output function calling another before the lens is
  loaded).  load.lisp compiles and loads inside one compilation unit,
  where an undefined function is reported only if it is still undefined
  when the unit ends, and a warm image hides it once any load has defined
  it.  `admit.lisp` now also compiles the file cold, in a fresh package
  and a unit of its own.  For parity it runs in a throwaway container of
  `genworks/gendl:devo-ccl`, the image the hangar's make-rootfs builds
  the lab's VM from (CCL; corrected by the desk: not SBCL as first
  written here): `cold-ccl.lisp`.  That image has Batten but no
  prompt-lab, so `prompt-lab:web-app` is read as `base-ajax-sheet` in a
  temporary copy, which leaves two known stand-in warnings, param-field
  and view-control.  On public-11 it gives exactly the Deploy's four.
  Narad's engine room (SBCL) serves as a quick second opinion.

## 11. Candidates for a shared Gendl/GWL VR kit (Dave, 2026-11-27)

Dave: "all these learnings will be useful if we apply VR to engineering
in the future" -- and on 11-24, "let the prompt lab do it, then later we
can extract the re-usable bits".  What in chaturanga.lisp's page script
is not chess and could serve any GWL X_ITE page with a headset; from
public-16 on each stands in a clearly named section of the script:
- **Input:** the headset seat and world scaling (the size heading's
  data-xr), walking by thumbstick, teleport with its aim, the comfort
  ring, the table-top handle; public-17's grab-and-carry by controller
  pose; later, direct hand grab (grip pose, the 25 hand joints).
- **X_ITE on the Quest (Adreno) workarounds:** the texture-coordinate
  uniform guard; one-light lighting with ambient (two root
  DirectionalLights rendered black there; under test); fixed foveation
  set on the session's real layer; the sky as unlit geometry rather
  than a Background node.
- **Measurement:** the headset frame-rate line (average and worst
  second, kept across a reload); the 3D diagnostics panel (device,
  GPU, X_ITE version and shading, lighting, last error, console).
- **A prompt couldn't:** a lab agent has no headset, no emulator rig
  and no way to read a Quest; each of these was found on Dave's
  devices and proved in the emulator.
- **Offer:** a GWL module (or X_ITE renderer options) carrying them, so
  a page names what it wants instead of copying script.

## 12. The files door for data, and Parenscript in an app file (public-18)

- **The files door served JSON meshes as well as pictures.**  From
  public-18 the server writes no X3D for the pieces: `cs-piece-json`
  writes each kind's meshes into `pieces-fine.json` (268 KB) and
  `pieces-coarse.json` (146 KB).  The door serves them as text/plain with
  its `?v=` hash, immutable cache and ETag, and the page fetches them
  only while 3D is shown.  The folder is 15 files and 4.68 MB, inside
  the door's 24 files and 10 MB.  A 3D page went from 11.7 MB held on the
  server to about 0.33 MB.
- **A prompt couldn't:** the files are made from the model, so they're
  written in-house (`piece-files.lisp`, `cs-write-piece-files`) and must
  be written again whenever a piece's patches, tolerances or colors
  change; `cs-check-piece-files` says whether the folder matches the
  file.  A lab agent can't write files into the deploy folder.  The lab
  could offer a way for an app file to name generated files that the
  lab writes at Deploy.
- **Parenscript is admitted.**  `tmp-shots/chess-lab/ps-sample.lisp` uses
  `ps:ps*` in a defparameter, `ps:ps` with a `ps:lisp` splice in a defun
  (`ps:chain`, `ps:@`, `ps:new`), in a `prompt-lab:web-app`.  admit.lisp
  and the cold compile in genworks/gendl:devo-ccl gave `:ADMITTED T
  :WARNINGS NIL`.  So a lab prompt may write page script in Parenscript.
