;; build/ makes the deployable single file; ci/ holds the pipeline's scripts.  Neither is part
;; of the system.  The in-house tools at the top (load, admit, cold-ccl, hlr-pieces,
;; piece-files) sit outside source/, so cl-lite does not load them.
("build" "ci")
