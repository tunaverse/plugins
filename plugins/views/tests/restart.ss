#!tuna
(import (saved) (test) (test-runner))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (files))

(define (home name) (string-append (getenv "HOME") "/" name))

(define (saved-count home)
  (length (cdr (call-with-input-file (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(views) 'state)) read))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a view an atom names by number comes back after a restart, numbered as before, with its cursors, place, folds, narrowing and the plugin's options"
  (passes "restart/views-first.ss" (home "views"))
  (passes "restart/views-second.ss" (home "views")))

(test "a view that followed point comes back after a restart at the top line it showed"
  (passes "restart/follow-first.ss" (home "follow"))
  (passes "restart/follow-second.ss" (home "follow")))

(test "a view at its top as rows came in above comes back after a restart at its top"
  (passes "restart/top-first.ss" (home "top"))
  (passes "restart/top-second.ss" (home "top")))

(test "only views that atoms name by number are saved, so drawing atoms adds no view at a restart"
  (passes "restart/atoms.ss" (home "atoms"))
  (passes "restart/atoms.ss" (home "atoms"))
  (passes "restart/atoms-counted.ss" (home "atoms")))

(test "a saved view's buffer history and the buffers' last points outlast a restart, each waiting for a buffer of its name"
  (passes "restart/history-first.ss" (home "history"))
  (passes "restart/history-second.ss" (home "history")))

(test "a preview in a view waiting for its buffer ends with the view waiting as before, for the same place"
  (passes "restart/history-first.ss" (home "preview"))
  (passes "restart/preview-second.ss" (home "preview")))

(test "a view waiting for a promised name shows what one whose buffer was killed does once the promise is withdrawn, the other waiting entries kept"
  (passes "restart/withdrawn-first.ss" (home "withdrawn"))
  (passes "restart/withdrawn-second.ss" (home "withdrawn")))

(test "the histories are written when Tuna idles, not after every batch"
  (passes "restart/history-idle.ss" (home "idle")))

(test "an entry whose buffer no start makes again goes at the first idle, so the saved histories do not grow at each restart"
  (passes "restart/gone-first.ss" (home "gone"))
  (passes "restart/gone-later.ss" (home "gone"))
  (passes "restart/gone-later.ss" (home "gone"))
  (passes "restart/gone-made-again.ss" (home "gone")))

(test "a promised buffer made after the first idle keeps its history and last point, and no other name's are kept for a later buffer"
  (passes "restart/promised-first.ss" (home "promised"))
  (passes "restart/promised-second.ss" (home "promised")))

(test "a saved view comes back to the buffer by the name it had last, clamped to a shorter buffer, with the plugin's own options set in it"
  (passes "restart/renamed-first.ss" (home "renamed"))
  (passes "restart/renamed-second.ss" (home "renamed")))

(test "a restored view that no plugin claims by the end of the start goes, so the echo area's part, gone at each exit, does not grow the saved views at each restart; one the layout finds while the configuration loads stays, with its point"
  (let ([h (home "parts")])
    (test-runner:make-home! h "restart/parts-init.ss")
    (passes "restart/parts-first.ss" h)
    (let ([first (saved-count h)])
      (passes "restart/parts.ss" h)
      (passes "restart/parts.ss" h)
      (check-equal? first (saved-count h)))))

(test "a restored view that no plugin claims goes without leaving its buffer a last point, though a batch bound it to the buffer"
  (let ([h (home "last-point")])
    (test-runner:make-home! h)
    (passes "restart/last-point-first.ss" h)
    (test-runner:make-home! h "restart/last-point-init.ss")
    (passes "restart/last-point-second.ss" h)))
