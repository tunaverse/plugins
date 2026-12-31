#!tuna
(plugin (activities-garmin key))
(import (plugins))

;; The key lives in this file and nowhere else.

(define (%folder) (string-append (plugins:data-folder) "/activities-garmin"))

(define (path) "Returns the path of the file the key is kept in." (string-append (%folder) "/key"))

(define %c-open (begin (load-shared-object #f) (foreign-procedure (__varargs_after 2) "open" (string int int) int)))
(define %c-close (foreign-procedure "close" (int) int))
(define %fsync (foreign-procedure "fsync" (int) int))

;; Some file systems cannot flush a folder; the file is flushed anyway.
(define (%sync-folder! folder)
  (let ([fd (%c-open folder 0 0)])
    (when (fx>= fd 0)
      (%fsync fd)
      (%c-close fd))))

(define (make-folder!)
  "Makes the plugin's data folder, which only the user may read."
  (let make ([folder (%folder)])
    (unless (file-directory? folder)
      (make (path-parent folder))
      (guard (c [(file-directory? folder) (void)])
        (mkdir folder #o700))
      (%sync-folder! (path-parent folder))))
  (chmod (%folder) #o700))

(define (usable? text)
  "Returns whether TEXT can be a key: printable ASCII with no space, which cannot break a header."
  (and (string? text)
       (<= 1 (string-length text) 4096)
       (for-all (lambda (c) (char<? #\space c #\delete)) (string->list text))))

;; The file is made for the user alone from its first instant: without
;; no-fail the open fails rather than take over a file of a wider mode.
(define (save! key)
  "Keeps KEY in the key file, replacing what was there."
  (unless (usable? key) (assertion-violation 'activities-garmin/key:save! "not a key"))
  (make-folder!)
  (let ([temporary (format "~a.~a.new" (path) (get-process-id))])
    (delete-file temporary)
    (guard (c [#t (delete-file temporary) (raise c)])
      (let ([port (open-file-output-port temporary
                    (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))])
        (dynamic-wind
          void
          (lambda ()
            (chmod temporary #o600)
            (put-bytevector port (string->utf8 key))
            (flush-output-port port)
            (unless (eqv? 0 (%fsync (port-file-descriptor port)))
              (errorf 'activities-garmin "the key cannot be written to disk")))
          (lambda () (clear-output-port port) (close-port port))))
      (rename-file temporary (path)))
    (%sync-folder! (%folder))))

(define (read-key)
  "Returns the key kept, or #f when there is none."
  (guard (c [(i/o-error? c) #f])
    (let ([bytes (call-with-port (open-file-input-port (path)) get-bytevector-all)])
      (and (bytevector? bytes)
           (let ([text (utf8->string bytes)])
             (and (usable? text) text))))))

(define (kept?) "Returns whether a key is kept." (file-exists? (path)))

(define (forget!)
  "Deletes the key file."
  (delete-file (path))
  (when (file-directory? (%folder)) (%sync-folder! (%folder))))
