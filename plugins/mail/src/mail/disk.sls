#!tuna
(plugin (mail disk))
(import (only (host) host-sync-file!))

(define %c-open
  (begin
    (load-shared-object #f)
    (foreign-procedure (__varargs_after 2) "open" (string int int) int)))

(define %c-close (foreign-procedure "close" (int) int))

;; Some file systems cannot flush a folder; the files are flushed anyway.
(define (sync-folder! folder)
  (let ([fd (%c-open folder 0 0)])
    (when (fx>= fd 0)
      (host-sync-file! fd)
      (%c-close fd))))

;; A new folder is a new entry in its parent, which is lost with the
;; folder's files unless the parent is flushed too.
(define (make-folder! folder)
  (unless (file-directory? folder)
    (make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))
    (sync-folder! (path-parent folder))))

;; The file is flushed before the rename, or the rename can reach the
;; disk before the data it names; the folder is flushed after it, or the
;; rename itself can be lost.
(define (write-file! path bytes)
  (let ([temporary (format "~a.~a.~a.new" path (get-process-id) (get-thread-id))])
    (guard (c [#t (delete-file temporary #f) (raise c)])
      (let ([port (open-file-output-port temporary
                    (file-options no-fail perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))])
        (dynamic-wind
          void
          (lambda ()
            (put-bytevector port bytes)
            (flush-output-port port)
            (unless (fx= (host-sync-file! (port-file-descriptor port)) 0)
              (error 'mail/disk:write-file! (format "cannot write ~a to disk" path))))
          (lambda () (close-port port))))
      (rename-file temporary path))
    (sync-folder! (path-parent path))))

(define (delete-tree! path)
  (cond
    [(file-directory? path #f)
     (for-each (lambda (name) (delete-tree! (string-append path "/" name))) (directory-list path))
     (delete-directory path #t)]
    [else (delete-file path #t)]))
