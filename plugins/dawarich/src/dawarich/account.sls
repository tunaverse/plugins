#!tuna
(plugin (dawarich account))
(import (plugins) (only (plugins files) make-folders!))

(define (%folder) (string-append (plugins:data-folder) "/dawarich"))

(define (path)
  "Returns the path of the file that holds Dawarich's address and API key."
  (string-append (%folder) "/account"))

(define (saved-account)
  "Returns the address and the API key kept, or #f and #f."
  (if (file-exists? (path))
      (call-with-input-file (path)
        (lambda (port)
          (let* ([address (get-line port)] [key (get-line port)])
            (if (and (string? address) (string? key))
                (values address key)
                (values #f #f)))))
      (values #f #f)))

(define (save! address key)
  "Keeps ADDRESS and KEY, in a file only its owner can read."
  (let ([temporary (format "~a.~a.new" (path) (get-process-id))])
    (make-folders! (%folder) #o700)
    (chmod (%folder) #o700)
    (delete-file temporary)
    ;; The file is made with its mode, so the key is at no time in one that
    ;; others can read.
    (let ([port (open-file-output-port temporary
                  (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write)
                  (buffer-mode block) (native-transcoder))])
      (put-string port address)
      (newline port)
      (put-string port key)
      (newline port)
      (close-port port))
    (rename-file temporary (path))))
