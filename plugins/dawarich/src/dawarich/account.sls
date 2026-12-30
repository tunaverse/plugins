#!tuna
(plugin (dawarich account))
(import (plugins) (only (plugins files) make-folders!) (dawarich client))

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

(define (%home-path? path)
  (and (fx> (string-length path) 2) (string=? (substring path 0 2) "~/")))

(define (key-file? v)
  "Returns whether V is (file PATH), with PATH absolute or starting ~/."
  (and (list? v) (= (length v) 2) (eq? (car v) 'file)
       (let ([path (cadr v)])
         (and (string? path) (path-absolute? path)
              (or (%home-path? path) (not (char=? (string-ref path 0) #\~)))))))

(define (file-key file)
  "Returns the API key in FILE, a (file PATH), without the line ends after it. Raises a failure when it cannot be read, others can open it or it holds no key."
  (let* ([named (cadr file)]
         [path (if (%home-path? named) (string-append (getenv "HOME") (substring named 1 (string-length named))) named)]
         [text (guard (c [(i/o-error? c) (dawarich/client:fail 'key-file (format "The key file ~a cannot be read" named))])
                 (unless (fx= 0 (fxand (get-mode path) #o077))
                   (dawarich/client:fail 'key-file (format "Others can open the key file ~a: make its mode 600" named)))
                 (call-with-port (open-input-file path) get-string-all))]
         [text (if (eof-object? text) "" text)]
         [key (let loop ([n (string-length text)])
                (if (and (fx> n 0) (memv (string-ref text (fx- n 1)) '(#\newline #\return)))
                    (loop (fx- n 1))
                    (substring text 0 n)))])
    (unless (dawarich/client:usable-key? key)
      (dawarich/client:fail 'key-file (format "The key file ~a holds no API key" named)))
    key))
