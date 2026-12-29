(library (database private-files)
  (export private-file read-private-file write-private-file!)
  (import (chezscheme))

  ;; A name may be one a file cannot have, such as "..".
  (define (private-file folder name)
    (string-append folder "/"
      (apply string-append
        (map (lambda (b)
               (let ([c (integer->char b)])
                 (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_))) (string c) (format "%~2,'0x" b))))
             (bytevector->u8-list (string->utf8 name))))))

  (define (make-folder! path)
    (unless (file-directory? path)
      (make-folder! (path-parent path))
      (guard (c [(file-directory? path) (void)]) (mkdir path #o700))))

  (define (read-private-file file)
    (and (file-exists? file)
         (let ([bytes (call-with-port (open-file-input-port file) get-bytevector-all)])
           (if (eof-object? bytes) "" (utf8->string bytes)))))

  ;; Written beside the old one and then put in its place, so that nobody
  ;; reads half of it.
  (define (write-private-file! file text)
    (make-folder! (path-parent file))
    (chmod (path-parent file) #o700)
    (let ([new (format "~a.~a.new" file (get-process-id))])
      (delete-file new #f)
      (guard (c [#t (delete-file new #f) (raise c)])
        (call-with-port
          (open-file-output-port new (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))
          (lambda (port) (put-bytevector port (string->utf8 text))))
        (rename-file new file)))))
