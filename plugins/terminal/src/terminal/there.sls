;; Runs on another computer, in Tuna's remote server.
(library (terminal there)
  (export terminal-known? account-shell bash-version variables write-scripts!)
  (import (chezscheme) (only (process) run-process process-options process-result-stdout) (only (processes there) own-folder variable) (only (processes running) new-id))

  (define (folders text)
    (let loop ([i 0] [from 0] [found '()])
      (cond
        [(= i (string-length text)) (reverse (cons (substring text from i) found))]
        [(char=? #\: (string-ref text i)) (loop (+ i 1) (+ i 1) (cons (substring text from i) found))]
        [else (loop (+ i 1) from found)])))

  ;; A terminfo entry is in a folder named by its first character, or by
  ;; the character's number where file names ignore case.
  (define (terminal-known? name)
    (let ([home (variable "HOME")] [first (string-ref name 0)])
      (exists
        (lambda (folder)
          (exists (lambda (part) (file-regular? (string-append folder "/" part "/" name)))
            (list (string first) (number->string (char->integer first) 16))))
        (append
          (filter values (list (variable "TERMINFO") (and home (string-append home "/.terminfo"))))
          (folders (or (variable "TERMINFO_DIRS") ""))
          '("/etc/terminfo" "/lib/terminfo" "/usr/share/terminfo" "/usr/local/share/terminfo")))))

  (define (account-shell) (let ([shell (variable "SHELL")]) (if (and shell (not (string=? shell ""))) shell "/bin/sh")))

  ;; Its first number, or #f when SHELL does not say.
  (define (bash-version shell)
    (guard (c [#t #f])
      (let ([version (read (open-string-input-port (utf8->string
                       (process-result-stdout
                         (run-process shell '("-c" "echo \"${BASH_VERSINFO[0]}\"") #f (process-options [stdin 'null] [stderr 'null]))))))])
        (and (fixnum? version) version))))

  (define (variables names) (map (lambda (name) (cons name (variable name))) names))

  (define (make-parents! folder path)
    (let ([parent (path-parent path)])
      (unless (string=? parent "")
        (make-parents! folder parent)
        (let ([parent (string-append folder "/" parent)])
          (unless (file-directory? parent) (guard (c [(file-directory? parent) (void)]) (mkdir parent #o700)))))))

  ;; SCRIPTS is a list of pairs of a path in the folder and a text. They are
  ;; written each time, since what is in /tmp may be deleted for its age.
  ;; Returns the folder, or #f when they cannot be written, as on a full
  ;; disk.
  (define (write-scripts! scripts)
    (guard (c [#t #f])
      (let ([folder (own-folder "shell")])
        (for-each
          (lambda (script)
            (make-parents! folder (car script))
            (let* ([file (string-append folder "/" (car script))] [new (string-append file "." (new-id))])
              (guard (c [#t (delete-file new) (raise c)])
                (call-with-port (open-file-output-port new (file-options) (buffer-mode block) (make-transcoder (utf-8-codec) 'lf))
                  (lambda (p) (put-string p (cdr script)))))
              (rename-file new file)))
          scripts)
        folder))))
