#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (tables) (buffers) (document) (views) (layout) (kill-ring) (isearch)
        (icons) (mode-icons) (codicons) (material-icons) (file-icons) (python) (dired) (dired-test))

(for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("a.py" "b.unknown" "package.json"))
(dired-test:folder! "d/src")
(dired-test:folder! "d/zz")
(dired-test:symlink! "src" "d/link-to-folder")
(dired-test:symlink! "link-to-folder" "d/link-to-link")
(dired-test:symlink! "a.py" "d/linked.py")
(dired-test:symlink! "nowhere" "d/lost.py")

(define b (dired:visit (dired-test:home-path "d")))

(layout:switch-to-buffer b)

(dired:open (dired-test:home-path "d"))

(define (icon-of name)
  (let ([row (find (lambda (e) (dired-test:holding? e "dired-name" name)) (dired-test:drawn "dired-entry"))])
    (map (lambda (box) (map (lambda (e) (test-user:element-attribute e "data-icon")) (test-user:elements-with box "data-icon")))
         (test-user:elements row "dired-icon"))))

(define (text) (document:text (buffers:document b)))

(define names '("." ".." "a.py" "b.unknown" "link-to-folder" "link-to-link" "linked.py" "lost.py" "package.json" "src" "zz"))

(test "each entry is drawn with its file's or folder's icon before its name"
  (test-user:settle)
  (check-equal? names (dired-test:drawn-texts "dired-name"))
  (check-equal? '((("folder")) (("folder")) (("python")) (("file")) (("nodejs")) (("folder-src")) (("folder")))
                (map icon-of '("." ".." "a.py" "b.unknown" "package.json" "src" "zz"))))

(test "a link to a folder takes a folder's icon by its own name, through another link too, and any other link a file's"
  (check-equal? '((("folder")) (("folder")) (("python")) (("python")))
                (map icon-of '("link-to-folder" "link-to-link" "linked.py" "lost.py"))))

(test "a mark set on a link to a folder leaves its icon"
  (dired-test:goto! "link-to-folder")
  (test-user:press! "m")
  (test-user:settle)
  (check-equal? '(("folder")) (icon-of "link-to-folder"))
  (test-user:press! "U"))

(test "a name's face, such as a broken link's strike, is on its text and not on its icon"
  (let ([faced (map (lambda (e) (test-user:elements-with e "data-face")) (dired-test:drawn "dired-name"))])
    (check (member '("lost.py") (map (lambda (es) (map test-user:element-text es)) faced)))
    (check-equal? '() (apply append (map (lambda (e) (test-user:elements e "dired-icon")) (apply append faced))))))

(test "an entry's icon follows file-icons:names"
  (tables:set! file-icons:names "b.unknown" 'folder-src)
  (test-user:press! "n")
  (test-user:settle)
  (check-equal? '(("folder-src")) (icon-of "b.unknown"))
  (tables:remove! file-icons:names "b.unknown"))

(test "the icon is no buffer text: the listing's text, a copied name, marks and a search are as without icons"
  (let ([with-icons (text)])
    (options:set! dired:icons? #f)
    (dired-test:press-until-listed! "g")
    (check-equal? with-icons (text))
    (options:unset! dired:icons?))
  (dired-test:goto! "src")
  (test-user:press! "w")
  (check-equal? '("src") (kill-ring:current))
  (dired-test:goto! "a.py")
  (test-user:press! "m")
  (check-equal? "* a.py" (caddr (dired-test:lines b)))
  (check-equal? "b.unknown" (dired-test:point-name))
  (test-user:press! "U")
  (dired-test:goto! ".")
  (test-user:press! "C-s p a c k RET")
  (check-equal? "package.json" (dired-test:point-name)))

(define (put-text)
  (guard (c [(buffers:refused? c) (condition-message c)])
    (let ([p (+ 1 (document:node-start (car (dired:entries b))))])
      (buffers:insert! b p "x")
      (buffers:replace! b p (+ p 1) ""))))

(test "text put into a name is refused in the same words with icons and without"
  (let ([before (text)] [said (put-text)])
    (check (string? said))
    (options:set! dired:icons? #f)
    (check-equal? said (put-text))
    (options:unset! dired:icons?)
    (check-equal? before (text))))

(test "dired:icons? #f draws no icon and no room for one, in one listing or in all"
  (buffers:with-buffer b (options:set-local! dired:icons? #f))
  (test-user:settle)
  (check-equal? '() (dired-test:drawn "dired-icon"))
  (check-equal? names (dired-test:drawn-texts "dired-name"))
  (buffers:with-buffer b (options:unset-local! dired:icons?))
  (test-user:settle)
  (check-equal? (length names) (length (dired-test:drawn "dired-icon")))
  (options:set! dired:icons? #f)
  (test-user:settle)
  (check-equal? '() (dired-test:drawn "dired-icon"))
  (options:unset! dired:icons?))

(test "a listing's own icon, which the status line shows, is a folder"
  (check-equal? 'folder (mode-icons:for-buffer b)))

(test "icons stay when the details are hidden"
  (test-user:press! "(")
  (check-equal? '() (dired-test:drawn "dired-mode"))
  (check-equal? '(("python")) (icon-of "a.py"))
  (test-user:press! "("))
