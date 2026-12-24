#!tuna
(import (tuna) (test) (tables) (file-icons) (file-icons-test marks) (file-icons-test open-marks) (file-icons-test notes))

(define (closed name) (file-icons:for-folder name #f))
(define (open name) (file-icons:for-folder name #t))

(test "an open folder takes the first drawn of folder-NAME-open, folder-NAME, folder-open and folder"
  (check-equal? '(folder-src-open folder-open-source folder-open) (map open '("src" "open-source" "other"))))

(test "a closed folder takes folder-NAME, then folder, and never an open folder's picture"
  (check-equal? '(folder-src folder-open-source folder folder folder folder)
                (map closed '("src" "open-source" "other" "open" "src-open" "Open"))))

(test "an open folder named open takes the open folder's picture"
  (check-equal? 'folder-open (open "open")))

(test "an open folder with an entry takes its icon's -open form, then its icon, before folder-NAME-open"
  (check-equal? '(folder-crate-open folder-crate) (list (open "store") (closed "store")))
  (tables:set! file-icons:folder-names "src" 'folder-chest)
  (check-equal? 'folder-chest (open "src"))
  (tables:remove! file-icons:folder-names "src"))
