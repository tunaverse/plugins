#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (ui)
        (denote) (denote notes) (denote panel) (denote-test commands))

(denote-test/commands:setup!)

(define (write! name text) (denote-test/commands:write! name text))

(write! "20240101T000000--target.md" "---\ntitle: \"Target\"\n---\n\nSee [next](denote:20240102T000000) and [[denote:19990101T000000][gone]].\n")
(write! "20240102T000000--next-note.md" "---\ntitle: \"Next note\"\n---\n\nbody\n")
(write! "20240103T000000--weekend.md"
        "---\ntitle: \"Weekend\"\n---\n\n# Saturday\n\nBake with the [starter](denote:20240101T000000) before noon,\nthen rest.\n")
(write! "20240104T000000--alone.md" "---\ntitle: \"Alone\"\n---\n\nno links\n")
(write! "plain.txt" "not a note\n")
(denote/notes:refresh!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (panel) (denote/panel:buffer))

(define (panel-view)
  (car (views:showing (panel))))

(define (rows)
  (test-user:settle)
  (let* ([client (test-user:client)]
         [screen (test-user:screen client)]
         [view (find (lambda (e)
                       (equal? (test-user:element-attribute e "data-view") (number->string (views:id (panel-view)))))
                     (test-user:elements screen "view"))])
    (map test-user:element-text
         (append (test-user:elements view "ui-list-heading")
                 (test-user:elements view "ui-list-row")))))

(define (string-search needle text)
  (let ([n (string-length needle)] [h (string-length text)])
    (let loop ([i 0])
      (and (<= (+ i n) h)
           (or (string=? needle (substring text i (+ i n))) (loop (+ i 1)))))))

(define (shows? needle)
  (and (exists (lambda (row) (string-search needle row)) (rows)) #t))

(define (on! name) (denote-test/commands:visit! name))

(define (note-view)
  (find (lambda (v) (not (eq? (views:buffer v) (panel)))) (layout:views)))

(define (name-in view) (path-last (files:path (views:buffer view))))

(test "denote:backlinks shows the panel of the current note and selects it"
  (on! "20240101T000000--target.md")
  (denote-test/commands:finish! "C-c n b" denote:backlinks)
  (check (eq? (denote-test/commands:current) (panel)))
  (check-equal? "Links" (buffers:with-buffer (panel) (layout:view-title)))
  (check (shows? "Linked from · 1 note"))
  (check (shows? "Weekend2024-01-03"))
  (check (shows? "Saturday"))
  (check (shows? "Bake with the starter before noon,"))
  (check (not (shows? "denote:")))
  (check (shows? "Links from here · 2 notes"))
  (check (shows? "Next note"))
  (check (shows? "Missing: 19990101T000000")))

(test "RET visits the linking note at its link, in the view the panel follows"
  (denote-test/commands:finish! "RET" ui:choose-row)
  (check-equal? "20240103T000000--weekend.md" (name-in (layout:selected-view)))
  (let ([b (denote-test/commands:current)])
    (check-equal? "[starter]"
                  (let ([p (views:point (layout:selected-view))])
                    (document:text (buffers:document b) p (+ p 9))))))

(test "the panel follows the note the user works in"
  (check (shows? "Links from here"))
  (check (not (shows? "Linked from")))
  (check (shows? "Target"))
  (on! "20240104T000000--alone.md")
  (test-runner:wait-until (lambda () (shows? "No links to or from this note")))
  (on! "plain.txt")
  (test-runner:wait-until (lambda () (shows? "Not a note")))
  (check-equal? #f (buffers:with-buffer (panel) (views:cursor-visible)))
  (check-equal? '() (test-user:elements (test-user:screen) "at-cursor")))

(test "n and p move between rows, C-o shows a row's note staying in the panel, and the panel keeps its list meanwhile"
  (on! "20240101T000000--target.md")
  (test-runner:wait-until (lambda () (shows? "Next note")))
  (layout:select! (panel-view))
  (test-user:press! "n")
  (test-user:press! "C-o")
  (test-runner:wait-until (lambda () (equal? "20240102T000000--next-note.md" (name-in (note-view)))))
  (check (eq? (denote-test/commands:current) (panel)))
  (test-user:settle)
  (check (shows? "Weekend"))
  (test-user:press! "o")
  (test-runner:wait-until (lambda () (not (eq? (denote-test/commands:current) (panel)))))
  (check-equal? "20240102T000000--next-note.md" (name-in (layout:selected-view)))
  (check (pair? (views:showing (panel)))))

(test "a saved link appears in the panel"
  (on! "20240104T000000--alone.md")
  (let ([b (denote-test/commands:current)])
    (buffers:replace! b (- (document:length (buffers:document b)) 1) (- (document:length (buffers:document b)) 1)
                      "\n[[denote:20240101T000000]]\n")
    (test-user:press! "C-x C-s")
    (test-runner:wait-until (lambda () (shows? "Target")))))

(test "a link is read as its text, an identifier alone as the title, and so are the other links around it"
  (write! "20240105T000000--many.md"
          "---\ntitle: \"Many\"\n---\n\nsee [[denote:20240101T000000]] after [the next](denote:20240102T000000) and [[denote:20240104T000000][it]]\n")
  (denote/notes:refresh!)
  (on! "20240101T000000--target.md")
  (test-runner:wait-until (lambda () (shows? "see Target after the next and it")))
  (delete-file (denote-test/commands:home "20240105T000000--many.md"))
  (denote/notes:refresh!))

(test "a link to a missing note says so when chosen"
  (on! "20240101T000000--target.md")
  (test-runner:wait-until (lambda () (shows? "Missing: 19990101T000000")))
  (layout:select! (panel-view))
  (test-user:press! "n n")
  (check-equal? '("No note with identifier 19990101T000000")
                (map condition-message
                     (test-runner:reports-during (lambda () (test-user:press! "RET"))))))
