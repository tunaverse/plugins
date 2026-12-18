(import (tuna) (test) (haml) (tables) (buffers) (views) (modes) (ui) (icons) (mode-icons)
        (mode-icons-test marks) (mode-icons-test modes))

(define parent mode-icons-test/modes:parent)
(define child mode-icons-test/modes:child)
(define grandchild mode-icons-test/modes:grandchild)
(define sibling mode-icons-test/modes:sibling)
(define bare mode-icons-test/modes:bare)

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(test "a mode takes the icon its plugin registers"
  (check-equal? 'plugin-choice (mode-icons:for-mode child)))

(test "the user's entry beats the plugin's"
  (tables:set! mode-icons:icons child 'user-choice)
  (check-equal? 'user-choice (mode-icons:for-mode child)))

(test "an entry no set draws gives way to the mode's language"
  (tables:set! mode-icons:icons child 'nowhere)
  (check-equal? 'child-lang (mode-icons:for-mode child))
  (tables:remove! mode-icons:icons child)
  (check-equal? 'child-lang (mode-icons:for-mode child)))

(test "a mode with no entry and no language of its own takes its parent's icon"
  (check-equal? 'child-lang (mode-icons:for-mode grandchild))
  (check-equal? 'parent-lang (mode-icons:for-mode sibling)))

(test "a parent's own entry comes before the language its child inherits from it"
  (tables:set! mode-icons:icons parent 'parent-choice)
  (check-equal? 'parent-choice (mode-icons:for-mode sibling))
  (check-equal? 'child-lang (mode-icons:for-mode grandchild))
  (tables:remove! mode-icons:icons parent))

(test "with nothing drawn along the way, the icon is file"
  (check-equal? 'file (mode-icons:for-mode bare)))

(test "for-buffer is for-mode of the buffer's major mode, and the segment draws it"
  (let ([b (buffers:make "child" "")])
    (modes:set-major-mode child b)
    (check-equal? 'child-lang (mode-icons:for-buffer b))
    (check-equal? '(span (@ (data-icon "child-lang") (data-icon-set "mode-icons-test/marks:marks") (aria-hidden "true")))
                  (cadr (html->sxml (ui:segment-content mode-icons:icon (views:make b)))))))

(test "for-mode and for-buffer check their arguments, and an entry must be an icon's name"
  (check-raises (raised? 'mode-icons:for-mode "not a mode") (mode-icons:for-mode "child"))
  (check-raises (raised? 'mode-icons:for-buffer "not a buffer") (mode-icons:for-buffer 'child))
  (tables:set! mode-icons:icons bare "file")
  (check-raises (raised? 'icons:has? "not an icon's name") (mode-icons:for-mode bare))
  (tables:remove! mode-icons:icons bare))
