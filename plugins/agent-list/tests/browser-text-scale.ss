#!tuna
(import (tuna) (test) (test-user) (layout) (views) (design-tokens) (inter) (codicons) (agent-list) (agent-list-test) (icons-test scaled) (views-test settled))

(agent-list-test:make-projects!)
(agent-list-test:idle "Images" agent-list-test:shop)
(agent-list-test:desk!)
(define v (layout:display-buffer (agent-list-test:tree)))
(test-user:settle)

(define page (icons-test/scaled:open!))

(test "at any text scale an agent's mark is as large beside its title, inside its row and clear of the title"
  (let ([measured (icons-test/scaled:at-scales page v ".ui-tree-row:has(.agent-list-agent)" ".ui-tree-label .line")])
    (check-equal? '(((123)) ((123)) ((123))) (icons-test/scaled:sizes measured))
    (check-equal? '(() () ()) (icons-test/scaled:wrong measured))))

(test "the mark of an agent at work, which turns, has an icon's size too"
  (agent-list-test:working "Images" agent-list-test:shop)
  (test-user:settle)
  (views-test/settled:settle! page (views:id v))
  (check-equal? '#(16 16 "animation")
    (views-test/settled:evaluate page
      (string-append
        "(() => { const i = document.querySelector('.agent-list-agent[data-status=working] [data-icon]');"
        " return [i.offsetWidth, i.offsetHeight, getComputedStyle(i).animationName === 'none' ? 'still' : 'animation']; })()"))))
