#!tuna
(import (tuna) (test) (git) (git-mode))

(define states
  (list (git:file-state modified) (git:file-state added) (git:file-state renamed) (git:file-state type-changed)
        (git:file-state untracked) (git:file-state conflict) (git:file-state ignored)
        (git:file-state up-to-date) (git:file-state removed) (git:file-state missing) #f))

(test "a state's letter is VS Code's, and a state no listing marks has none"
  (check-equal? '("M" "A" "R" "T" "U" "!" "I" "" "" "" "") (map git-mode:state-letter states)))

(test "a state's face carries its name, and a state no listing marks has none"
  (check-equal? '(git-mode.modified git-mode.added git-mode.renamed git-mode.type-changed git-mode.untracked git-mode.conflict git-mode.ignored #f #f #f #f)
    (map git-mode:state-face states)))

(test "what is no state is refused"
  (check-raises assertion-violation? (git-mode:state-letter 'stale))
  (check-raises assertion-violation? (git-mode:state-face "modified")))
