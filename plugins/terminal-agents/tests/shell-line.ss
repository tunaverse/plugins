#!tuna
(import (tuna) (test) (terminal-agents) (terminal-agents shell-line))

(define commands terminal-agents/shell-line:commands)

(define programs terminal-agents/shell-line:programs)

(define brought-back terminal-agents/shell-line:job-brought-back)

(test "a line is read as a shell reads its words and its commands"
  (check-equal? '(("claude" "-p" "fix; it's done" "a b")) (commands "claude -p 'fix; it'\\''s done' \"a b\""))
  (check-equal? '(("cd" "x y") ("claude") ("tee" "log")) (commands "cd x\\ y && claude|tee log"))
  (check-equal? '(("a" "") ("b" "say \"hi\"")) (commands "a ''\nb \"say \\\"hi\\\"\""))
  (check-equal? '() (commands " ; "))
  (check-equal? '(("claude" "half a word")) (commands "claude 'half a word")))

(test "the program of a command is its first word past settings, options and the programs that run another"
  (check-equal? '("claude") (programs "env -i A=1 B='x y' /opt/bin/claude --resume"))
  (check-equal? '("claude-code") (programs "npx --yes @anthropic-ai/claude-code"))
  (check-equal? '("true" "pi" "done") (programs "while true; do pi -p go; done"))
  (check-equal? '() (programs "A=1"))
  (check-equal? '("git") (programs "git commit -m 'let claude; pi'")))

(test "the job that fg or % brings back"
  (check-equal? '("%" "%" "%2" "%cl" "-" "claude" #f #f #f)
                (map brought-back '("fg" "%" "fg %2" "%cl" "fg -" "fg claude; ls" "bg" "" "make fg"))))

(test "a line after which the numbers of the shell's jobs are not known"
  (check-equal? '(#t #t #t #t #t #f #f #f #f #f)
                (map terminal-agents/shell-line:hides-jobs?
                     '("make & ls" "sleep 9 &" "bg %1" "kill %1" "" "a && b" "make 2>&1 | tee x" "make &>log" "echo 'a & b'" "claude"))))

(test "a title loses the mark before it, and Pi's its sign and folder"
  (check-equal? '(#f "Fix it" "Fix it" #f "a - b" "Fix - it")
                (map (lambda (title) (terminal-agents:pi-title title "/home/x/shop/"))
                     '("π - shop" "π - Fix it - shop" "Fix it" "shop" "π - a - b - shop" "π - Fix - it - shop"))))

(define (violation form)
  (guard (c [(message-condition? c) (condition-message c)])
    (eval-in-module form '(terminal-agents))
    'none))

(test "a program that is none is refused, naming what is wrong"
  (check-equal? '("not a title" "neither the text a key sends nor #f" "neither a procedure nor #f" "unknown clause" "clause given twice")
                (map violation '((program 'claude) (program "C" [stop 3]) (program "C" [title-of "x"]) (program "C" [stp "x"])
                                 (program "C" [stop "x"] [stop "y"])))))
