#!tuna
(plugin (git-forge answer))
(import (git-forge model))

(define (kind-title kind)
  "Returns what a message of KIND, approve, request-changes, review or comment, does, as its buffer is named."
  (case kind
    [(approve) "Approve"]
    [(request-changes) "Request changes"]
    [(review) "Review"]
    [(comment) "Comment"]))

(define (refusal topic kind forge)
  "Returns why FORGE, or your rights, do not allow a message of KIND to TOPIC, a git-forge/model:topic, as far as it was read, else #f."
  (let ([verdict? (and (memq kind '(approve request-changes)) #t)]
        [state (git-forge/model:topic-state topic)])
    (cond
      [(and (not (eq? kind 'comment)) (not (git-forge/model:topic-pull topic))) "an issue takes no review"]
      [(git-forge/model:topic-archived? topic) "the repository is archived"]
      [(and (git-forge/model:topic-locked? topic) (not (git-forge/model:topic-writer? topic)))
       "the conversation is locked"]
      [(and verdict? (git-forge/model:topic-mine? topic))
       (string-append forge " does not allow it on your own pull request")]
      [(and verdict? (eq? state 'closed)) "it is closed"]
      [(and verdict? (eq? state 'merged)) "it is merged"]
      [else #f])))

(define (%lines text)
  (let loop ([i (string-length text)] [end (string-length text)] [lines '()])
    (cond
      [(fx= i 0) (cons (substring text 0 end) lines)]
      [(char=? (string-ref text (fx- i 1)) #\newline)
       (loop (fx- i 1) (fx- i 1) (cons (substring text i end) lines))]
      [else (loop (fx- i 1) end lines)])))

(define (%trim-right text)
  (let loop ([to (string-length text)])
    (if (and (fx> to 0) (char-whitespace? (string-ref text (fx- to 1))))
        (loop (fx- to 1))
        (substring text 0 to))))

(define (with-quote body text)
  "Returns BODY with TEXT quoted after what it holds, and an empty line to write on."
  (let ([quoted
          (apply string-append
            (map (lambda (line)
                   (let ([line (%trim-right line)])
                     (if (string=? line "") ">\n" (string-append "> " line "\n"))))
              (%lines (%trim-right text))))]
        [kept (%trim-right body)])
    (string-append (if (string=? kept "") "" (string-append kept "\n\n")) quoted "\n")))
