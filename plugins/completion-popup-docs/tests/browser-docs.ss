#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (hooks) (options) (views) (layout) (buffers) (document) (editing)
        (completion) (completion-popup) (completion-popup-docs) (design-tokens) (web-test relay) (views-test settled))

(options:set! completion-popup-docs:delay 0)

(define page (test-browser:open (page-options [width 1000] [height 600]) web-test/relay:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(define long-documentation
  (apply string-append
    (map (lambda (i) (format "Paragraph ~a says a few words about it, and then a good many more than one line of the box holds.\n\n" i))
      (iota 40))))

(define (word-region)
  (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)] [s (editing:forward-word-position b p -1)])
    (and (< s p) (= (editing:forward-word-position b s 1) p)
         (completion:region s p
           (list (completion:source (candidates '#("alpha" "almond" "alpine"))
                   (documentation
                     (lambda (word)
                       (cons 'markdown
                             (if (string=? word "alpine")
                                 long-documentation
                                 "```\n(define (greet name punctuation) (string-append name punctuation))\n```\n\n---\n\nSays hello to someone, and then says it again in other words."))))))))))

(hooks:add! completion:find-region word-region)

(define far-column (make-string 100 #\space))

(define b (buffers:make (buffers:free-name "words") (string-append "al\n" far-column "al\n")))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (box selector)
  (let ([found (evaluate (format "(() => { const e = document.querySelector('~a'); if (!e) return null;
const f = e.closest('.float-child'); const r = f.getBoundingClientRect();
const hit = document.elementFromPoint((r.left + r.right) / 2, (r.top + r.bottom) / 2);
return [r.left, r.right, r.top, r.bottom, f.contains(hit)]; })()" selector))])
    (and (vector? found) (vector->list found))))

(define (popup) (box ".completion-popup"))
(define (docs) (box ".completion-popup-docs"))

(define (left r) (car r))
(define (right r) (cadr r))
(define (top r) (caddr r))
(define (bottom r) (cadddr r))
(define (shown? r) (list-ref r 4))

(define (complete! characters n)
  (when (completion:current-session) (test-browser:press! page "C-g"))
  (views:set-point! v (document:position (buffers:document b) characters (document:unit characters)))
  (test-browser:wait-for-applied page)
  (test-browser:press! page "C-M-i")
  (do ([i 0 (+ i 1)]) ((= i n)) (test-browser:press! page "M-n")))

(define (docs!)
  (test-runner:wait-until (lambda () (docs)))
  (test-browser:wait-for-applied page))

(test "the documentation stands right of the popup, on the page's own width, without moving the popup"
  (complete! 2 0)
  (let ([before (popup)])
    (test-browser:press! page "M-n")
    (docs!)
    (let ([d (docs)] [p (popup)])
      (check-equal? (list (left before) (right before) (top before) (bottom before))
                    (list (left p) (right p) (top p) (bottom p)))
      (check (shown? d))
      (check (<= (right p) (left d)))
      (check (< (abs (- (top d) (top p))) 2))
      (check (<= (right d) 1000))
      (check (< 100 (evaluate "document.querySelector('.completion-popup-docs hr').getBoundingClientRect().width"))))))

(test "it is no taller than 16 of its lines, its text wraps inside it, and C-M-v, C-M-V, M-<end> and M-<home> scroll it"
  (complete! 2 3)
  (test-runner:wait-until (lambda () (and (docs) (< 200 (- (bottom (docs)) (top (docs)))))))
  (let ([first-shown (lambda () (evaluate "(() => { const f = document.querySelector('.completion-popup-docs').closest('.float-child');
const top = f.getBoundingClientRect().top;
return [...f.querySelectorAll('.rich-text-paragraph')].find((p) => p.getBoundingClientRect().bottom > top + 12)?.textContent.slice(0, 11); })()"))])
    (check (< (- (bottom (docs)) (top (docs))) 400))
    (check (evaluate "[...document.querySelectorAll('.completion-popup-docs .rich-text-paragraph')].every((p) =>
p.getBoundingClientRect().right <= p.closest('.float-child').getBoundingClientRect().right)"))
    (check-equal? "Paragraph 0" (first-shown))
    (for-each (lambda (key shown?)
                (test-browser:press! page key)
                (test-runner:wait-until (lambda () (shown? (first-shown))))
                (check-equal? (list key #t) (list key (shown? (first-shown)))))
              '("C-M-v" "C-M-V" "M-<end>" "M-<home>")
              (let ([first? (lambda (text) (equal? "Paragraph 0" text))])
                (list (lambda (text) (not (first? text)))
                      first?
                      (lambda (text) (and (string? text) (not (first? text))))
                      first?)))))

(test "near the right edge it stands left of the popup"
  (complete! 105 1)
  (docs!)
  (let ([d (docs)] [p (popup)])
    (check (shown? d))
    (check (<= (right d) (left p)))
    (check (<= 0 (left d)))))

(test "with no room on either side, as on a phone, it is not shown, and the popup is"
  (let ([narrow (test-browser:open (page-options [width 390] [height 600]))])
    (complete! 2 1)
    (docs!)
    (test-browser:wait-for-applied narrow)
    (set! page narrow)
    (check-equal? '(#t #f) (list (shown? (popup)) (shown? (docs))))))
