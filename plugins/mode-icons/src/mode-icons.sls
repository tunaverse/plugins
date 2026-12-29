#!tuna
(plugin mode-icons)
(import (buffers) (views) (modes) (languages) (icons) (ui) (tables))

(tables:define-table icons
  "Maps a major mode to its icon, for a mode with no language or one that wants another icon than its language's: the name of a file icon, or (interface NAME) for an icon of the interface's.")

;; Only a language whose mode is this one counts, so a parent's own entry
;; in mode-icons:icons comes before the language the mode inherits.
(define (%own-language-icon mode)
  (let ([language (languages:of mode)])
    (and language (eq? (tables:ref languages:mode language #f) mode) (string->symbol language))))

(define (%interface-entry? entry) (and (list? entry) (= (length entry) 2) (eq? 'interface (car entry)) (symbol? (cadr entry))))

;; A file icon's name, or (interface NAME), whichever is drawn first along
;; the mode's ancestry, or #f.
(define (%icon-of mode)
  (exists (lambda (m)
            (let ([own (tables:ref icons m #f)])
              (cond
                [(and (%interface-entry? own) (icons:has? (cadr own))) own]
                [(and own (not (%interface-entry? own)) (icons:has-file-icon? own)) own]
                [else (let ([language (%own-language-icon m)]) (and language (icons:has-file-icon? language) language))])))
          (modes:ancestry mode)))

;; A file is drawn by a file icon alone.
(define (for-mode mode)
  (unless (symbol? mode)
    (assertion-violation 'mode-icons:for-mode "not a mode" mode))
  (let ([icon (%icon-of mode)]) (and (symbol? icon) icon)))

(define (for-buffer buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'mode-icons:for-buffer "not a buffer" buffer))
  (for-mode (modes:major-mode buffer)))

(define (show-icon view)
  (let ([b (views:buffer view)])
    (and b
         (let ([icon (%icon-of (modes:major-mode b))])
           (cond [(not icon) (icons:icon 'file)] [(symbol? icon) (icons:file-icon icon)] [else (icons:icon (cadr icon))])))))

(ui:define-segment icon (show show-icon))
