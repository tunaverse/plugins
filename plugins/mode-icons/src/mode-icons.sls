#!tuna
(plugin mode-icons)
(import (buffers) (views) (modes) (languages) (icons) (ui) (tables))

(tables:define-table icons
  "Maps a major mode to the name of its icon, for a mode with no language or one that wants another icon than its language's.")

;; Only a language whose mode is this one counts, so a parent's own entry
;; in mode-icons:icons comes before the language the mode inherits.
(define (%own-language-icon mode)
  (let ([language (languages:of mode)])
    (and language (eq? (tables:ref languages:mode language #f) mode) (string->symbol language))))

(define (for-mode mode)
  (unless (symbol? mode)
    (assertion-violation 'mode-icons:for-mode "not a mode" mode))
  (exists (lambda (m)
            (let ([own (tables:ref icons m #f)])
              (if (and own (icons:has-file-icon? own))
                  own
                  (let ([language (%own-language-icon m)])
                    (and language (icons:has-file-icon? language) language)))))
          (modes:ancestry mode)))

(define (for-buffer buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'mode-icons:for-buffer "not a buffer" buffer))
  (for-mode (modes:major-mode buffer)))

(define (show-icon view)
  (let ([b (views:buffer view)])
    (and b
         (cond
           [(for-buffer b) => icons:file-icon]
           [else (icons:icon 'file)]))))

(ui:define-segment icon (show show-icon))
