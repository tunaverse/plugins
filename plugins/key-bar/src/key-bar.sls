#!tuna
(plugin key-bar)
(import (ui) (views) (layout) (icons) (web) (haml) (tables))

(tables:define-table segments
  "Where segments show: each segment's place, a real number, the lowest first. A segment's show procedure is given the selected view.")

(define (%segment-html name view)
  (let ([content (ui:segment-content name view)])
    (and content (ui:segment-element name "key-bar-segment" content))))

(define (%draw client)
  (let ([view (layout:selected-view)] [entries (ui:placed-segments segments real?)])
    (haml (:div.key-bar ([role "toolbar"] [aria-label "Keys"] [data-tuna-at (views:view-mark layout:screen-view)])
            (filter values
              (map (lambda (e) (%segment-html (car e) view))
                   (list-sort (lambda (a b) (< (cdr a) (cdr b))) entries)))))))

(ui:define-segment escape (show (lambda (view) (ui:key "ESC" "esc" "Escape"))))
(ui:define-segment tab (show (lambda (view) (ui:key "TAB"))))
(ui:define-segment control (show (lambda (view) (ui:key "C-" "ctrl" "Control"))))
(ui:define-segment meta (show (lambda (view) (ui:key "M-"))))
(ui:define-segment super (show (lambda (view) (ui:key "s-"))))
(ui:define-segment left (show (lambda (view) (ui:key "<left>" "←" "Left"))))
(ui:define-segment down (show (lambda (view) (ui:key "<down>" "↓" "Down"))))
(ui:define-segment up (show (lambda (view) (ui:key "<up>" "↑" "Up"))))
(ui:define-segment right (show (lambda (view) (ui:key "<right>" "→" "Right"))))

;; The press is kept from the page's other listeners: it would take the
;; focus from the text, and Tuna's answer to it would give the focus back.
(ui:define-segment toggle
  (show
    (lambda (place)
      (haml (:button.key-bar-toggle ([type "button"] [tabindex "-1"] [aria-label "Keyboard"]
                                     [data-on:mousedown "evt.preventDefault(); evt.stopPropagation()"]
                                     [data-on:click "@tunaToggleKeyboard()"])
              (icons:icon 'keyboard "⌨"))))))

(tables:set! segments escape 10)
(tables:set! segments tab 20)
(tables:set! segments control 30)
(tables:set! segments meta 40)
(tables:set! segments super 50)
(tables:set! web:stylesheets 'key-bar "key-bar/key-bar.css")
(tables:set! layout:below-screen 'key-bar %draw)
