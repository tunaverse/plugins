#!tuna
(plugin (views-test own))
(import (buffers) (document) (views))

;; Kinds that draw the element their node's attributes name, each of
;; another content: what a view does for such an element depends on
;; nothing else of the kind.
(define (draw node view)
  (views:draw-element view node (document:node-attribute node 'tag "div") (document:node-attribute node 'attributes '())))

(buffers:define-kind page (content nodes))
(buffers:define-kind boxes (content nodes) (draw draw))
(buffers:define-kind grid (content nodes) (whole) (draw draw))
(buffers:define-kind text (draw draw))
(buffers:define-kind run (inline) (draw draw))
(buffers:define-kind atom (content atom) (draw draw))
(buffers:define-kind plain)

(define (of kind tag attributes . content)
  (apply kind (list (cons 'tag tag) (cons 'attributes attributes)) content))

(define (%td . content) (apply of text "td" '(("style" . "border: 1px solid; padding: 4px 8px; vertical-align: top")) content))

(define (%table rows . attributes)
  (of grid "table" (cons '("style" . "border-collapse: collapse; font: 15px/1.3 sans-serif") attributes)
      (apply of boxes "tbody" '() (map (lambda (cells) (apply of boxes "tr" '() cells)) rows))))

;; A page as a sender or an author would set one: paragraphs, a list, a
;; table with tables in its cells, and a box that lays its items across:
;; the nodes of a buffer's root.
(define (sample)
  (list
    (plain '() "before\n")
    (of boxes "section" '(("class" . "sample"))
      (of text "h2" '() "Heading here\n")
      (of text "p" '() "Paragraph one has " (of run "strong" '() "strong words") " and more of them.\n")
      (of text "p" '() "Paragraph two follows it.\n")
      (of boxes "ul" '() (of text "li" '() "apple item\n") (of text "li" '() "banana item\n") (of text "li" '() "cherry item\n")))
    (%table
      (list (list (%td "corner cell\n") (%td "second cell of the row\n"))
            (list (of boxes "td" '(("style" . "border: 1px solid; padding: 0; vertical-align: top"))
                      (%table (list (list (%td "inner one\n") (%td "inner two\n"))
                                    (list (of boxes "td" '() (%table (list (list (%td "deepest left\n") (%td "deepest right\n"))))) (%td "inner four\n")))))
                  (%td "beside the inner table\n"))))
    (of grid "div" '(("style" . "display: flex; gap: 20px; font: 15px/1.3 sans-serif"))
        (of text "div" '(("style" . "flex: 1; background: rgb(128 128 128 / .2)")) "flex left has some words that wrap in it, as a column's words do when the column is narrow\n")
        (of text "div" '(("style" . "flex: 1")) "flex right\n"))
    (plain '() "after\n")))
