#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define attribute sidebar-test/panels:attribute)

(buffers:make "*scratch*" "")

(define (more) (or (buffers:find " *More*") (buffers:make " *More*" "")))
(define (last) (or (buffers:find " *Last*") (buffers:make " *Last*" "")))

(sidebar:add! "Explorer" 'files (list files more outline) notes (sidebar:collapsed last))
(timers:sleep 0)

(test "a view its section gained is as closed as the section, and a section the item gained is as the configuration says; the others keep their sizes"
  (check-equal? '((collapsed "Files" " *More*" "Symbols") ("Notes") (collapsed " *Last*")) (sections "Explorer"))
  (check-equal? '(content content #f) (map (lambda (b) (attribute (b) 'size)) (list files more outline)))
  (check-equal? 5 (attribute (outline) 'weight))
  (timers:sleep 0))
