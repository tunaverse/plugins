#!tuna
(import (options) (persist-text-scale-test scales) (persist-text-scale))

(options:set! persist-text-scale:fallback-to-previous? #f)

(persist-text-scale-test/scales:write-file! "kept.txt" "one\n")
(persist-text-scale-test/scales:adjust! (persist-text-scale-test/scales:visit "kept.txt") 2)
;; The user's own categories, which only look like a path under home.
(for-each
  (lambda (name path)
    (options:with ([persist-text-scale:category (lambda (b) (list 'file path))])
      (persist-text-scale-test/scales:adjust! (persist-text-scale-test/scales:named name) 3)))
  '("*one*" "*two*") '("~/kept.txt" "~x"))
(persist-text-scale-test/scales:adjust! (persist-text-scale-test/scales:named "*notes*") -1)
