#!tuna
(plugin (git-forge backend))
(import (git-forge failure) (tables))

;; TRUSTED? says whether a host name, which comes from a remote's address
;; anyone may have written, is one to ask at all. ADDRESS gives the API's URL
;; for a host name. SIGN-IN, called on the main
;; thread, returns the credential of a host; REFUSED forgets it. FETCH,
;; called on a thread of its own, returns the document of a request; a list's
;; holds "nodes", "total", "more", "cursor" and "partial". READ turns a
;; document into model records. PULL-REF names the ref of a pull request's
;; head in its repository. LOOK and SEND are called on a thread of their own.
;; LOOK takes a topic's datum, whether its reviews rather than its comments
;; are wanted, the commit to count those after or #f, and the time back to
;; which all are read, or #f for the latest alone, and returns a
;; git-forge/model:standing. SEND takes that standing, the kind of message,
;; approve, request-changes, review or comment, its text and the commit a
;; verdict names; it raises a failure of kind unclear when the forge may have
;; acted, and any other when it has not. A field a forge cannot do is #f.
(define-record-type backend
  (sealed #t)
  (fields name trusted? address sign-in refused fetch read pull-ref look send))

(tables:define-table backends
  "Maps a forges:kind to a git-forge/backend:backend, which reads its pull requests and issues.")

(define (backend-for kind)
  "Returns the backend of the forge of KIND, or fails with the reason there is none."
  (or (tables:ref backends kind)
      (git-forge/failure:fail 'unsupported
        (string-append "Tuna cannot read pull requests or issues from " (symbol->string kind)))))

(define (able backend procedure what)
  "Returns PROCEDURE, a field of BACKEND, or fails saying the forge cannot do WHAT."
  (or procedure
      (git-forge/failure:fail 'unsupported (string-append (backend-name backend) " cannot " what))))
