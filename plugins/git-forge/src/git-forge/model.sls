#!tuna
(plugin (git-forge model))

;; Every field a forge has no value for is #f, and a state with no name here
;; is the forge's own word, a string.

(define-record-type host
  (sealed #t)
  (fields kind name))

(define-record-type repository
  (sealed #t)
  (fields host owner name))

(define (repository-full-name r)
  (string-append (repository-owner r) "/" (repository-name r)))

(define (repository-kind r) (host-kind (repository-host r)))

;; A pull request, or an issue when PULL is #f. TIMELINE is #f when only the
;; row of a list was read. STATE is open, closed or merged; times are seconds
;; since the epoch; LABELS are (name . color) pairs. MINE? says you wrote it,
;; WRITER? that you may write to its repository, and each of the four is #f
;; where the forge was not asked.
(define-record-type topic
  (sealed #t)
  (fields repository number title state draft? author url created updated body labels assignees comment-count
          pull timeline mine? locked? archived? writer?))

;; HEAD-REPOSITORY is "owner/name", #f once deleted. REVIEW-DECISION is
;; approved, changes-requested or review-required; MERGEABLE is mergeable or
;; conflicting; CHECK-STATE is passed, failed or pending, and CHECK-COUNTS
;; (passed failed total) with the skipped ones left out. THREADS, CHECKS and
;; COMMITS are #f when only the row of a list was read.
(define-record-type pull
  (sealed #t)
  (fields base-branch base-commit head-branch head-commit head-repository maintainer-can-modify? default-branch
          review-decision mergeable additions deletions changed-files check-state check-counts
          review-requests reviews threads checks commits))

;; KIND is comment, review, commit, force-push, review-requested, labeled,
;; unlabeled, assigned, unassigned, renamed, merged, closed, reopened,
;; ready-for-review, converted-to-draft, cross-referenced or the forge's
;; word. DETAIL is, by kind: a review; a commit; (before . after) commits;
;; the reviewer asked; the label's name; the login; (old . new) titles; the
;; merge commit; (number . title) of what refers here.
(define-record-type event
  (sealed #t)
  (fields kind actor time body detail))

;; STATE is approved, changes-requested, commented, dismissed or pending.
(define-record-type review
  (sealed #t)
  (fields author state body time commit))

;; SIDE is old or new, SUBJECT line or file. LINE is #f once the line is gone,
;; ORIGINAL-LINE staying.
(define-record-type thread
  (sealed #t)
  (fields id subject path line start-line original-line side resolved? outdated? comments))

(define-record-type comment
  (sealed #t)
  (fields author body time commit outdated?))

;; STATE is passed, failed, pending, skipped, cancelled or neutral.
(define-record-type check
  (sealed #t)
  (fields name state url required? workflow description))

(define-record-type commit
  (sealed #t)
  (fields oid headline time))

;; The rows of one list, TOTAL of which the forge holds, MORE? when not all
;; are here, PARTIAL? when single sign-on left some out.
(define-record-type listing
  (sealed #t)
  (fields topics total more? partial?))

;; A comment or a review of yours that the forge holds. TIME is the forge's
;; own text of it, which sorts as time does; STATE and COMMIT are a review's.
(define-record-type posted
  (sealed #t)
  (fields id time body state commit mine?))

;; What a forge says of a topic as a message to it is about to be sent, or is
;; looked for. SUBJECT is what a write names, HEAD a pull request's, and
;; SINCE-READ how many commits came after the one asked about, #f when that
;; one is no longer among them. POSTED are the latest comments or reviews,
;; newest first.
(define-record-type standing
  (sealed #t)
  (fields subject topic head since-read posted))
