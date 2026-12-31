#!tuna
(plugin (activities results))
(import (activities importing) (activities store) (activities text) (buffers) (document) (modes) (hooks) (tables))

(define %name "*activities import*")

(tables:define-table keymap "Keys in *activities import*.")

(hooks:define-hook mode-hook "Called in each buffer that turns on activities/results:mode.")

(modes:define-major-mode mode (parent modes:special) (lighter "Import") (keymap keymap) (hook mode-hook)
  (plugin-only #t))

(define (refusal name reason)
  "Returns a sentence saying why the file or folder NAME was not read."
  (if (string=? reason activities/store:no-times)
      (format "~a has ~a" name reason)
      (format "~a cannot be read: ~a" name reason)))

(define (%count keep? outcomes)
  (length (filter keep? outcomes)))

(define (%status? . statuses)
  (lambda (outcome) (and (memq (activities/store:outcome-status outcome) statuses) #t)))

(define (joined outcome)
  "Returns the activities of an added file's OUTCOME that also hold another file's recording."
  (let ([its (activities/store:outcome-recordings outcome)])
    (filter (lambda (a) (exists (lambda (id) (not (memv id its))) (activities/store:activity-recording-ids a)))
      (activities/store:outcome-activities outcome))))

(define (%joined-another? outcome) (and ((%status? 'added) outcome) (pair? (joined outcome))))

(define (%joined strings)
  (fold-left (lambda (all s) (string-append all ", " s)) (car strings) (cdr strings)))

(define (%counts outcomes)
  (let* ([here (%count (%status? 'known) outcomes)]
         [deleted (%count (%status? 'deleted) outcomes)]
         [another (%count %joined-another? outcomes)]
         [unread (%count (%status? 'unread) outcomes)]
         [parts (filter values
                  (list (and (> here 0) (format "~a here already" here))
                        (and (> deleted 0) (format "~a deleted before" deleted))
                        (and (> another 0) (format "~a joined another" another))
                        (and (> unread 0) (format "~a unread" unread))))])
    (if (null? parts) "" (string-append "; " (%joined parts)))))

(define (closing-line)
  (let* ([outcomes (map cdr (activities/importing:results))]
         [counted
          (if (activities/importing:folder-run?)
              (format "Imported ~a~a"
                (fold-left (lambda (n o) (+ n (length (activities/store:outcome-activities o)))) 0
                  (filter (%status? 'added) outcomes))
                (%counts outcomes))
              (format "Read ~a again~a" (activities/importing:read-again-count) (%counts outcomes)))]
         [stopped (activities/importing:interruption)])
    (if (not stopped)
        counted
        (let* ([why (activities/importing:interruption-why stopped)]
               [left (activities/importing:interruption-left stopped)]
               [folder? (activities/importing:interruption-folder-unread? stopped)]
               [files (format "~a ~a left~a" left (if (= left 1) "file" "files")
                        (if folder? " and a folder not read" ""))])
          (cond
            [why (format "Stopped: ~a; ~a. ~a" why files counted)]
            [(> left 0) (format "Stopped with ~a. ~a" files counted)]
            [folder? (format "Stopped before a folder was read. ~a" counted)]
            [else counted])))))

(define (%state-line)
  (let-values ([(done total again?) (activities/importing:progress)])
    (if done
        (format "~a ~a of ~a" (if again? "Reading again" "Importing") done total)
        (closing-line))))

(define (%lines result)
  (let ([path (car result)] [outcome (cdr result)])
    (cond
      [((%status? 'unread) outcome) (list (refusal path (activities/store:outcome-reason outcome)))]
      [(%joined-another? outcome)
       (list (format "~a is another recording of ~a" path (%joined (map activities/text:title (joined outcome)))))]
      [else '()])))

(define (%text)
  (fold-left (lambda (all line) (string-append all line "\n"))
    ""
    (cons (%state-line) (apply append (map %lines (activities/importing:results))))))

(define (%first-line-length text)
  (let loop ([i 0])
    (if (or (= i (string-length text)) (char=? (string-ref text i) #\newline))
        i
        (loop (+ i 1)))))

(define (%starts-with? text start)
  (and (>= (string-length text) (string-length start))
       (string=? start (substring text 0 (string-length start)))))

;; A run adds lines and changes the first, and replacing only those leaves
;; point where the user reads. The text sits inside the buffer's one node,
;; between its two ends.
(define (%write! b)
  (let* ([doc (buffers:document b)]
         [end (- (document:length doc) 1)]
         [old (buffers:text-between doc 1 end)]
         [new (%text)]
         [old-head (%first-line-length old)]
         [new-head (%first-line-length new)]
         [old-rest (substring old old-head (string-length old))]
         [new-rest (substring new new-head (string-length new))])
    (buffers:with-read-only-inhibited b
      (cond
        [(string=? old new)]
        [(and (> (string-length old) 0) (%starts-with? new-rest old-rest))
         (unless (string=? old-rest new-rest)
           (buffers:insert! b end (substring new-rest (string-length old-rest) (string-length new-rest))))
         (unless (string=? (substring old 0 old-head) (substring new 0 new-head))
           (buffers:replace! b 1 (document:position doc old-head (document:unit characters))
             (substring new 0 new-head)))]
        [else (buffers:replace! b 1 end new)]))))

(define (buffer)
  "Returns the buffer *activities import*, made if there is none, showing the run."
  (let ([b (or (buffers:find %name)
               (let ([b (buffers:make %name "")])
                 (buffers:set-silent! b #t)
                 (modes:set-major-mode mode b)
                 (buffers:set-read-only! b #t)
                 b))])
    (%write! b)
    b))

(define (%rewrite)
  (let ([b (buffers:find %name)])
    (when b (%write! b))))

(hooks:add! activities/importing:progressed %rewrite)
