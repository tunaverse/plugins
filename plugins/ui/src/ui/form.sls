#!tuna
(plugin (ui form))
(import (ui) (buffers) (document) (views) (layout) (editing) (commands) (keys) (modes) (files) (ask) (icons) (web) (haml)
        (hooks) (options) (tables))

(tables:define-table keymap "Keys in a form.")
(tables:define-table press-keymap "Clicks on a choice or a button of a form.")
(hooks:define-hook mode-hook "Called in each form when its mode is set, before the hook of the form's own mode.")
(modes:define-major-mode mode (lighter "Form") (keymap keymap) (hook mode-hook) (plugin-only #t))

;;; What a form is described with

(define-record-type (%title %make-title %title?) (sealed #t) (fields text))
(define-record-type (%row %make-row %row?) (sealed #t) (fields label items))
(define-record-type (%note %make-note %note?) (sealed #t) (fields level name text))

;; kind is input, lines, one-of, several-of or button. what is the type of
;; an input, the choices of a one-of or several-of and the label of a
;; button; more is what stands in place of a one-of's choices, and whether
;; a button is the main one.
(define-record-type (%field %make-field %field?) (sealed #t) (fields kind name size empty before what more))

;; What fields of one line do beside being typed in. node makes a datum of
;; the type's own kind, whose keymap has the type's keys. Each of the
;; others may be #f.
(define-record-type (%type %make-type field-type?)
  (sealed #t)
  (fields node selects? entered typed leaving settled below close))

(define (field-type node selects? entered typed leaving settled below close)
  "Returns a type of field for a plugin that helps with what is typed in it. NODE is the constructor of a kind defined with (inline), (isolating), (consent ui/form:one-line?), (draw ui/form:draw-input) and the type's keymap. SELECTS? is whether entering the field selects its text. The others are procedures of the form and the field's name, or #f, run with the form's view current: ENTERED once point is in the field; TYPED after a command that changed its text, given that command too; LEAVING before a key that goes to another field moves point out of it, and not before check!; SETTLED once point is out, returning the text it is to hold or #f; BELOW returns what is drawn under the row while point is in the field; CLOSE closes what the type has open, as before check! too, and returns whether there was any."
  (%make-type node selects? entered typed leaving settled below close))

(define (title text)
  "Describes the title of a form."
  (%make-title text))

(define (row label . items)
  "Describes a row of a form: its LABEL and ITEMS, which are fields, notes, and datums of the caller's own inline kinds."
  (%make-row label items))

(define (field type name size empty before)
  "Describes a field of TYPE, made with field-type; the others are as for text."
  (%make-field 'input name size empty before type #f))

(define (text name size empty . before)
  "Describes a field of one line. SIZE is its width at least, such as 12rem; EMPTY, a string or #f, is what it shows while empty, an example of what goes in it; BEFORE a word before it, where a row has several fields."
  (field %plain name size empty (and (pair? before) (car before))))

(define (lines name empty)
  "Describes a field of as many lines as are typed, alone in its row, showing EMPTY while empty."
  (%make-field 'lines name #f empty #f #f #f))

(define (number name size)
  "Describes a field of one line for a number, which entering selects, so that typing replaces it."
  (field %replaced name size #f #f))

(define (one-of name choices . instead)
  "Describes buttons of which one is chosen. CHOICES are pairs of a value, compared by eq?, and a label. INSTEAD, a string or #f, stands in their place while there is nothing to choose."
  (%make-field 'one-of name #f #f #f choices (and (pair? instead) (car instead))))

(define (several-of name choices)
  "Describes buttons of which any number are chosen; the value is the list of those, in the order of CHOICES."
  (%make-field 'several-of name #f #f #f choices #f))

(define (button command label key . main?)
  "Describes a button that runs COMMAND in the form, with its LABEL and the KEY it shows. MAIN? is for the one that ends the form."
  (%make-field 'button (commands:command-name command) key #f #f label (and (pair? main?) (car main?))))

(define (note text)
  "Describes what a row says under its fields."
  (%make-note 'note #f text))

(define (aside text)
  "Describes what a row says beside its fields, in sight while a list hangs under them."
  (%make-note 'aside #f text))

(define (mistake name text)
  "Describes what is wrong with the field NAME. It is said quietly beside the field while point is in it, and in the colour of an error under it after."
  (%make-note 'mistake name text))

(define (missing name text)
  "Describes that the field NAME is to be filled in still, which is said once check! has been called."
  (%make-note 'missing name text))

;;; A form

;; version is the buffer's that the rows are of, and read the one that
;; values are of. place is the field point was in after the last command, and typed its
;; text then. spot is the choice of a several-of that keys act on. first is
;; what the form held as it was made, and from the buffer its view showed
;; before, with point.
(define-record-type (%form %make-form form?)
  (sealed #t)
  (fields buffer describe (mutable values) (mutable first) (mutable offers) (mutable rows) (mutable version) (mutable read) (mutable place) (mutable typed)
    (mutable spot) (mutable checked?) (mutable from)))

(define %forms (make-ephemeron-eq-hashtable))

(define (of-buffer b) "Returns the form in the buffer B, or #f." (eq-hashtable-ref %forms b #f))

(define (in view) "Returns the form that VIEW shows, or #f." (and view (views:buffer view) (of-buffer (views:buffer view))))

(define (%here who) (or (in (views:current)) (error who "Not in a form")))

(define (buffer form) "Returns the buffer of FORM." (%form-buffer form))

(define (value form name)
  "Returns what the field NAME of FORM holds, or held when a choice took it away: a string, the value of a one-of's choice, or a list of those of a several-of. A field never filled in holds an empty string."
  (%read! form)
  (cond [(assq name (%form-values form)) => cdr] [else ""]))

(define (%trimmed s)
  (let* ([n (string-length s)]
         [from (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [to (let loop ([i n]) (if (and (fx> i from) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s from to)))

(define (given form name)
  "Returns the text of the field NAME of FORM with no space around it, or #f for none."
  (let ([s (%trimmed (value form name))]) (and (not (string=? s "")) s)))

(define (%merged new old) (append new (remp (lambda (p) (assq (car p) new)) old)))
(define (%keep! form values) (%form-values-set! form (%merged values (%form-values form))))

(define (offer! form name text)
  "Fills the field NAME of FORM with TEXT while it is empty or holds what was offered before, but not while point is in it. Entering the field selects an offer, so that typing replaces it. It shows with the next update!; the procedure that describes the form may offer too."
  (let ([now (value form name)] [before (assq name (%form-offers form))])
    (when (and (not (eq? name (%form-place form))) (or (string=? "" now) (and before (string=? now (cdr before)))))
      (%form-offers-set! form (%merged (list (cons name text)) (%form-offers form)))
      (%keep! form (list (cons name text))))))

(define (place form) "Returns the name of the field of FORM that point was in after the last command, or #f." (%form-place form))

(define (%offered? form name) (let ([o (assq name (%form-offers form))]) (and o (not (string=? "" (cdr o))) (string=? (cdr o) (value form name)))))

(define (changed? form)
  "Returns whether the user changed anything in FORM since it was made."
  (%read! form)
  (exists (lambda (v) (let ([before (assq (car v) (%form-first form))]) (not (or (equal? (cdr v) (if before (cdr before) "")) (%offered? form (car v))))))
    (%form-values form)))

(define (checked? form)
  "Returns whether check! has been called for FORM, after which nothing wrong is left unsaid."
  (%form-checked? form))

(define (%fields form)
  (apply append (map (lambda (r) (if (%row? r) (filter %field? (%row-items r)) '())) (%form-rows form))))

(define (%field-named form name) (find (lambda (f) (eq? name (%field-name f))) (%fields form)))

;;; Its nodes

(define (%fixed node edit) "Text goes in the fields")

(define (%line-end? c) (memv c '(#\newline #\return)))
(define (%without-end s) (let loop ([n (string-length s)]) (if (and (fx> n 0) (%line-end? (string-ref s (fx- n 1)))) (loop (fx- n 1)) (substring s 0 n))))
(define (%one-line s) (if (exists %line-end? (string->list s)) (list->string (remp %line-end? (string->list s))) s))

;; What is copied from a terminal often ends its line, so a line's end is let
;; in and then taken out.
(define (one-line? node edit)
  "Consents to text of one line: the consent of the kind of a field-type."
  (if (exists (lambda (c) (memv c '(#\newline #\return #\tab))) (string->list (%without-end (document:text (buffers:piece-document (buffers:edit-inserted edit))))))
      "A field holds one line"
      #t))

(define (%any-text? node edit) #t)

(define (%name node) (document:node-attribute node 'name #f))
(define (%input? node) (not (document:atom? node)))

(define (%draw-page node view) (haml (:div.ui-form (views:draw-children view node))))
(define (%draw-title node view) (haml (:h1.ui-form-title (views:draw-children view node))))

(define (%row-of form node)
  (let ([key (document:node-attribute node 'key)]) (find (lambda (r) (and (%row? r) (equal? key (%row-key r)))) (%form-rows form))))

(define (field-at form view)
  "Returns the name of the field of FORM that point of VIEW is in, or #f."
  (let ([node (%node-at form (views:point view))]) (and node (%name node))))

(define (%draw-row node view)
  (let* ([form (in view)] [r (and form (%row-of form node))])
    (if (not r)
        '()
        (let* ([now (field-at form view)] [field (and now (%field-named form now))] [below (and field (memq field (%row-items r)) (%help field %type-below))]
               [notes (filter (lambda (n) (and (%note? n) (%shown? form n))) (%row-items r))] [beside? (lambda (n) (%beside? form n now))])
          (haml
            (:div.ui-form-row
              (:span.ui-form-label (%row-label r))
              (:div.ui-form-content
                (:div.ui-form-fields (views:draw-children view node)
                  (map (lambda (n) (haml (:span.ui-form-aside (%note-text n)))) (filter beside? notes)))
                (map (lambda (n) (%draw-note form n now)) (remp beside? notes))
                (when below (below form now)))))))))

(define (%help field accessor) (and (eq? 'input (%field-kind field)) (accessor (%field-what field))))

(define (%shown? form n) (or (not (eq? 'missing (%note-level n))) (%form-checked? form)))
(define (%wrong? form n now)
  (case (%note-level n) [(note aside) #f] [(missing) (%form-checked? form)] [else (or (%form-checked? form) (not (eq? now (%note-name n))))]))

;; Said under the field, a mistake that comes and goes with each letter
;; would move all that is below it, a list or a month too.
(define (%beside? form n now)
  (or (eq? 'aside (%note-level n)) (and (eq? 'mistake (%note-level n)) (eq? now (%note-name n)) (not (%wrong? form n now)))))

(define (%draw-note form n now)
  (cond
    [(%wrong? form n now) (haml (:p.ui-form-note ([data-level "mistake"]) (icons:icon 'error "Mistake") (:span (%note-text n))))]
    [else (haml (:p.ui-form-note (:span (%note-text n))))]))

(define (%wrong-field? form name now)
  (exists (lambda (r) (and (%row? r) (exists (lambda (n) (and (%note? n) (eq? name (%note-name n)) (%wrong? form n now))) (%row-items r)))) (%form-rows form)))

(define (%label-of form name)
  (let ([r (find (lambda (r) (and (%row? r) (exists (lambda (f) (and (%field? f) (eq? name (%field-name f)))) (%row-items r)))) (%form-rows form))])
    (if r (%row-label r) "")))

(define (draw-input node view)
  "Draws a field of one line: the draw of the kind of a field-type."
  (let* ([form (in view)] [name (%name node)] [field (and form (%field-named form name))])
    (if (not field)
        '()
        (let ([now (field-at form view)] [lines? (eq? 'lines (%field-kind field))])
          (haml
            (:span.ui-form-question
              (when (%field-before field) (:span.ui-form-before (%field-before field)))
              (:span.ui-form-input ([aria-current (and (eq? now name) "true")]
                                    [aria-label (string-append (%label-of form name) (if (%field-before field) (string-append ", " (%field-before field)) ""))]
                                    [aria-invalid (and (%wrong-field? form name now) "true")]
                                    [data-name (symbol->string name)] [data-lines (and lines? "many")]
                                    [style "--ui-form-input-size:" (or (%field-size field) "30rem")])
                (views:draw-children view node)
                (when (and (string=? "" (%text-in node)) (%field-empty field)) (:span.ui-form-empty (%field-empty field))))))))))

(define (%draw-choice form field i chosen? current?)
  (haml (:button.ui-form-choice ([type "button"] [tabindex "-1"] [aria-pressed (if chosen? "true" "false")] [aria-current (and current? "true")]
                                 [data-tuna-at (views:keymap-mark press-keymap (number->string i))])
          (cdr (list-ref (%field-what field) i)))))

(define (%draw-atom node view)
  (let* ([form (in view)] [name (%name node)] [field (and form (%field-named form name))])
    (if (not field)
        '()
        (let ([here? (fx= (views:point view) (document:node-start node))] [now (value form name)])
          (case (%field-kind field)
            [(button)
             (haml (:button.ui-button ([class (and (%field-more field) "ui-form-main")] [type "button"] [tabindex "-1"] [aria-current (and here? "true")]
                                       [data-tuna-at (views:keymap-mark press-keymap)])
                     (%field-what field) (when (%field-size field) (:kbd.ui-form-key (%field-size field)))))]
            [(one-of)
             (haml (:span.ui-form-choices ([aria-current (and here? "true")] [data-name (symbol->string name)])
                     (if (%field-more field)
                         (haml (:span.ui-form-instead (%field-more field)))
                         (map (lambda (c i) (%draw-choice form field i (eq? now (car c)) #f)) (%field-what field) (iota (length (%field-what field)))))))]
            [else
             (haml (:span.ui-form-choices ([data-name (symbol->string name)])
                     (map (lambda (c i) (%draw-choice form field i (and (memq (car c) now) #t) (and here? (fx= i (%form-spot form)))))
                       (%field-what field) (iota (length (%field-what field))))))])))))

(buffers:define-kind %page (content nodes) (consent %fixed) (draw %draw-page))
(buffers:define-kind %heading (consent %fixed) (stops none) (draw %draw-title))
(buffers:define-kind %line-row (whole) (consent %fixed) (stops children) (draw %draw-row))
(buffers:define-kind %block-row (content nodes) (whole) (consent %fixed) (stops children) (draw %draw-row))
(buffers:define-kind %input (inline) (isolating) (consent one-line?) (draw draw-input))
(buffers:define-kind %lines-input (isolating) (consent %any-text?) (draw draw-input))
(buffers:define-kind %atom (content atom) (inline) (draw %draw-atom))

(define %plain (field-type %input #f #f #f #f #f #f #f))
(define %replaced (field-type %input #t #f #f #f #f #f #f))

(define (%row-key r)
  (let ([f (find %field? (%row-items r))]) (if f (cons 'row (%field-name f)) (cons 'row (%row-label r)))))

(define (%field-datum form f)
  (let ([attributes (list (cons 'key (%field-name f)) (cons 'name (%field-name f)))])
    (case (%field-kind f)
      [(one-of several-of button) (%atom attributes)]
      [(lines) (%lines-input attributes (value form (%field-name f)) "\n")]
      [else ((%type-node (%field-what f)) attributes (value form (%field-name f)))])))

(define (%row-datum form r)
  (let ([key (list (cons 'key (%row-key r)))] [items (remp %note? (%row-items r))])
    (if (exists (lambda (i) (and (%field? i) (eq? 'lines (%field-kind i)))) items)
        (apply %block-row key (map (lambda (i) (%field-datum form i)) items))
        ;; Without a space between them, the end of one field and the start
        ;; of the next are one place, and typing goes to the wrong one.
        (apply %line-row key
          (append (fold-right (lambda (i rest) (cons* (if (%field? i) (%field-datum form i) i) (if (null? rest) '() (cons " " rest)))) '() items) (list "\n"))))))

(define (%datum form r)
  (cond [(%title? r) (%heading '((key . title)) (%title-text r) "\n")] [(%row? r) (%row-datum form r)] [else r]))

(define (%nodes form)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document (%form-buffer form)) 0)])
      (document:for-each-child node (document:node-start node) (document:node-end node)
        (lambda (child at)
          (when (document:node? child)
            (cond [(%name child) (set! found (cons child found))] [(not (document:atom? child)) (walk child)])))))
    (reverse found)))

(define (%node-named form name) (find (lambda (n) (eq? name (%name n))) (%nodes form)))

(define (%node-at form p) (find (lambda (n) (and (fx<= (document:node-start n) p) (fx< p (document:node-end n)))) (%nodes form)))

(define (type-at form view)
  "Returns the type of the field of FORM that point of VIEW is in, or #f where it has none."
  (let* ([name (field-at form view)] [f (and name (%field-named form name))]) (and f (eq? 'input (%field-kind f)) (%field-what f))))

(define (text-range form name)
  "Returns where the text of the field NAME of FORM starts and ends in its buffer."
  (let ([n (%node-named form name)]) (values (fx+ (document:node-start n) 1) (fx- (document:node-end n) 1))))

(define (%text-in n)
  (let ([s (document:text (document:node-document n) (fx+ (document:node-start n) 1) (fx- (document:node-end n) 1))])
    ;; The last line's end is the block's, not the text's.
    (if (and (eq? (document:node-kind n) %lines-kind) (fx> (string-length s) 0) (char=? #\newline (string-ref s (fx- (string-length s) 1))))
        (substring s 0 (fx- (string-length s) 1))
        s)))

(define %lines-kind (buffers:kind-name (buffers:constructor-kind %lines-input)))

;;; Writing it

(define (%read! form)
  (let ([version (buffers:version (%form-buffer form))])
    (unless (fx= version (%form-read form))
      (%form-read-set! form version)
      (%keep! form
        (map (lambda (n) (cons (%name n) (if (eq? (document:node-kind n) %lines-kind) (%text-in n) (%one-line (%text-in n))))) (filter %input? (%nodes form)))))))

;; Undoing is for what was typed: it cannot take back a choice, which is no
;; text.
(define (%write! form)
  (let ([b (%form-buffer form)])
    (%form-rows-set! form ((%form-describe form) form))
    (buffers:with-silent-edits b
      (buffers:reconcile! b (document:token (buffers:document b) 0) (map (lambda (r) (%datum form r)) (%form-rows form))))
    (%form-version-set! form (buffers:version b))
    (%form-read-set! form (buffers:version b))))

(define (update! form)
  "Reads what is typed in FORM, asks for its rows anew and shows them."
  (%read! form)
  (%write! form))

(define (set-values! form values)
  "Puts VALUES, pairs of a field's name and its value, in FORM."
  (%read! form)
  (%keep! form values)
  (%write! form))

(define (set-text! form name text)
  "Puts TEXT in the field NAME of FORM for the user, as an arrow in a date does, and selects it if its type does."
  (set-values! form (list (cons name text)))
  (when (eq? name (%form-place form)) (%form-typed-set! form text))
  (go-to! form name))

(define (make name own-mode values describe)
  "Makes a form in a buffer called NAME and returns it. OWN-MODE is a mode derived from ui/form:mode. VALUES are pairs of a field's name and its value. DESCRIBE takes the form and returns its rows, made with title and row; it is called after each change of what the form holds, so it is also where the caller learns what the form says."
  (let* ([b (buffers:make name (%page '()))] [form (%make-form b describe values '() '() '() 0 (buffers:version b) #f #f 0 #f #f)])
    (eq-hashtable-set! %forms b form)
    (modes:set-major-mode own-mode b)
    (buffers:with-buffer b
      (options:set-local! files:offer-save? #f views:wrap-lines #t editing:delete-selection #t))
    (%write! form)
    (%form-first-set! form (%form-values form))
    form))

;;; Where point is

(define (%view-of form) (if (eq? form (in (views:current))) (views:current) (find values (views:showing (%form-buffer form)))))

(define (%selects? form field)
  (and field (or (%help field %type-selects?) (%offered? form (%field-name field)))))

(define (%select-all! view node) (views:set-mark! view (and (fx> (document:node-end node) (fx+ (document:node-start node) 2)) (fx+ (document:node-start node) 1))))

(define (go-to! form name)
  "Puts point at the end of the field NAME of FORM, or on its choices or button. Does nothing when no row has it."
  (let ([node (%node-named form name)] [view (%view-of form)])
    (when (and node view)
      (cond
        [(%input? node)
         (views:set-point! view (if (eq? (document:node-kind node) %lines-kind) (fx+ (document:node-start node) 1 (string-length (%text-in node))) (fx- (document:node-end node) 1)))
         (if (%selects? form (%field-named form name)) (%select-all! view node) (views:set-mark! view #f))]
        [else (views:set-point! view (document:node-start node)) (views:set-mark! view #f)]))))

(define (check! form)
  "Raises what is wrong or missing first in FORM, with point put there, and from then on shows all that is missing. Returns when there is nothing."
  (let ([view (%view-of form)] [field (and (%form-place form) (%field-named form (%form-place form)))])
    (when (and view field) (%run-help form view field %type-close)))
  (%left! form)
  (%form-place-set! form #f)
  (update! form)
  (%form-checked?-set! form #t)
  (let ([n (find (lambda (n) (memq (%note-level n) '(mistake missing))) (apply append (map (lambda (r) (if (%row? r) (filter %note? (%row-items r)) '())) (%form-rows form))))])
    (when n
      (go-to! form (%note-name n))
      (error 'ui/form (%note-text n)))))

;;; After each command

(define (%run-help form view field accessor . arguments)
  (let ([p (and field (%help field accessor))])
    (and p (views:with-view view (apply p form (%field-name field) arguments)))))

(define (%left! form)
  (let* ([field (and (%form-place form) (%field-named form (%form-place form)))] [settled (and field (%help field %type-settled))]
         [text (and settled (settled form (%field-name field)))])
    (when (and text (not (string=? text (value form (%field-name field)))))
      (set-values! form (list (cons (%field-name field) text))))))

(define (%entered! form view name)
  (%left! form)
  (%form-place-set! form name)
  (%form-spot-set! form 0)
  ;; What the rows say may hang on where point is, as an offer does.
  (update! form)
  (let ([field (and name (%field-named form name))])
    (when field
      (%form-typed-set! form (value form name))
      ;; A click puts point inside the text, and selecting to there would
      ;; leave the rest behind what is typed.
      (when (%help field %type-selects?) (views:with-view view (go-to! form name)))
      (%run-help form view field %type-entered))))

(define (%settle! form command)
  (unless (fx= (buffers:version (%form-buffer form)) (%form-version form)) (update! form))
  (let* ([selected (layout:selected-view)] [view (find (lambda (v) (eq? v selected)) (views:showing (%form-buffer form)))]
         [name (and view (field-at form view))] [field (and name (%field-named form name))])
    (cond
      ;; A prompt or another view that point goes to and comes back from
      ;; leaves the field as it was.
      [(not view) (values)]
      [(not (eq? name (%form-place form))) (%entered! form view name)]
      [(and field (eq? 'input (%field-kind field)) (not (equal? (value form name) (%form-typed form))))
       (%form-typed-set! form (value form name))
       (%run-help form view field %type-typed command)])))

(define (%after-command command)
  (vector-for-each (lambda (form) (when (buffers:live? (%form-buffer form)) (%settle! form command))) (hashtable-values %forms)))

;;; Keys

(define (%field-here form view) (let ([name (field-at form view)]) (and name (%field-named form name))))

(define (%move! who n)
  (let* ([form (%here who)] [view (views:current)] [field (%field-here form view)])
    (when field (%run-help form view field %type-leaving))
    (let* ([names (map %name (%nodes form))] [now (field-at form view)] [k (length names)]
           [at (let loop ([l names] [i 0]) (cond [(null? l) #f] [(eq? now (car l)) i] [else (loop (cdr l) (fx+ i 1))]))])
      (when (fx> k 0) (go-to! form (list-ref names (if at (fxmodulo (fx+ at n) k) 0)))))))

(commands:define-command (next-field) "Goes to the next field, choice or button of the form." (%move! 'ui/form:next-field 1))
(commands:define-command (previous-field) "Goes to the field, choice or button before." (%move! 'ui/form:previous-field -1))

(define (%index-of value choices) (let loop ([l choices] [i 0]) (cond [(null? l) #f] [(eq? value (caar l)) i] [else (loop (cdr l) (fx+ i 1))])))

(define (%choose! form field i)
  (let ([name (%field-name field)] [v (car (list-ref (%field-what field) i))])
    (set-values! form
      (list (cons name
              (if (eq? 'one-of (%field-kind field))
                  v
                  (let ([now (value form name)]) (filter (lambda (c) (if (eq? c v) (not (memq c now)) (memq c now))) (map car (%field-what field))))))))
    (go-to! form name)))

(define (%step-choice! who form field by)
  (let ([n (length (%field-what field))])
    (cond
      [(%field-more field) => (lambda (instead) (error who instead))]
      [else (%choose! form field (fxmodulo (fx+ (or (%index-of (value form (%field-name field)) (%field-what field)) 0) by) n))])))

(define (%step-across! who by fallback)
  (let* ([form (%here who)] [view (views:current)] [field (%field-here form view)])
    (case (and field (%field-kind field))
      [(one-of) (%step-choice! who form field by)]
      [(several-of) (%form-spot-set! form (fxmodulo (fx+ (%form-spot form) by) (length (%field-what field))))]
      [(button) (%move! who by)]
      [else (commands:run fallback)])))

(commands:define-command (right) "On choices, goes to the one after; on a button, to the next; in a field, a letter on." (%step-across! 'ui/form:right 1 editing:forward-char))
(commands:define-command (left) "On choices, goes to the one before; on a button, to the one before; in a field, a letter back." (%step-across! 'ui/form:left -1 editing:backward-char))

(define (%step-down! who by command)
  (let* ([form (%here who)] [view (views:current)] [field (%field-here form view)])
    (if (and field (eq? 'lines (%field-kind field))
             (let-values ([(start end) (text-range form (%field-name field))])
               (not (fx= (views:point view) (if (fx< by 0) start (fx+ start (string-length (value form (%field-name field)))))))))
        (commands:run command)
        (%move! who by))))

(commands:define-command (down) "Goes to the next field, or a line down where the field has one." (%step-down! 'ui/form:down 1 editing:next-line))
(commands:define-command (up) "Goes to the field before, or a line up where the field has one." (%step-down! 'ui/form:up -1 editing:previous-line))

(define (%push! view name) (views:with-view view (commands:run (commands:command-named name))))

(commands:define-command (choose-or-type)
  "On choices, chooses the next or turns the one the keys are at on or off; on a button, presses it; in a field, types a space."
  (let* ([form (%here 'ui/form:choose-or-type)] [view (views:current)] [field (%field-here form view)])
    (case (and field (%field-kind field))
      [(one-of) (%step-choice! 'ui/form:choose-or-type form field 1)]
      [(several-of) (%choose! form field (%form-spot form))]
      [(button) (%push! view (%field-name field))]
      [else (commands:run editing:self-insert)])))

(commands:define-command (enter)
  "On a button, presses it; in a field of several lines, starts a line; else goes to the next field."
  (let* ([form (%here 'ui/form:enter)] [view (views:current)] [field (%field-here form view)])
    (case (and field (%field-kind field))
      [(button) (%push! view (%field-name field))]
      [(lines) (editing:newline 1)]
      [else (%move! 'ui/form:enter 1)])))

(define (show! form)
  "Shows FORM in the selected view."
  (let* ([view (layout:selected-view)] [before (views:buffer view)])
    (unless (or (not before) (eq? before (%form-buffer form))) (%form-from-set! form (cons before (views:point view))))
    (layout:switch-to-buffer (%form-buffer form))))

(define (close! form)
  "Kills the buffer of FORM without asking, whose view goes back to what it showed before."
  (let ([b (%form-buffer form)] [from (%form-from form)])
    (when (and from (buffers:live? (car from)) (eq? b (views:buffer (layout:selected-view))))
      (layout:switch-to-buffer (car from))
      (views:set-point! (layout:selected-view) (fxmin (cdr from) (document:length (buffers:document (car from))))))
    (eq-hashtable-delete! %forms b)
    (when (buffers:live? b) (buffers:kill! b))))

(define (%may-kill? b)
  (let ([form (of-buffer b)]) (or (not form) (not (changed? form)) (ask:y-or-n? "Kill the form, and lose what you filled in? "))))

(commands:define-command (cancel)
  "Leaves the form, asking first where that loses what was filled in."
  (let ([form (%here 'ui/form:cancel)])
    (when (or (not (changed? form)) (ask:y-or-n? "Leave the form, and lose what you filled in? "))
      (close! form))))

(commands:define-command (quit)
  "Closes what the field has open, such as a list; with nothing open, leaves the form as ui/form:cancel does."
  (let* ([form (%here 'ui/form:quit)] [view (views:current)] [field (%field-here form view)])
    (cond
      [(and field (%run-help form view field %type-close)) (values)]
      ;; Half a key, a prefix argument and the region go first, as they do
      ;; everywhere.
      [(commands:prefix-argument) (commands:run keys:keyboard-quit)]
      [else (commands:run cancel)])))

(define (%to-edge! who edge fallback)
  (let* ([form (%here who)] [view (views:current)] [n (%node-at form (views:point view))])
    (if (and n (%input? n) (not (eq? (document:node-kind n) %lines-kind))) (views:set-point! view (edge n)) (commands:run fallback))))

(commands:define-command (beginning-of-field) "Goes to the start of the field, or of the line in a field of several."
  (%to-edge! 'ui/form:beginning-of-field (lambda (n) (fx+ (document:node-start n) 1)) editing:move-beginning-of-line))
(commands:define-command (end-of-field) "Goes to the end of the field, or of the line in a field of several."
  (%to-edge! 'ui/form:end-of-field (lambda (n) (fx- (document:node-end n) 1)) editing:move-end-of-line))

;;; Clicks

(commands:define-command (press [event (keys:command-event)])
  "Chooses the choice or presses the button clicked in the form."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [form (in view)] [node (views:posn-node posn)] [field (and form node (%field-named form (%name node)))])
    (when field
      (layout:select! view)
      (if (eq? 'button (%field-kind field))
          (%push! view (%field-name field))
          (let ([i (string->number (views:posn-part posn))])
            (views:with-view view (%choose! form field i))
            ;; Entering the field puts the keys at its first choice.
            (%form-place-set! form (%field-name field))
            (%form-spot-set! form i))))))

(define (%posn-field posn)
  "Returns the form and the field of text at POSN, or two #f."
  (let* ([form (in (views:posn-view posn))] [p (views:posn-point posn)] [node (and form p (%node-at form p))])
    (if (and node (%input? node)) (values form (%field-named form (%name node))) (values #f #f))))

(define (%plain-text? field) (or (not field) (not (eq? 'input (%field-kind field))) (eq? %plain (%field-what field))))

;; Entering or leaving a field that shows a list or a month moves what is
;; under the pointer, so there the release acts and not the press.
(commands:define-command (press-text [event (keys:command-event)])
  "Starts selecting text from the press, in the field point is in or one with nothing to open."
  (let*-values ([(posn) (keys:event-start event)] [(form field) (%posn-field posn)])
    (when field
      ;; The mouse commands do nothing in a popup that is not selected.
      (layout:select! (views:posn-view posn))
      (let ([now (and (%form-place form) (%field-named form (%form-place form)))])
        (when (or (eq? field now) (and (%plain-text? field) (%plain-text? now)))
          (commands:run editing:mouse-drag-region event))))))

(commands:define-command (click-text [event (keys:command-event)])
  "Goes to the field clicked; a click beside the fields closes what the field has open."
  (let*-values ([(posn) (keys:event-start event)] [(view) (views:posn-view posn)] [(form field) (%posn-field posn)])
    (cond
      [field
       (layout:select! view)
       (commands:run editing:mouse-set-point event)
       (when (eq? (%field-name field) (%form-place form)) (%run-help form view field %type-entered))]
      [(in view)
       => (lambda (form)
            (layout:select! view)
            (let ([field (%field-here form view)]) (when field (%run-help form view field %type-close))))])))

;;; In the showcase

(tables:define-table %sample-keymap)
(hooks:define-hook %sample-hook "Called in the showcase's form when its mode is set.")
(modes:define-major-mode %sample-mode (parent mode) (lighter "Form") (keymap %sample-keymap) (hook %sample-hook) (plugin-only #t))

(define (%sample-rows form)
  (list
    (title "A form")
    (row "Kind" (one-of 'kind '((text . "Text") (number . "Number"))) (note "The rows under this one follow it, and what was typed in them is kept."))
    (if (eq? 'text (value form 'kind))
        (row "Name" (text 'name "14rem" "Ada") (if (given form 'name) (aside (string-append "Hello, " (given form 'name))) (missing 'name "A name is needed")))
        (row "Count" (number 'count "4rem")
          (if (given form 'count) (if (string->number (given form 'count)) (note "") (mistake 'count "A count is a number, such as 12")) (missing 'count "How many?"))))
    (row "Colours" (several-of 'colours '((red . "Red") (green . "Green") (blue . "Blue"))))
    (row "Notes" (lines 'notes "As many lines as you like"))
    (row "" (button %check-sample "Check" "C-c C-c" #t) (button cancel "Close" "C-c C-k"))))

(commands:define-command (%check-sample) "Says what the showcase's form lacks." (check! (%here 'ui/form:%check-sample)))
(define %self (current-owner))

(commands:define-command (%show-sample)
  "Shows a form with every kind of field."
  (layout:switch-to-buffer
    (or (buffers:find "*Showcase form*")
        (buffer (call-as-owner %self (lambda () (make "*Showcase form*" %sample-mode '((kind . text) (colours green) (count . "2")) %sample-rows)))))))

(keys:bind! %sample-keymap "C-c C-c" %check-sample)
(keys:bind! %sample-keymap "C-c C-k" cancel)
(tables:set! ui:showcase-pages %show-sample "Forms: (ui form)")

(hooks:add! commands:after-command %after-command)
(hooks:add! buffers:kill-queries %may-kill?)
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "TAB" next-field) (cons "S-TAB" previous-field) (cons "RET" enter) (cons "SPC" choose-or-type)
        (cons "<down-mouse-1>" press-text) (cons "<mouse-1>" click-text)))
(for-each (lambda (remap) (keys:remap! keymap (car remap) (cdr remap)))
  (list (cons editing:next-line down) (cons editing:previous-line up) (cons editing:forward-char right) (cons editing:backward-char left) (cons keys:keyboard-quit quit)
        (cons editing:move-beginning-of-line beginning-of-field) (cons editing:move-end-of-line end-of-field)))
(for-each (lambda (key) (keys:bind! press-keymap key press)) '("<mouse-1>" "<double-mouse-1>"))
(for-each (lambda (key) (keys:bind! press-keymap key keys:ignore))
  '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>"))
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list next-field previous-field right left down up choose-or-type enter cancel quit beginning-of-field end-of-field))
(for-each (lambda (command) (tables:set! commands:command-modes command '())) (list press press-text click-text))
(tables:set! web:stylesheets 'ui/form "form.css")
