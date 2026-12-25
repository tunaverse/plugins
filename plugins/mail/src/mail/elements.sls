(library (mail elements)
  (export &too-much too-much-condition? too-much longest-html read-page
          html? contents attribute whole dropped-names
          white? dropped? joiner? trimmed shared)
  (import (chezscheme) (html read) (html tree))

  (define-condition-type &too-much &error make-too-much too-much-condition?)

  (define (too-much who reason)
    (raise (condition (make-too-much) (make-who-condition who) (make-message-condition reason))))

  (define longest-html 500000)

  (define (read-page who html)
    (when (fx> (string-length html) longest-html) (too-much who "too large"))
    (guard (c [(html-nesting-limit-condition? c) (too-much who "nested too deeply")]
              [(html-element-limit-condition? c) (too-much who "in too many pieces")])
      (read-html html)))

  (define dropped-names
    '("head" "title" "base" "link" "meta" "style" "script" "template" "iframe" "object" "embed" "svg" "math" "audio" "video"
      "canvas" "map" "input" "select" "textarea" "datalist" "progress" "meter" "dialog" "rp" "colgroup" "frameset"))

  (define (html? node) (and (html-element? node) (eq? (html-element-namespace node) 'html)))

  (define (contents element)
    (let ([children (html-element-children element)])
      (if (and (pair? children) (html-template-contents? (car children))) '() children)))

  (define (attribute element name)
    (let ([a (find (lambda (a) (and (not (html-attribute-namespace a)) (string=? (html-attribute-name a) name)))
                   (html-element-attributes element))])
      (and a (html-attribute-value a))))

  (define (whole s)
    (and s
         (let loop ([i 0] [n 0])
           (if (and (fx< i (string-length s)) (fx< i 5) (char<=? #\0 (string-ref s i) #\9))
               (loop (fx+ i 1) (fx+ (fx* n 10) (fx- (char->integer (string-ref s i)) 48)))
               (and (fx> i 0) (not (and (fx< i (string-length s)) (char=? (string-ref s i) #\%))) n)))))

  (define (white? c) (memv c '(#\space #\tab #\newline #\return #\page)))

  (define (dropped? c)
    (or (memv c '(#\xad #\x34f #\x61c #\x180e #\x200b #\x200e #\x200f #\xfeff #\xfffc))
        (char<=? #\x202a c #\x202e)
        (char<=? #\x2060 c #\x206f)
        (char<=? #\xe0000 c #\xe007f)
        (eq? (char-general-category c) 'Cc)))

  ;; A joiner shapes the letters and emoji it stands between, so it goes
  ;; only where nothing stands before it.
  (define (joiner? c) (memv c '(#\x200c #\x200d)))

  (define (trimmed s)
    (let* ([n (string-length s)]
           [start (let loop ([i 0]) (if (and (fx< i n) (char<=? (string-ref s i) #\space)) (loop (fx+ i 1)) i))]
           [end (let loop ([i n]) (if (and (fx> i start) (char<=? (string-ref s (fx- i 1)) #\space)) (loop (fx- i 1)) i))])
      (substring s start end)))

  ;; A document copies an attribute's string for each node unless it is
  ;; immutable, and one long address can be the link of 20,000 nodes.
  (define (shared v) (if (string? v) (string->immutable-string v) v)))
