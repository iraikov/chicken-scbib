;;
;; A bibliography style of your own.
;;
;; Defines an alphabetic style, after BibTeX's alpha style: entries
;; are labelled with the authors' initials and the year, as [WM92] or
;; [Knu84], cited by their labels and sorted by author.  The entries
;; themselves are written as in the numeric style, except for misc
;; entries, which are described anew with the bibspec combinators.
;;
;;   csi -s custom-style.scm
;;

(import scheme (chicken base) (chicken format) (chicken string)
        (srfi 1) (srfi 13)
        multidoc
        scbib scbib.bibtex scbib.style scbib.processor)


;; ---------------------------------------------------------------------
;; Labels
;; ---------------------------------------------------------------------

;; [alpha-label info] is the label of an entry: the first three letters
;; of the family name of a single author, or the initials of up to
;; three authors' family names, followed by the last two digits of the
;; year and the suffix that tells apart works with the same label.
(define (alpha-label info)
  (let* ((e (cite-info-entry info))
         (names (remove name-others?
                        (let ((as (entry-names #f e 'author)))
                          (if (null? as) (entry-names #f e 'editor) as))))
         (families (map (lambda (n) (tex->text (name-family n))) names))
         (letters (cond ((null? families) (string-take (cite-info-key info) 3))
                        ((null? (cdr families))
                         (let ((f (car families))) (substring f 0 (min 3 (string-length f)))))
                        (else
                         (string-append (list->string (map (lambda (f) (string-ref f 0))
                                                           (take families (min 3 (length families)))))
                                        (if (> (length families) 3) "+" "")))))
         (year (or (cite-info-year info) ""))
         (digits (string-filter char-numeric? year))
         (suffix (string-filter char-alphabetic? year)))
    (string-append letters
                   (if (>= (string-length digits) 2)
                       (substring digits (- (string-length digits) 2) (string-length digits))
                       digits)
                   suffix)))


;; ---------------------------------------------------------------------
;; Citations
;; ---------------------------------------------------------------------

;; A citation procedure receives (citation . info) pairs, where info is
;; #f for a key that is not in the database, the citation mode, and
;; whether to link to the bibliography.  It returns multidoc inlines.
;; This one writes [see WM92, p. 3; Knu84], with the authors before
;; the brackets in author-in-text mode.
(define (alpha-citation items mode link?)
  (define (label item)
    (let ((info (cdr item)))
      (cond ((not info) (list (Str (string-append (citation-key (car item)) "?"))))
            (link? (list (Ref 'bibliography (cite-info-anchor info)
                              (list (Str (alpha-label info))))))
            (else (list (Str (alpha-label info)))))))
  (define (one item)
    (let* ((c (car item))
           (prefix (citation-prefix c))
           (locator (citation-locator c)))
      (append (if (null? prefix) '() (append prefix (list (Space))))
              (label item)
              (if locator (list (Str (string-append ", " locator))) '()))))
  (let ((cited (fold-right (lambda (item acc)
                             (if (null? acc) (one item) (append (one item) (list (Str ";") (Space)) acc)))
                           '() items)))
    (append (if (and (eq? mode 'author-in-text) (cdar items) (cite-info-authors (cdar items)))
                (append (text->inlines (cite-info-authors (cdar items))) (list (Space)))
                '())
            (list (Str "["))
            cited
            (list (Str "]")))))


;; ---------------------------------------------------------------------
;; Entries
;; ---------------------------------------------------------------------

;; Misc entries: authors, title in italics, how it was published and
;; the year, then the url as a link:
;;
;;   John MacFarlane: Pandoc: A Universal Document Converter.
;;   Software, 2024. https://pandoc.org/
(define misc-spec
  (BibSeq (list (BibEnd (BibJoin ": " (list (BibNames 'author 'first-last)
                                           (BibEmph (BibField 'title))))
                        ".")
                (BibWrap " " (BibEnd (BibJoin ", " (list (BibField 'howpublished)
                                                         (BibField 'year)))
                                     ".")
                         "")
                (BibCond (lambda (e) (entry-value e 'url))
                         (BibCons (BibLit " ") (BibUrl))
                         (BibNil)))))

(define (alpha-entry-spec type)
  (if (eq? type 'misc) misc-spec (numeric-entry-spec type)))


;; ---------------------------------------------------------------------
;; The style
;; ---------------------------------------------------------------------

;; labels: author-year makes the processor compute year suffixes for
;; works with the same authors and year; order: author sorts the
;; bibliography by author.
(define alpha-style
  (register-bib-style!
   (make-bib-style name: 'alpha
                   labels: 'author-year
                   order: 'author
                   entry-spec: alpha-entry-spec
                   bib-label: (lambda (info) (list (Str (string-append "[" (alpha-label info) "]"))))
                   citation: alpha-citation)))

(define db (make-scbib-db (read-bibtex-file "refs.bib")))

;; A registered style is chosen by name with the citation-style option.
(convert (with-input-from-file "paper.sxml" read)
         to: 'plain width: 72
         options: `((citations . scbib) (scbib-db . ,db) (citation-style . alpha)
                    (standalone . #f)))

(printf "~%styles: ~s~%" (registered-bib-styles))
