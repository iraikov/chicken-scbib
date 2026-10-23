;;
;; scbib.style - bibliography styles producing multidoc inlines
;;
;; A style says how to write a bibliography entry, the label that
;; precedes it in the bibliography, and a citation.  Entries are
;; described with small combinators (the bibspec type): fields, names,
;; literal text, emphasis, and joins that leave out empty parts.  The
;; result is a list of multidoc inlines, so one style serves every
;; multidoc writer, and escaping is left to the writer.  Field values
;; are BibTeX text; their TeX markup is converted to plain text.
;;
;; Two styles are built in: numeric ("[1]", entries in order of first
;; citation) and author-year ("Wu and Manber (1992)", entries sorted by
;; author).
;;
;; Copyright (c) 2009-2026 Ivan Raikov
;;
;;  Redistribution and use in source and binary forms, with or without
;;  modification, are permitted provided that the following conditions
;;  are met:
;;
;;  - Redistributions of source code must retain the above copyright
;;  notice, this list of conditions and the following disclaimer.
;;
;;  - Redistributions in binary form must reproduce the above
;;  copyright notice, this list of conditions and the following
;;  disclaimer in the documentation and/or other materials provided
;;  with the distribution.
;;
;;  - Neither name of the copyright holders nor the names of its
;;  contributors may be used to endorse or promote products derived
;;  from this software without specific prior written permission.
;;
;;  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND THE
;;  CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES,
;;  INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
;;  MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;;  DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR THE
;;  CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;  SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
;;  LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF
;;  USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED
;;  AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
;;  LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
;;  ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;;  POSSIBILITY OF SUCH DAMAGE.

(module scbib.style

  (
   ;; entry descriptions
   bibspec bibspec? BibNil BibLit BibField BibNames BibYear BibKey
   BibEmph BibHilite BibUrl BibCons BibSeq BibJoin BibWrap BibEnd
   BibCond BibCustom
   bibspec->inlines text->inlines

   ;; citation information
   make-cite-info cite-info? cite-info-key cite-info-entry
   cite-info-number cite-info-year cite-info-authors cite-info-anchor

   ;; names
   format-names short-authors entry-sort-key

   ;; styles
   bib-style? bib-style-name bib-style-labels bib-style-order
   format-entry format-bib-label format-citation
   make-bib-style register-bib-style! lookup-bib-style registered-bib-styles
   numeric-entry-spec author-year-entry-spec
   numeric-citation author-year-citation
   numeric-style author-year-style
   )

  (import scheme (chicken base) (chicken string) (chicken sort)
          (srfi 1) (srfi 13) (srfi 69)
          datatype matchable yasos
          multidoc.ir
          scbib scbib.bibtex)

  (include "box.scm")
  (include "stack.scm")


;; ---------------------------------------------------------------------
;; Citation information
;; ---------------------------------------------------------------------

;; What a citation processor knows about a cited entry: its key and
;; entry, its number in the bibliography, its year with a suffix that
;; tells apart works of the same authors and year ("1992a"), the short
;; form of its authors ("Wu and Manber"), and the anchor of its place
;; in the bibliography.
(define-record-type cite-info
  (make-cite-info key entry number year authors anchor)
  cite-info?
  (key     cite-info-key)
  (entry   cite-info-entry)
  (number  cite-info-number)
  (year    cite-info-year)
  (authors cite-info-authors)
  (anchor  cite-info-anchor))


;; ---------------------------------------------------------------------
;; Text
;; ---------------------------------------------------------------------

;; [text->inlines s] is s as Str and Space inlines, keeping leading and
;; trailing spaces.
(define (text->inlines s)
  (string->inlines s))

(define (last-char xs)
  (let loop ((xs (reverse xs)))
    (if (null? xs)
        #f
        (cases inline (car xs)
          (Str (s) (and (> (string-length s) 0) (string-ref s (- (string-length s) 1))))
          (Emph (ys) (last-char ys))
          (Strong (ys) (last-char ys))
          (Span (a ys) (last-char ys))
          (Link (a ys target kind) (last-char ys))
          (else #f)))))

;; [first-char xs] is the first character of the text of xs, or #f.
(define (first-char xs)
  (and (pair? xs)
       (cases inline (car xs)
         (Str (s) (and (> (string-length s) 0) (string-ref s 0)))
         (Emph (ys) (first-char ys))
         (Strong (ys) (first-char ys))
         (Span (a ys) (first-char ys))
         (else #f))))

(define (ends-with-punctuation? xs)
  (and (memv (last-char xs) '(#\. #\? #\!)) #t))

;; [add-text xs s] appends the text s to xs, leaving out a leading
;; period when xs already ends with a sentence mark.
(define (add-text xs s)
  (let ((s (if (and (string-prefix? "." s) (ends-with-punctuation? xs))
               (substring s 1 (string-length s))
               s)))
    (append xs (text->inlines s))))

;; Page ranges written with one hyphen get an en dash, as with two.
(define (pages-text s)
  (let loop ((cs (string->list s)) (acc (make-stack)))
    (match cs
      (() (list->string (reverse (stack->list acc))))
      ((#\- . rest)
       (loop (drop-while (lambda (c) (char=? c #\-)) rest)
             (stack-push! acc (integer->char 8211))))
      ((c . rest) (loop rest (stack-push! acc c))))))

(define (field-text e name)
  (let ((v (entry-value e name)))
    (and (string? v)
         (let ((s (string-trim-both (tex->text v))))
           (and (not (string-null? s))
                (if (eq? name 'pages) (pages-text s) s))))))


;; ---------------------------------------------------------------------
;; Names
;; ---------------------------------------------------------------------

(define (clean s) (tex->text s))

;; [initials given] abbreviates given names: "Gerald M." becomes
;; "G. M." and "Jean-Paul" becomes "J.-P.".
(define (initials given)
  (string-intersperse
   (map (lambda (word)
          (string-intersperse
           (map (lambda (part)
                  (if (string-null? part) "" (string (string-ref part 0) #\.)))
                (string-split word "-" #t))
           "-"))
        (string-tokenize (clean given)))
   " "))

(define (family-part n)
  (clean (string-intersperse (remove string-null? (list (name-particle n) (name-family n))) " ")))

(define (format-name n form)
  (let ((given (clean (name-given n)))
        (family (family-part n))
        (suffix (clean (name-suffix n)))
        (join (lambda parts (string-intersperse (remove string-null? parts) " "))))
    (case form
      ((last-first)
       (string-append family (if (string-null? given) "" (string-append ", " given))
                      (if (string-null? suffix) "" (string-append ", " suffix))))
      ((initials) (join (initials given) family suffix))
      ((last-initials)
       (string-append family (if (string-null? given) "" (string-append ", " (initials given)))
                      (if (string-null? suffix) "" (string-append ", " suffix))))
      ((family) family)
      (else (join given family suffix)))))

;; [format-names names form] writes a list of names: "A", "A and B" or
;; "A, B, and C", with "et al." for others.  form is first-last,
;; last-first, initials ("S. Wu"), last-initials ("Wu, S."), family,
;; or short, the form used in citations: "Wu", "Wu and Manber", or "Wu
;; et al." for three or more authors.
(define (format-names names form)
  (let* ((others (any name-others? names))
         (names (remove name-others? names)))
    (if (eq? form 'short)
        (let ((fams (map family-part names)))
          (cond ((null? fams) "")
                ((or (> (length fams) 2) others) (string-append (car fams) " et al."))
                ((= (length fams) 2) (string-append (car fams) " and " (cadr fams)))
                (else (car fams))))
        (let ((ss (map (lambda (n) (format-name n form)) names)))
          (cond ((null? ss) "")
                (others (string-append (string-intersperse ss ", ") " et al."))
                ((= (length ss) 1) (car ss))
                ((= (length ss) 2) (string-append (car ss) " and " (cadr ss)))
                (else (string-append (string-intersperse (drop-right ss 1) ", ")
                                     ", and " (last ss))))))))

;; [short-authors e db] is the short form of the authors of entry e, or
;; of its editors when it has no authors, or #f.
(define (short-authors e db)
  (let ((names (let ((as (entry-names db e 'author)))
                 (if (null? as) (entry-names db e 'editor) as))))
    (and (pair? names) (format-names names 'short))))

;; [entry-sort-key e db] orders entries by author (or editor, or
;; title), year and title.
(define (entry-sort-key e db)
  (let ((names (let ((as (entry-names db e 'author)))
                 (if (null? as) (entry-names db e 'editor) as))))
    (string-downcase
     (string-append (if (null? names)
                        (or (field-text e 'title) "")
                        (string-intersperse (map (lambda (n) (format-name n 'last-first)) names) "; "))
                    "|" (or (field-text e 'year) "") "|" (or (field-text e 'title) "")))))


;; ---------------------------------------------------------------------
;; Entry descriptions
;; ---------------------------------------------------------------------

(define (bibspecs? x) (and (list? x) (every bibspec? x)))

;; A description of the text written for an entry.  Each form gives a
;; list of inlines, possibly empty:
;;
;;   BibNil                    nothing
;;   BibLit text               the text
;;   BibField name             the value of a field, as plain text
;;   BibNames role form        the names in a role (author, editor or
;;                             translator), written as by format-names
;;   BibYear                   the year, with its suffix (1992a)
;;   BibKey                    the entry's key
;;   BibEmph s, BibHilite s    s emphasized or in bold
;;   BibUrl                    the url (or web) field, as a link
;;   BibCons a b, BibSeq list  a followed by b; the list concatenated
;;   BibJoin sep list          the non-empty parts separated by sep
;;   BibWrap before s after    s between two texts, if s is not empty
;;   BibEnd s punct            s ended with punct, unless it already
;;                             ends with a sentence mark
;;   BibCond test then else    then if (test entry) holds, else else
;;   BibCustom proc            (proc entry info db), a list of inlines
(define-datatype bibspec bibspec?
  (BibNil)
  (BibLit (text string?))
  (BibField (name symbol?))
  (BibNames (role symbol?) (form symbol?))
  (BibYear)
  (BibKey)
  (BibEmph (s bibspec?))
  (BibHilite (s bibspec?))
  (BibUrl)
  (BibCons (a bibspec?) (b bibspec?))
  (BibSeq (items bibspecs?))
  (BibJoin (sep string?) (items bibspecs?))
  (BibWrap (before string?) (s bibspec?) (after string?))
  (BibEnd (s bibspec?) (punct string?))
  (BibCond (test procedure?) (then bibspec?) (else bibspec?))
  (BibCustom (proc procedure?)))

;; [bibspec->inlines spec e info db] is the text of entry e described
;; by spec.  info is the entry's cite-info, or #f; db is the database
;; the entry comes from, or #f.
(define (bibspec->inlines spec e info db)
  (let recur ((spec spec))
    (cases bibspec spec
      (BibNil () '())
      (BibLit (text) (text->inlines text))
      (BibField (name) (let ((s (field-text e name))) (if s (text->inlines s) '())))
      (BibNames (role form)
        (let ((s (format-names (entry-names db e role) form)))
          (if (string-null? s) '() (text->inlines s))))
      (BibYear ()
        (let ((y (or (and info (cite-info-year info)) (field-text e 'year))))
          (if y (text->inlines y) '())))
      (BibKey () (if (entry-key e) (list (Str (entry-key e))) '()))
      (BibEmph (s) (let ((xs (recur s))) (if (null? xs) '() (list (Emph xs)))))
      (BibHilite (s) (let ((xs (recur s))) (if (null? xs) '() (list (Strong xs)))))
      (BibUrl ()
        (let ((u (or (entry-value e 'url) (entry-value e 'web))))
          (if (string? u)
              (list (Link null-attr (list (Str u)) u 'external))
              '())))
      (BibCons (a b) (append (recur a) (recur b)))
      (BibSeq (items) (append-map recur items))
      (BibJoin (sep items)
        (fold (lambda (xs acc) (if (null? acc) xs (append (add-text acc sep) xs)))
              '()
              (remove null? (map recur items))))
      (BibWrap (before s after)
        (let ((xs (recur s)))
          (if (null? xs) '() (append (text->inlines before) xs (text->inlines after)))))
      (BibEnd (s punct)
        (let ((xs (recur s)))
          (if (null? xs) '() (add-text xs punct))))
      (BibCond (test then else) (recur (if (test e) then else)))
      (BibCustom (proc) (proc e info db)))))


;; ---------------------------------------------------------------------
;; Entry descriptions of the built-in styles
;; ---------------------------------------------------------------------

(define (has? field) (lambda (e) (pair? (entry-values e field))))
(define (seq . xs) (BibSeq xs))
(define (join-spec sep . xs) (BibJoin sep xs))
(define (sentence . xs) (BibEnd (BibJoin ". " xs) "."))
(define (lit s) (BibLit s))
(define (field f) (BibField f))

;; ", editor" or ", editors" after the editors of an entry.
(define editor-word
  (BibCustom (lambda (e info db)
               (text->inlines (if (> (length (entry-names db e 'editor)) 1) ", editors" ", editor")))))

(define (names-or-editors form)
  (BibCond (has? 'author) (BibNames 'author form)
           (BibCond (has? 'editor) (seq (BibNames 'editor form) editor-word) (BibNil))))

;; "Second edition" for an entry with the edition field "Second".
(define edition (BibWrap "" (field 'edition) " edition"))

(define volume-number-pages
  (BibCond (has? 'volume)
           (seq (field 'volume) (BibWrap "(" (field 'number) ")") (BibWrap ":" (field 'pages) ""))
           (BibWrap "pages " (field 'pages) "")))

(define in-collection
  (seq (lit "In ")
       (BibCond (has? 'editor) (seq (BibNames 'editor 'initials) editor-word (lit ", ")) (BibNil))
       (BibEmph (field 'booktitle))))

(define (thesis-kind e)
  (case (entry-type e) ((mastersthesis) "Master's thesis") (else "PhD thesis")))

(define thesis
  (BibCustom (lambda (e info db) (text->inlines (thesis-kind e)))))

(define report
  (seq (BibCustom (lambda (e info db)
                    (text->inlines (or (field-text e 'type) "Technical Report"))))
       (BibWrap " " (field 'number) "")))

;; [numeric-entry-spec type] describes entries of a type in the numeric
;; style, as in BibTeX's plain style with initials:
;;
;;   S. Wu and U. Manber. Fast text searching allowing errors.
;;   Communications of the ACM, 35(10):83-91, 1992.
(define (numeric-entry-spec type)
  (let ((names (names-or-editors 'initials)))
    (case type
      ((article)
       (sentence names (field 'title)
                 (join-spec ", " (BibEmph (field 'journal)) volume-number-pages (field 'year))
                 (field 'note) (BibUrl)))
      ((book booklet proceedings)
       (sentence names (BibEmph (field 'title)) edition
                 (join-spec ", " (field 'publisher) (field 'address) (field 'year))
                 (field 'note) (BibUrl)))
      ((inproceedings incollection conference inbook)
       (sentence names (field 'title)
                 (join-spec ", " in-collection (BibWrap "pages " (field 'pages) "")
                       (field 'publisher) (field 'address) (field 'year))
                 (field 'note) (BibUrl)))
      ((techreport report)
       (sentence names (field 'title)
                 (join-spec ", " report (field 'institution) (field 'address) (field 'year))
                 (field 'note) (BibUrl)))
      ((phdthesis mastersthesis thesis)
       (sentence names (field 'title)
                 (join-spec ", " thesis (field 'school) (field 'address) (field 'year))
                 (field 'note) (BibUrl)))
      (else
       (sentence names (field 'title)
                 (join-spec ", " (field 'howpublished) (field 'publisher) (field 'year))
                 (field 'note) (BibUrl))))))

;; [author-year-entry-spec type] describes entries of a type in the
;; author-year style:
;;
;;   Wu, S. and Manber, U. (1992). Fast text searching allowing
;;   errors. Communications of the ACM, 35(10):83-91.
(define (author-year-entry-spec type)
  (let ((head (seq (BibCond (lambda (e) (or ((has? 'author) e) ((has? 'editor) e)))
                            (names-or-editors 'last-initials)
                            (lit "Anonymous"))
                   (lit " (") (BibYear) (lit ")"))))
    (case type
      ((article)
       (sentence head (field 'title)
                 (join-spec ", " (BibEmph (field 'journal)) volume-number-pages)
                 (field 'note) (BibUrl)))
      ((book booklet proceedings)
       (sentence head (BibEmph (field 'title)) edition
                 (join-spec ": " (field 'address) (field 'publisher))
                 (field 'note) (BibUrl)))
      ((inproceedings incollection conference inbook)
       (sentence head (field 'title)
                 (join-spec ", " in-collection (BibWrap "pages " (field 'pages) ""))
                 (join-spec ": " (field 'address) (field 'publisher))
                 (field 'note) (BibUrl)))
      ((techreport report)
       (sentence head (field 'title)
                 (join-spec ", " report (field 'institution))
                 (field 'note) (BibUrl)))
      ((phdthesis mastersthesis thesis)
       (sentence head (field 'title) (join-spec ", " thesis (field 'school))
                 (field 'note) (BibUrl)))
      (else
       (sentence head (field 'title) (join-spec ", " (field 'howpublished) (field 'publisher))
                 (field 'note) (BibUrl))))))


;; ---------------------------------------------------------------------
;; Citations
;; ---------------------------------------------------------------------

;; A citation is formatted from a list of (citation . info) pairs,
;; where info is the cite-info of the cited entry, or #f when the key
;; is not in the database.  When link? is true, the number or year is
;; a reference to the entry in the bibliography.

(define (linked info xs link?)
  (if (and link? info)
      (list (Ref 'bibliography (cite-info-anchor info) xs))
      xs))

(define (missing c) (text->inlines (string-append (citation-key c) "?")))

;; The prefix, before the label, and the locator and suffix after it.
(define (around c xs)
  (let* ((prefix (citation-prefix c))
         (suffix (citation-suffix c))
         (locator (citation-locator c)))
    (append (if (null? prefix) '() (append prefix (list (Space))))
            xs
            (if (and locator (not (string-null? locator))) (text->inlines (string-append ", " locator)) '())
            (cond ((null? suffix) '())
                  ((memv (first-char suffix) '(#\, #\; #\.)) suffix)
                  (else (cons (Space) suffix))))))

(define (plain-citation? c)
  (and (null? (citation-prefix c)) (null? (citation-suffix c))
       (not (and (citation-locator c) (not (string-null? (citation-locator c)))))))

(define (join-inlines sep xss)
  (if (null? xss)
      '()
      (fold (lambda (xs acc) (append acc (text->inlines sep) xs)) (car xss) (cdr xss))))

;; [number-runs items] groups items with consecutive numbers.
(define (number-runs items)
  (let loop ((items items) (acc (make-stack)))
    (if (null? items)
        (reverse (stack->list acc))
        (let run ((rest (cdr items)) (current (list (car items))))
          (if (and (pair? rest)
                   (= (cite-info-number (cdar rest)) (+ 1 (cite-info-number (cdar current)))))
              (run (cdr rest) (cons (car rest) current))
              (loop rest (stack-push! acc (reverse current))))))))

;; [numeric-citation items mode link?] writes "[1]", "[1, 2]",
;; "[1-3]" or "[see 1, p. 3]"; in author-in-text mode, "Wu and Manber
;; [1]".
(define (numeric-citation items mode link?)
  (let ((number (lambda (item)
                  (let ((info (cdr item)))
                    (if info
                        (linked info (list (Str (number->string (cite-info-number info)))) link?)
                        (missing (car item)))))))
    (define (bracket xs) (append (list (Str "[")) xs (list (Str "]"))))
    (if (eq? mode 'author-in-text)
        (join-inlines "; "
                      (map (lambda (item)
                             (let ((info (cdr item)))
                               (append (if (and info (cite-info-authors info))
                                           (append (text->inlines (cite-info-authors info)) (list (Space)))
                                           '())
                                       (bracket (around (car item) (number item))))))
                           items))
        (let ((known (filter cdr items)))
          (bracket
           (if (and (= (length known) (length items)) (every (lambda (i) (plain-citation? (car i))) items))
               (join-inlines ", "
                             (map (lambda (run)
                                    (if (>= (length run) 3)
                                        (append (number (car run))
                                                (list (Str (string (integer->char 8211))))
                                                (number (last run)))
                                        (join-inlines ", " (map number run))))
                                  (number-runs (sort items (lambda (a b) (< (cite-info-number (cdr a))
                                                                            (cite-info-number (cdr b))))))))
               (join-inlines ", " (map (lambda (item) (around (car item) (number item))) items))))))))

;; [author-year-citation items mode link?] writes "(Wu and Manber,
;; 1992)", "(see Wu and Manber, 1992, p. 3; Weinberg, 1986)"; in
;; author-in-text mode "Wu and Manber (1992)", and in suppress-author
;; mode "(1992)".
(define (author-year-citation items mode link?)
  (let ((year (lambda (item)
                (let ((info (cdr item)))
                  (if info
                      (linked info (text->inlines (or (cite-info-year info) "n.d.")) link?)
                      (missing (car item))))))
        (authors (lambda (item)
                   (let ((info (cdr item)))
                     (if (and info (cite-info-authors info))
                         (text->inlines (cite-info-authors info))
                         '())))))
    (define (paren xs) (append (list (Str "(")) xs (list (Str ")"))))
    (case mode
      ((author-in-text)
       (join-inlines "; "
                     (map (lambda (item)
                            (let ((as (authors item)))
                              (append as (if (null? as) '() (list (Space)))
                                      (paren (around (car item) (year item))))))
                          items)))
      ((suppress-author)
       (paren (join-inlines "; " (map (lambda (item) (around (car item) (year item))) items))))
      (else
       (paren (join-inlines "; "
                            (map (lambda (item)
                                   (let ((as (authors item)))
                                     (around (car item)
                                             (if (null? as) (year item) (append as (text->inlines ", ") (year item))))))
                                 items)))))))


;; ---------------------------------------------------------------------
;; Styles
;; ---------------------------------------------------------------------

(define-predicate bib-style?)
(define-operation (bib-style-name s))

;; [bib-style-labels s] is numeric or author-year: how entries are
;; labelled in citations.
(define-operation (bib-style-labels s))

;; [bib-style-order s] is citation (entries in the order they are
;; first cited) or author (entries sorted by entry-sort-key).
(define-operation (bib-style-order s))

;; [format-entry s e info db] is the text of entry e in the
;; bibliography, a list of inlines.
(define-operation (format-entry s e info db))

;; [format-bib-label s info] is the label written before an entry in
;; the bibliography, such as "[1]", or ().
(define-operation (format-bib-label s info))

;; [format-citation s items mode link?] is the text of a citation; see
;; numeric-citation.
(define-operation (format-citation s items mode link?))

;; [make-bib-style #!key name labels order entry-spec bib-label
;; citation] builds a style.  entry-spec is a procedure from an entry
;; type to a bibspec; bib-label a procedure from a cite-info to
;; inlines; citation a procedure (items mode link?) -> inlines.  The
;; defaults are those of the numeric style.
(define (make-bib-style #!key name (labels 'numeric) (order #f)
                        (entry-spec numeric-entry-spec)
                        (bib-label #f)
                        (citation #f))
  (let ((order (or order (if (eq? labels 'numeric) 'citation 'author)))
        (bib-label (or bib-label
                       (if (eq? labels 'numeric)
                           (lambda (info) (list (Str (string-append "[" (number->string (cite-info-number info)) "]"))))
                           (lambda (info) '()))))
        (citation (or citation (if (eq? labels 'numeric) numeric-citation author-year-citation))))
    (operations ()
      ((bib-style? self) #t)
      ((bib-style-name self) name)
      ((bib-style-labels self) labels)
      ((bib-style-order self) order)
      ((format-entry self e info db) (bibspec->inlines (entry-spec (entry-type e)) e info db))
      ((format-bib-label self info) (bib-label info))
      ((format-citation self items mode link?) (citation items mode link?)))))

(define styles (make-hash-table eq?))

(define (register-bib-style! s)
  (hash-table-set! styles (bib-style-name s) s)
  s)

;; [lookup-bib-style name] is the style registered under name (a
;; symbol or a string), or name itself if it is a style.
(define (lookup-bib-style name)
  (if (bib-style? name)
      name
      (let ((key (if (string? name) (string->symbol name) name)))
        (or (hash-table-ref/default styles key #f)
            (error 'lookup-bib-style "no bibliography style registered under this name" name)))))

(define (registered-bib-styles)
  (sort (hash-table-keys styles) (lambda (a b) (string<? (symbol->string a) (symbol->string b)))))

(define numeric-style
  (register-bib-style! (make-bib-style name: 'numeric)))

(define author-year-style
  (register-bib-style!
   (make-bib-style name: 'author-year labels: 'author-year entry-spec: author-year-entry-spec)))

)
