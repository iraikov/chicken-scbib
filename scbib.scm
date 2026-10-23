;;
;; scbib - a bibliography and cross-reference database
;;
;; A database holds bibliography entries, records of people, journals
;; and publishers, and the cross-reference targets of multidoc
;; documents.  It is an immutable value: adding or removing records
;; returns a new database.  Databases implement the reference database
;; protocol of multidoc.refs, so they can be given to multidoc writers
;; to resolve citations and references between documents.
;;
;; Databases are stored as files of S-expressions, one record per
;; form:
;;
;;   (bib (abbrev "Wu1992") (title "...") (author "Sun Wu" "Udi Manber")
;;        (year "1992") (bibtype "article"))
;;   (person (name "Udi Manber") (web "http://manber.com/"))
;;   (journal (name "Communications of the ACM") (abbrev "Commun. ACM"))
;;   (publisher (name "Dorset House"))
;;   (xref (doc "page") (key "intro") (kind section) ...)
;;
;; Copyright (c) 2004 Satoru Takabayashi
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

(module scbib

  (
   ;; names
   bib-name bib-name? Name Others name-others? name-given name-particle
   name-family name-suffix parse-name parse-names split-names name->string
   name->bibtex name-key

   ;; entries
   make-entry entry? entry-key entry-type entry-fields entry-value
   entry-values entry-with-key entry-with-field entry=?
   entry->sexp sexp->entry

   ;; people, journals and publishers
   make-authority authority? authority-kind authority-fields
   authority-name authority-value authority->sexp sexp->authority

   ;; database records
   db-item db-item? BibItem AuthorityItem XrefItem OtherItem
   sexp->db-item db-item->sexp read-db-items write-db-items

   ;; citation keys
   default-key-style entry-key-candidate assign-keys

   ;; databases
   scbib-db? make-scbib-db load-scbib-db save-scbib-db
   scbib-items scbib-entries scbib-entry scbib-entry-by-title
   scbib-key-style scbib-authorities scbib-authority
   scbib-person scbib-journal scbib-publisher scbib-entries-of
   scbib-add scbib-remove scbib-duplicate-keys
   entry-names

   ;; queries
   scbib-find scbib-select scbib-match
   )

  (import scheme (chicken base) (chicken string) (chicken file)
          (only (chicken file posix) directory?) (chicken port) (chicken sort)
          (srfi 1) (srfi 13) (srfi 69)
          datatype matchable yasos
          (only multidoc.ir xref-target? xref-target-doc xref-target-key)
          (only multidoc.refs reference-db? refdb-lookup-target
                refdb-add-targets refdb-lookup-entry refdb-targets refdb-save
                xref-target->sexp sexp->xref-target))

  (include "box.scm")
  (include "stack.scm")


;; ---------------------------------------------------------------------
;; Names
;; ---------------------------------------------------------------------

;; A personal name, split into parts as BibTeX does.  Parts that are
;; absent are empty strings.  `Others' stands for the "and others" at
;; the end of an author list.
(define-datatype bib-name bib-name?
  (Name (given string?) (particle string?) (family string?) (suffix string?))
  (Others))

(define (name-others? n) (cases bib-name n (Others () #t) (else #f)))
(define (name-given n) (cases bib-name n (Name (g p f s) g) (Others () "")))
(define (name-particle n) (cases bib-name n (Name (g p f s) p) (Others () "")))
(define (name-family n) (cases bib-name n (Name (g p f s) f) (Others () "others")))
(define (name-suffix n) (cases bib-name n (Name (g p f s) s) (Others () "")))

;; [split-top s sep?] splits s at the characters satisfying sep? that
;; are outside braces.  Empty pieces are kept.
(define (split-top s sep?)
  (let ((n (string-length s)))
    (let loop ((i 0) (start 0) (depth 0) (acc (make-stack)))
      (if (>= i n)
          (reverse (stack->list (stack-push! acc (substring s start n))))
          (let ((c (string-ref s i)))
            (cond ((char=? c #\\) (loop (+ i 2) start depth acc))
                  ((char=? c #\{) (loop (+ i 1) start (+ depth 1) acc))
                  ((char=? c #\}) (loop (+ i 1) start (max 0 (- depth 1)) acc))
                  ((and (= depth 0) (sep? c))
                   (loop (+ i 1) (+ i 1) depth (stack-push! acc (substring s start i))))
                  (else (loop (+ i 1) start depth acc))))))))

(define (name-space? c) (or (char-whitespace? c) (char=? c #\~)))

(define (name-words s)
  (remove string-null? (split-top s name-space?)))

;; [strip-braces s] removes the grouping braces of s, keeping escaped
;; braces and other TeX control sequences.
(define (strip-braces s)
  (let loop ((cs (string->list s)) (acc (make-stack)))
    (match cs
      (() (list->string (reverse (stack->list acc))))
      ((#\\ c . rest) (loop rest (stack-push! (stack-push! acc #\\) c)))
      (((or #\{ #\}) . rest) (loop rest acc))
      ((c . rest) (loop rest (stack-push! acc c))))))

;; A word starts with a lowercase letter if its first letter outside
;; braces is lowercase.  Such words make up the particle ("von",
;; "de la").
(define (word-lowercase? w)
  (let ((n (string-length w)))
    (let loop ((i 0) (depth 0))
      (if (>= i n)
          #f
          (let ((c (string-ref w i)))
            (cond ((char=? c #\{) (loop (+ i 1) (+ depth 1)))
                  ((char=? c #\}) (loop (+ i 1) (- depth 1)))
                  ((char=? c #\\) (loop (+ i 2) depth))
                  ((and (= depth 0) (char-alphabetic? c)) (char-lower-case? c))
                  (else (loop (+ i 1) depth))))))))

(define (ascii-letter? c)
  (or (and (char>=? c #\a) (char<=? c #\z))
      (and (char>=? c #\A) (char<=? c #\Z))))

(define (last-index pred lst)
  (let loop ((lst lst) (i 0) (found #f))
    (cond ((null? lst) found)
          ((pred (car lst)) (loop (cdr lst) (+ i 1) i))
          (else (loop (cdr lst) (+ i 1) found)))))

(define (join-words ws)
  (strip-braces (string-intersperse ws " ")))

;; "First von Last".  A name whose words contain no Latin letters at
;; all, as is usual for Chinese, Japanese and Korean names, is taken
;; to be written family name first.
(define (first-von-last ws)
  (let ((n (length ws)))
    (cond ((<= n 1) (Name "" "" (join-words ws) ""))
          ((not (any (lambda (w) (string-any ascii-letter? w)) ws))
           (Name (join-words (cdr ws)) "" (join-words (list (car ws))) ""))
          (else
           (let* ((init (take ws (- n 1)))
                  (i (list-index word-lowercase? init)))
             (if (not i)
                 (Name (join-words init) "" (join-words (drop ws (- n 1))) "")
                 (let ((j (last-index word-lowercase? init)))
                   (Name (join-words (take ws i))
                         (join-words (take (drop ws i) (+ (- j i) 1)))
                         (join-words (drop ws (+ j 1)))
                         ""))))))))

;; "von Last" before the first comma of "von Last, Jr, First".
(define (von-last ws suffix given)
  (let* ((n (length ws))
         (init (if (> n 0) (take ws (- n 1)) '()))
         (j (and (pair? init) (word-lowercase? (car init))
                 (last-index word-lowercase? init))))
    (if j
        (Name given (join-words (take ws (+ j 1))) (join-words (drop ws (+ j 1))) suffix)
        (Name given "" (join-words ws) suffix))))

;; [parse-name s] parses one name written in any of the BibTeX forms
;; "First von Last", "von Last, First" and "von Last, Jr, First".
;; Text in braces is kept together and the braces are removed.
(define (parse-name s)
  (let ((parts (map (lambda (p) (name-words p))
                    (split-top (string-trim-both s) (lambda (c) (char=? c #\,))))))
    (match parts
      ((("others")) (Others))
      ((ws) (first-von-last ws))
      ((vl first) (von-last vl "" (join-words first)))
      ((vl jr first . rest)
       (von-last vl (join-words jr) (join-words (append first (concatenate rest))))))))

;; [split-names s] splits a list of names separated by "and", as in a
;; BibTeX author field, into one string per name.  Words are separated
;; by single spaces in the result.
(define (split-names s)
  (let loop ((ws (name-words s)) (current (make-stack)) (acc (make-stack)))
    (let ((flush (lambda ()
                   (if (stack-empty? current)
                       acc
                       (stack-push! acc (string-intersperse (reverse (stack->list current)) " "))))))
      (cond ((null? ws) (reverse (stack->list (flush))))
            ((string-ci=? (car ws) "and") (loop (cdr ws) (make-stack) (flush)))
            (else (loop (cdr ws) (stack-push! current (car ws)) acc))))))

;; [parse-names s] parses a list of names separated by "and".
(define (parse-names s)
  (map parse-name (split-names s)))

;; [name->string n] is the name in reading order, "Given von Family,
;; Suffix".
(define (name->string n)
  (cases bib-name n
    (Others () "others")
    (Name (given particle family suffix)
      (let ((main (string-intersperse
                   (remove string-null? (list given particle family)) " ")))
        (if (string-null? suffix) main (string-append main ", " suffix))))))

;; [name->bibtex n] is the name in the form "von Last, Jr, First".  A
;; family name of several words is braced.
(define (name->bibtex n)
  (cases bib-name n
    (Others () "others")
    (Name (given particle family suffix)
      (let* ((family (if (string-index family #\space)
                         (string-append "{" family "}")
                         family))
             (last (string-intersperse (remove string-null? (list particle family)) " ")))
        (cond ((not (string-null? suffix)) (string-append last ", " suffix ", " given))
              ((not (string-null? given)) (string-append last ", " given))
              (else last))))))

;; [name-key n] is a string under which names that are written
;; differently but have the same parts compare equal.
(define (name-key n)
  (cases bib-name n
    (Others () "others")
    (Name (given particle family suffix)
      (string-downcase (string-append particle " " family ", " given ", " suffix)))))


;; ---------------------------------------------------------------------
;; Entries
;; ---------------------------------------------------------------------

;; An entry has a citation key (a string, or #f when the key is to be
;; generated), a type such as article or book (a symbol, or #f), and
;; fields: a list of (field-name value ...) lists.
(define-record-type entry
  (%make-entry key type fields)
  entry?
  (key    entry-key)
  (type   entry-type)
  (fields entry-fields))

(define (field? f)
  (and (pair? f) (symbol? (car f)) (list? (cdr f))))

(define (make-entry key type fields)
  (unless (or (not key) (string? key))
    (error 'make-entry "key must be a string or #f" key))
  (unless (or (not type) (symbol? type))
    (error 'make-entry "type must be a symbol or #f" type))
  (unless (and (list? fields) (every field? fields))
    (error 'make-entry "fields must be a list of (name value ...) lists" fields))
  (%make-entry key type fields))

;; [entry-values e field] is the list of values of a field, or ().
(define (entry-values e field)
  (cond ((assq field (entry-fields e)) => cdr)
        (else '())))

;; [entry-value e field] is the first value of a field, or #f.
(define (entry-value e field)
  (let ((vs (entry-values e field)))
    (and (pair? vs) (car vs))))

(define (entry-with-key e key)
  (make-entry key (entry-type e) (entry-fields e)))

;; [entry-with-field e field values] is e with the field set to the
;; given list of values, replacing its old values.
(define (entry-with-field e field values)
  (make-entry (entry-key e) (entry-type e)
              (if (assq field (entry-fields e))
                  (map (lambda (f) (if (eq? (car f) field) (cons field values) f))
                       (entry-fields e))
                  (append (entry-fields e) (list (cons field values))))))

(define (entry=? a b)
  (and (equal? (entry-key a) (entry-key b))
       (eq? (entry-type a) (entry-type b))
       (equal? (entry-fields a) (entry-fields b))))

;; The key is written as the abbrev field and the type as the bibtype
;; field.  When a file is read, a key field is accepted in place of
;; abbrev.
(define (entry->sexp e)
  `(bib ,@(if (entry-key e) `((abbrev ,(entry-key e))) '())
        ,@(entry-fields e)
        ,@(if (entry-type e) `((bibtype ,(symbol->string (entry-type e)))) '())))

(define (sexp->entry x)
  (match x
    (('bib . fields)
     (unless (every field? fields)
       (error 'sexp->entry "malformed bibliography record" x))
     (let ((value (lambda (name)
                    (match (assq name fields)
                      ((_ v . _) (if (symbol? v) (symbol->string v) v))
                      (else #f)))))
       (make-entry (or (value 'abbrev) (value 'key))
                   (let ((t (value 'bibtype))) (and t (string->symbol t)))
                   (remove (lambda (f) (memq (car f) '(abbrev key bibtype))) fields))))
    (else (error 'sexp->entry "not a bibliography record" x))))


;; ---------------------------------------------------------------------
;; People, journals and publishers
;; ---------------------------------------------------------------------

;; An authority record describes a person, journal or publisher named
;; in entries: its kind (person, journal or publisher) and fields as
;; in an entry.  A journal may give abbreviations of its name in
;; abbrev fields.
(define-record-type authority
  (%make-authority kind fields)
  authority?
  (kind   authority-kind)
  (fields authority-fields))

(define authority-kinds '(person journal publisher))

(define (make-authority kind fields)
  (unless (memq kind authority-kinds)
    (error 'make-authority "kind must be person, journal or publisher" kind))
  (unless (and (list? fields) (every field? fields))
    (error 'make-authority "fields must be a list of (name value ...) lists" fields))
  (%make-authority kind fields))

(define (authority-value a field)
  (match (assq field (authority-fields a))
    ((_ v . _) v)
    (else #f)))

(define (authority-name a) (authority-value a 'name))

(define (authority->sexp a)
  (cons (authority-kind a) (authority-fields a)))

(define (sexp->authority x)
  (match x
    (((? symbol? kind) . fields) (make-authority kind fields))
    (else (error 'sexp->authority "not a person, journal or publisher record" x))))

;; [lookup-key kind s] normalizes the name s of a person, journal or
;; publisher for lookup.
(define (lookup-key kind s)
  (if (eq? kind 'person)
      (name-key (parse-name s))
      (string-downcase (string-intersperse (string-tokenize s) " "))))

(define (authority-lookup-keys a)
  (map (lambda (s) (lookup-key (authority-kind a) s))
       (append (cond ((assq 'name (authority-fields a)) => cdr) (else '()))
               (cond ((and (eq? (authority-kind a) 'journal) (assq 'abbrev (authority-fields a)))
                      => cdr)
                     (else '())))))


;; ---------------------------------------------------------------------
;; Database records
;; ---------------------------------------------------------------------

;; A record of a database file.  Forms that scbib does not know are
;; kept as OtherItem, so that saving a database does not lose them.
(define-datatype db-item db-item?
  (BibItem (e entry?))
  (AuthorityItem (a authority?))
  (XrefItem (t xref-target?))
  (OtherItem (x (lambda (x) #t))))

(define (sexp->db-item x)
  (match x
    (('bib . _) (BibItem (sexp->entry x)))
    (((? (lambda (k) (memq k authority-kinds))) . _) (AuthorityItem (sexp->authority x)))
    (('xref . _) (XrefItem (sexp->xref-target x)))
    (else (OtherItem x))))

(define (db-item->sexp item)
  (cases db-item item
    (BibItem (e) (entry->sexp e))
    (AuthorityItem (a) (authority->sexp a))
    (XrefItem (t) (xref-target->sexp t))
    (OtherItem (x) x)))

;; [->db-item x] accepts a db-item, an entry, an authority, an
;; xref-target or an S-expression record.
(define (->db-item x)
  (cond ((db-item? x) x)
        ((entry? x) (BibItem x))
        ((authority? x) (AuthorityItem x))
        ((xref-target? x) (XrefItem x))
        (else (sexp->db-item x))))

;; [read-db-items #!optional port] reads records until the end of the
;; port.
(define (read-db-items #!optional (port (current-input-port)))
  (let loop ((acc (make-stack)))
    (let ((x (read port)))
      (if (eof-object? x)
          (reverse (stack->list acc))
          (loop (stack-push! acc (sexp->db-item x)))))))

;; Bibliography and authority records are written one field per line,
;; cross-reference targets one per line.
(define (write-db-items items #!optional (port (current-output-port)))
  (for-each
   (lambda (item)
     (match (db-item->sexp item)
       (((and head (or 'bib 'person 'journal 'publisher)) . fields)
        (display "(" port)
        (display head port)
        (for-each (lambda (f) (newline port) (display " " port) (write f port)) fields)
        (display ")" port)
        (newline port)
        (newline port))
       (x (write x port) (newline port))))
   items))


;; ---------------------------------------------------------------------
;; Citation keys
;; ---------------------------------------------------------------------

;; [default-key-style family year] is the key "Family:Year".
(define (default-key-style family year)
  (string-append family ":" year))

(define (key-char? c)
  (not (or (char-whitespace? c) (memv c '(#\, #\{ #\} #\# #\% #\" #\~ #\\ #\')))))

;; [entry-names* e role by-title] is the list of names of the person
;; in the given role (author, editor or translator), looking up the
;; original of a translation with by-title.
(define (entry-names* e role by-title)
  (let* ((own (lambda (field) (append-map parse-names (filter string? (entry-values e field)))))
         (original (let ((t (entry-value e 'original-title))) (and t (by-title t)))))
    (case role
      ((author) (if original (entry-names* original 'author (lambda (t) #f)) (own 'author)))
      ((translator)
       (cond ((pair? (entry-values e 'translator)) (own 'translator))
             (original (own 'author))
             (else '())))
      (else (own role)))))

;; [entry-key-candidate e key-style #!optional by-title] is the key
;; generated for an entry from the family name of its first author or
;; editor and its year.  key-style is a procedure (family year) ->
;; string.
(define (entry-key-candidate e key-style #!optional (by-title (lambda (t) #f)))
  (let* ((names (remove name-others?
                        (append (entry-names* e 'author by-title)
                                (entry-names* e 'editor by-title))))
         (family (if (null? names)
                     "Anonymous"
                     (list->string (filter key-char? (string->list (name-family (car names)))))))
         (year (let ((y (entry-value e 'year))) (if (string? y) y "XXXX"))))
    (key-style (if (string-null? family) "Anonymous" family) year)))

;; [key-suffix k] is the k-th suffix a, b, ..., z, aa, ab, ...
(define (key-suffix k)
  (let ((letter (string (integer->char (+ (char->integer #\a) (remainder k 26))))))
    (if (< k 26)
        letter
        (string-append (key-suffix (- (quotient k 26) 1)) letter))))

(define (entry-sort-string e)
  (with-output-to-string (lambda () (write (entry->sexp e)))))

(define (title-lookup entries)
  (let ((table (make-hash-table equal?)))
    (for-each (lambda (e)
                (let ((t (entry-value e 'title)))
                  (when (and (string? t) (not (hash-table-exists? table t)))
                    (hash-table-set! table t e))))
              entries)
    (lambda (title) (hash-table-ref/default table title #f))))

;; [assign-keys entries #!key key-style] gives every entry without a
;; key a generated one, and returns the entries in the same order.
;; Entries whose generated keys clash with each other, or with a key
;; given explicitly, get the suffixes a, b, ... in the order of their
;; contents, so the keys do not depend on the order of the entries.
(define (assign-keys entries #!key (key-style default-key-style))
  (let ((by-title (title-lookup entries))
        (explicit (make-hash-table equal?))
        (groups (make-hash-table equal?))
        (assigned (make-hash-table eq?)))
    (for-each (lambda (e)
                (if (entry-key e)
                    (hash-table-set! explicit (entry-key e) #t)
                    (hash-table-update!/default groups (entry-key-candidate e key-style by-title)
                                                (lambda (es) (cons e es)) '())))
              entries)
    (hash-table-walk
     groups
     (lambda (candidate es)
       (if (and (null? (cdr es)) (not (hash-table-exists? explicit candidate)))
           (hash-table-set! assigned (car es) candidate)
           (let loop ((es (sort es (lambda (a b) (string<? (entry-sort-string a)
                                                          (entry-sort-string b)))))
                      (k 0))
             (unless (null? es)
               (let ((key (string-append candidate (key-suffix k))))
                 (if (hash-table-exists? explicit key)
                     (loop es (+ k 1))
                     (begin
                       (hash-table-set! assigned (car es) key)
                       (loop (cdr es) (+ k 1))))))))))
    (map (lambda (e) (if (entry-key e) e (entry-with-key e (hash-table-ref assigned e))))
         entries)))


;; ---------------------------------------------------------------------
;; Databases
;; ---------------------------------------------------------------------

(define-predicate scbib-db?)

;; [scbib-items db] is the list of records of the database, in order,
;; as they were given (without generated keys).
(define-operation (scbib-items db))

;; [scbib-entries db] is the list of bibliography entries, in order,
;; each with its key, given or generated.
(define-operation (scbib-entries db))

;; [scbib-entry db key] is the entry with the given key, or #f.
(define-operation (scbib-entry db key) #f)

;; [scbib-entry-by-title db title] is the first entry with the given
;; title, or #f.
(define-operation (scbib-entry-by-title db title) #f)

(define-operation (scbib-key-style db))

;; [scbib-authorities db kind] is the list of person, journal or
;; publisher records.
(define-operation (scbib-authorities db kind) '())

;; [scbib-authority db kind name] is the record of the person, journal
;; or publisher with the given name, or #f.  A person's name matches
;; however it is written; a journal also matches by its abbreviation.
(define-operation (scbib-authority db kind name) #f)

;; [scbib-entries-of db kind name] is the list of entries naming the
;; given person (as author, editor or translator), journal or
;; publisher.
(define-operation (scbib-entries-of db kind name) '())

;; [scbib-add db items] is a database with the given records added.
;; An entry replaces an entry with the same explicit key.  The records
;; may be entries, authority records, xref-targets or S-expressions.
(define-operation (scbib-add db items))

;; [scbib-remove db key] is a database without the entry with the
;; given key.
(define-operation (scbib-remove db key))

(define (scbib-person db name) (scbib-authority db 'person name))
(define (scbib-journal db name) (scbib-authority db 'journal name))
(define (scbib-publisher db name) (scbib-authority db 'publisher name))

;; [entry-names db e role] is the list of names (bib-name values) of
;; entry e in the given role: author, editor or translator.  An entry
;; with an original-title field is a translation.  When the database
;; holds the original, the authors of the translation are those of the
;; original, and the names in its own author field are its translators
;; unless it has a translator field.  db may be #f.
(define (entry-names db e role)
  (entry-names* e role (lambda (t) (and db (scbib-entry-by-title db t)))))

;; [make-scbib-db items #!key key-style] is a database of the given
;; records.  Entries without a key get one from assign-keys with the
;; given key style.
(define (make-scbib-db items #!key (key-style default-key-style))
  (let* ((items    (map ->db-item items))
         (raw      (filter-map (lambda (i) (cases db-item i (BibItem (e) e) (else #f))) items))
         (entries  (assign-keys raw key-style: key-style))
         (by-title (title-lookup entries))
         (by-key   (make-hash-table equal?))
         (keyed    (make-hash-table eq?))
         (names    (make-hash-table equal?))
         (links    (make-hash-table equal?))
         (targets  (make-hash-table equal?)))
    (for-each (lambda (r e)
                (hash-table-set! keyed r e)
                (unless (hash-table-exists? by-key (entry-key e))
                  (hash-table-set! by-key (entry-key e) e)))
              raw entries)
    (for-each
     (lambda (e)
       (let ((link! (lambda (kind key)
                      (hash-table-update!/default links (cons kind key)
                                                  (lambda (es) (cons e es)) '()))))
         (for-each (lambda (n) (link! 'person (name-key n)))
                   (append-map (lambda (role) (entry-names* e role (lambda (t) #f)))
                               '(author editor translator)))
         (for-each (lambda (kind)
                     (for-each (lambda (s) (when (string? s) (link! kind (lookup-key kind s))))
                               (entry-values e kind)))
                   '(journal publisher))))
     entries)
    (for-each
     (lambda (i)
       (cases db-item i
         (AuthorityItem (a)
           (for-each (lambda (key)
                       (let ((k (cons (authority-kind a) key)))
                         (unless (hash-table-exists? names k) (hash-table-set! names k a))))
                     (authority-lookup-keys a)))
         (XrefItem (t)
           (hash-table-set! targets (cons (xref-target-doc t) (xref-target-key t)) t))
         (else #f)))
     items)
    (let ((authorities
           (lambda (kind)
             (filter-map (lambda (i) (cases db-item i
                                       (AuthorityItem (a) (and (eq? (authority-kind a) kind) a))
                                       (else #f)))
                         items)))
          (entry-key-of
           (lambda (i) (cases db-item i
                         (BibItem (e) (entry-key (hash-table-ref keyed e)))
                         (else #f)))))
      (operations ()
        ((scbib-db? self) #t)
        ((reference-db? self) #t)
        ((scbib-items self) items)
        ((scbib-entries self) entries)
        ((scbib-entry self key) (hash-table-ref/default by-key key #f))
        ((scbib-entry-by-title self title) (by-title title))
        ((scbib-key-style self) key-style)
        ((scbib-authorities self kind) (authorities kind))
        ((scbib-authority self kind name)
         (hash-table-ref/default names (cons kind (lookup-key kind name)) #f))
        ((scbib-entries-of self kind name)
         (let* ((a (hash-table-ref/default names (cons kind (lookup-key kind name)) #f))
                (keys (if a (authority-lookup-keys a) (list (lookup-key kind name))))
                (found (make-hash-table eq?)))
           (for-each (lambda (key)
                       (for-each (lambda (e) (hash-table-set! found e #t))
                                 (hash-table-ref/default links (cons kind key) '())))
                     keys)
           (filter (lambda (e) (hash-table-exists? found e)) entries)))
        ((scbib-add self new)
         (let* ((new (map ->db-item new))
                (replaced (filter-map (lambda (i) (cases db-item i
                                                    (BibItem (e) (entry-key e))
                                                    (else #f)))
                                      new)))
           (make-scbib-db
            (append (remove (lambda (i) (cases db-item i
                                          (BibItem (e) (and (entry-key e)
                                                            (member (entry-key e) replaced)))
                                          (else #f)))
                            items)
                    new)
            key-style: key-style)))
        ((scbib-remove self key)
         (make-scbib-db (remove (lambda (i) (equal? (entry-key-of i) key)) items)
                        key-style: key-style))
        ((refdb-lookup-target self doc-name key)
         (hash-table-ref/default targets (cons doc-name key) #f))
        ((refdb-add-targets self doc-name new)
         (make-scbib-db
          (append (remove (lambda (i) (cases db-item i
                                        (XrefItem (t) (equal? (xref-target-doc t) doc-name))
                                        (else #f)))
                          items)
                  (map XrefItem new))
          key-style: key-style))
        ((refdb-lookup-entry self key) (hash-table-ref/default by-key key #f))
        ((refdb-targets self)
         (filter-map (lambda (i) (cases db-item i (XrefItem (t) t) (else #f))) items))
        ((refdb-save self path)
         (with-output-to-file path (lambda () (write-db-items items))))))))

(define (db-file? path)
  (string-suffix? ".db" path))

;; [load-scbib-db paths #!key key-style] reads a database from a file,
;; or from a list of files.  A directory stands for all the .db files
;; under it, read in the order of their names.
(define (load-scbib-db paths #!key (key-style default-key-style))
  (let ((files (append-map (lambda (p)
                             (if (directory? p)
                                 (sort (find-files p test: db-file?) string<?)
                                 (list p)))
                           (if (string? paths) (list paths) paths))))
    (make-scbib-db (append-map (lambda (f) (call-with-input-file f read-db-items)) files)
                   key-style: key-style)))

;; [save-scbib-db db path] writes the records of the database to a
;; file.  Generated keys are not written.
(define (save-scbib-db db path)
  (refdb-save db path))

;; [scbib-duplicate-keys db] is the list of keys given explicitly to
;; more than one entry.
(define (scbib-duplicate-keys db)
  (let ((count (make-hash-table equal?)))
    (for-each (lambda (e) (hash-table-update!/default count (entry-key e) add1 0))
              (scbib-entries db))
    (sort (filter-map (lambda (p) (and (> (cdr p) 1) (car p))) (hash-table->alist count))
          string<?)))


;; ---------------------------------------------------------------------
;; Queries
;; ---------------------------------------------------------------------

;; [scbib-find db pred] is the first entry satisfying pred, or #f.
(define (scbib-find db pred)
  (find pred (scbib-entries db)))

;; [scbib-select db pred] is the list of entries satisfying pred.
(define (scbib-select db pred)
  (filter pred (scbib-entries db)))

;; [value-matches? spec v] tests a value against a pattern: #f matches
;; anything, a procedure is applied to the value, (not p) (or p ...)
;; and (and p ...) combine patterns, and a string or symbol matches an
;; equal value.
(define (value-matches? spec v)
  (let ((as-string (lambda (x) (if (symbol? x) (symbol->string x) x))))
    (match spec
      (#f #t)
      ((? procedure?) (and v (spec v) #t))
      (('not p) (not (value-matches? p v)))
      (('or . ps) (any (lambda (p) (value-matches? p v)) ps))
      (('and . ps) (every (lambda (p) (value-matches? p v)) ps))
      (else (equal? (as-string spec) (as-string v))))))

;; [scbib-match #!key bibtype category subcategory year author key
;; fields] is a predicate on entries that holds when every given
;; pattern matches (see value-matches?).  author matches if it matches
;; the family name or the full name of any author.  fields is a list
;; of (field-name . pattern) pairs for other fields.
;;
;;   (scbib-select db (scbib-match bibtype: "book"))
;;   (scbib-select db (scbib-match bibtype: '(or "book" "article")
;;                                 category: '(not "programming")))
(define (scbib-match #!key bibtype category subcategory year author key (fields '()))
  (lambda (e)
    (and (value-matches? bibtype (entry-type e))
         (value-matches? key (entry-key e))
         (value-matches? category (entry-value e 'category))
         (value-matches? subcategory (entry-value e 'subcategory))
         (value-matches? year (entry-value e 'year))
         (or (not author)
             (any (lambda (n) (or (value-matches? author (name-family n))
                                  (value-matches? author (name->string n))))
                  (entry-names* e 'author (lambda (t) #f))))
         (every (lambda (p) (value-matches? (cdr p) (entry-value e (car p)))) fields))))

)
