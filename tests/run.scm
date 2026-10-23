;;
;; Tests for scbib.
;;
;; Run from the tests directory:  csi -s run.scm
;;

(import scheme (only (scheme base) open-output-string open-input-string get-output-string)
        (chicken base) (chicken file) (chicken pathname) (chicken port)
        (chicken sort) (chicken string) (chicken io)
        (srfi 1) (srfi 13)
        datatype test
        multidoc scbib scbib.bibtex scbib.style scbib.processor scbib.cli)

(include "../box.scm")
(include "../stack.scm")

(define (name-parts n)
  (list (name-given n) (name-particle n) (name-family n) (name-suffix n)))

(define (keys db) (map entry-key (scbib-entries db)))

(define (contains? s part) (and (string-contains s part) #t))

(define (titles es) (map (lambda (e) (entry-value e 'title)) es))

;; [permutations lst] is the list of all orderings of lst.
(define (permutations lst)
  (if (null? lst)
      '(())
      (append-map (lambda (x) (map (lambda (p) (cons x p)) (permutations (delete x lst eq?))))
                  lst)))

(define tmp (create-temporary-directory))

(define (entry key type . fields) (make-entry key type fields))


(test-begin "scbib")

;; ---------------------------------------------------------------------
(test-group "names"
  (test "first last" '("Gerald M." "" "Weinberg" "") (name-parts (parse-name "Gerald M. Weinberg")))
  (test "first von last" '("Ludwig" "van" "Beethoven" "")
        (name-parts (parse-name "Ludwig van Beethoven")))
  (test "von last, first" '("Ludwig" "van" "Beethoven" "")
        (name-parts (parse-name "van Beethoven, Ludwig")))
  (test "last, jr, first" '("Henry" "" "Ford" "Jr.") (name-parts (parse-name "Ford, Jr., Henry")))
  (test "several particles and family words"
        '("Charles Louis Xavier Joseph" "de la" "Vall\\'ee Poussin" "")
        (name-parts (parse-name "Charles Louis Xavier Joseph de la Vall{\\'e}e Poussin")))
  (test "a braced name stays together" '("" "" "World Health Organization" "")
        (name-parts (parse-name "{World Health Organization}")))
  (test "a lowercase last word is the family name" '("Jean" "" "de" "")
        (name-parts (parse-name "Jean de")))
  (test "names without Latin letters are family name first"
        '("\x54f2;" "" "\x9ad8;\x6797;" "")
        (name-parts (parse-name "\x9ad8;\x6797; \x54f2;")))
  (test "names separated by and" '("Wu" "Manber" "others")
        (map name-family (parse-names "Sun Wu and Udi Manber and others")))
  (test "and inside braces does not separate" '("Barnes and Noble")
        (map name-family (parse-names "{Barnes and Noble}")))
  (test-assert "others" (name-others? (last (parse-names "A B and others"))))
  (test "reading order" "Henry Ford, Jr." (name->string (parse-name "Ford, Jr., Henry")))
  (test "BibTeX order" "van Beethoven, Ludwig" (name->bibtex (parse-name "Ludwig van Beethoven")))
  (test "BibTeX order braces a family of several words" "{Vall\\'ee Poussin}, Charles"
        (name->bibtex (parse-name "Vall{\\'e}e Poussin, Charles")))
  (test "the same name written two ways has one key" #t
        (equal? (name-key (parse-name "Sun Wu")) (name-key (parse-name "Wu, Sun")))))

;; ---------------------------------------------------------------------
(test-group "records"
  (define x '(bib (abbrev "Wu1992") (title "Fast Text Searching Allowing Errors")
                  (author "Sun Wu" "Udi Manber") (year "1992") (bibtype "article")))
  (let ((e (sexp->entry x)))
    (test "key" "Wu1992" (entry-key e))
    (test "type" 'article (entry-type e))
    (test "value" "1992" (entry-value e 'year))
    (test "values" '("Sun Wu" "Udi Manber") (entry-values e 'author))
    (test "missing field" '(#f ()) (list (entry-value e 'volume) (entry-values e 'volume)))
    (test "an entry reads back as the same form" x (entry->sexp e))
    (test "a key field is accepted for abbrev" "K"
          (entry-key (sexp->entry '(bib (key "K") (title "T")))))
    (test "entry-with-field replaces a field" '("1993")
          (entry-values (entry-with-field e 'year '("1993")) 'year))
    (test "entry-with-field adds a field" "35" (entry-value (entry-with-field e 'volume '("35")) 'volume)))
  (test-error "malformed fields are rejected" (sexp->entry '(bib title "T")))
  (test "record kinds" '(BibItem AuthorityItem AuthorityItem XrefItem OtherItem)
        (map (lambda (x)
               (cases db-item (sexp->db-item x)
                 (BibItem (e) 'BibItem) (AuthorityItem (a) 'AuthorityItem)
                 (XrefItem (t) 'XrefItem) (OtherItem (x) 'OtherItem)))
             '((bib (title "T")) (person (name "A B")) (journal (name "J"))
               (xref (doc "p") (key "k") (kind section) (number (1)) (title "K") (anchor "k"))
               (comment "kept")))))

;; ---------------------------------------------------------------------
(test-group "scbib 1.x databases"
  (let ((db (load-scbib-db "test.db")))
    (test "test.db loads with its keys" '("Weinberg1986" "Wu1992") (keys db))
    (test "types" '(book article) (map entry-type (scbib-entries db)))
    (test "authors" '("Wu" "Manber")
          (map name-family (entry-names db (scbib-entry db "Wu1992") 'author)))
    (test "lookup through the reference database protocol" "1986"
          (entry-value (refdb-lookup-entry db "Weinberg1986") 'year))
    (let ((file (make-pathname tmp "test-copy.db")))
      (save-scbib-db db file)
      (test "saving and reading back gives the same records"
            (map db-item->sexp (scbib-items db))
            (map db-item->sexp (scbib-items (load-scbib-db file))))
      (test "the saved file is the original file"
            (with-input-from-file "test.db" read-list)
            (with-input-from-file file read-list))))
  (let ((db (load-scbib-db (list "books.db" "papers.db" "people.db" "journals.db" "publishers.db"))))
    (test "entries without abbrev get generated keys" '("Weinberg:1986" "Wu:1992") (keys db))
    (test "people" 3 (length (scbib-authorities db 'person)))
    (test "a person is found however the name is written" "http://www.cs.ccu.edu.tw/~sw/"
          (authority-value (scbib-person db "Wu, Sun") 'web))
    (test "journal" "http://www.acm.org/cacm/"
          (authority-value (scbib-journal db "communications of the  ACM") 'web))
    (test "publisher" "http://www.dorsethouse.com/"
          (authority-value (scbib-publisher db "Dorset House") 'web))
    (test "entries of a person" '("Wu:1992") (map entry-key (scbib-entries-of db 'person "Manber, Udi")))
    (test "entries of a publisher" '("Weinberg:1986")
          (map entry-key (scbib-entries-of db 'publisher "Dorset House"))))
  (let ((db (load-scbib-db ".")))
    (test "a directory loads all its .db files" 4 (length (scbib-entries db)))
    (test "keys are unique except for the duplicates given explicitly" '()
          (scbib-duplicate-keys db))))

;; ---------------------------------------------------------------------
(test-group "keys"
  (define es
    (list (entry #f 'article '(title "Agrep") '(author "Sun Wu" "Udi Manber") '(year "1992"))
          (entry #f 'article '(title "Glimpse") '(author "Udi Manber" "Sun Wu") '(year "1994"))
          (entry #f 'techreport '(title "Fast Text Searching") '(author "Sun Wu") '(year "1992"))
          (entry #f 'misc '(title "No one"))
          (entry #f 'book '(title "Proceedings") '(editor "A. Editor") '(year "2000"))
          (entry "Wu:1992b" 'misc '(title "Taken"))))
  (define (key-of title es) (entry-key (find (lambda (e) (equal? (entry-value e 'title) title)) es)))
  (let ((ks (assign-keys es)))
    (test "family and year" "Manber:1994" (key-of "Glimpse" ks))
    (test "clashes get suffixes in the order of contents, skipping given keys"
          '("Wu:1992a" "Wu:1992c") (list (key-of "Agrep" ks) (key-of "Fast Text Searching" ks)))
    (test "no author" "Anonymous:XXXX" (key-of "No one" ks))
    (test "an editor when there is no author" "Editor:2000" (key-of "Proceedings" ks))
    (test "a given key is kept" "Wu:1992b" (key-of "Taken" ks))
    (test "the order of entries is kept" (titles es) (titles ks)))
  (test "keys do not depend on the order of the entries" #t
        (let ((expected (map (lambda (e) (cons (entry-value e 'title) (entry-key e))) (assign-keys es))))
          (every (lambda (p)
                   (lset= equal? expected
                          (map (lambda (e) (cons (entry-value e 'title) (entry-key e))) (assign-keys p))))
                 (permutations es))))
  (test "a key style" "Wu1992"
        (entry-key (car (assign-keys (list (car es)) key-style: (lambda (f y) (string-append f y))))))
  (test "a database uses its key style" '("Weinberg1986" "Wu1992")
        (keys (load-scbib-db (list "books.db" "papers.db")
                             key-style: (lambda (f y) (string-append f y)))))
  (test "duplicate given keys are reported" '("K")
        (scbib-duplicate-keys (make-scbib-db (list (entry "K" 'misc) (entry "K" 'book) (entry "L" 'misc))))))

;; ---------------------------------------------------------------------
(test-group "translations"
  (define db (make-scbib-db
              (list (entry "orig" 'book '(title "Sukiyaki") '(author "Taro Yamada") '(year "1970"))
                    (entry #f 'book '(title "Sukiyaki, translated") '(original-title "Sukiyaki")
                           '(author "Jane Smith") '(year "1990"))
                    (entry #f 'book '(title "Other") '(original-title "Sukiyaki")
                           '(author "Jane Smith") '(translator "John Doe") '(year "1991")))))
  (define tr (scbib-entry-by-title db "Sukiyaki, translated"))
  (test "the authors of a translation are those of the original" '("Yamada")
        (map name-family (entry-names db tr 'author)))
  (test "its own authors are its translators" '("Smith") (map name-family (entry-names db tr 'translator)))
  (test "a translator field wins" '("Doe")
        (map name-family (entry-names db (scbib-entry-by-title db "Other") 'translator)))
  (test "the key comes from the original author" "Yamada:1990" (entry-key tr))
  (test "without the database, the own authors are used" '("Smith")
        (map name-family (entry-names #f tr 'author))))

;; ---------------------------------------------------------------------
(test-group "queries"
  (define db (load-scbib-db "test.db"))
  (define (selected . args) (map entry-key (scbib-select db (apply scbib-match args))))
  (test "bibtype" '("Weinberg1986") (selected bibtype: "book"))
  (test "bibtype as a symbol" '("Weinberg1986") (selected bibtype: 'book))
  (test "not" '("Wu1992") (selected bibtype: '(not "book")))
  (test "or" '("Weinberg1986" "Wu1992") (selected bibtype: '(or "book" "article")))
  (test "author family name" '("Wu1992") (selected author: "Manber"))
  (test "author full name" '("Weinberg1986") (selected author: "Gerald M. Weinberg"))
  (test "a predicate" '("Wu1992") (selected year: (lambda (y) (> (string->number y) 1990))))
  (test "other fields" '("Wu1992") (selected fields: '((volume . "35"))))
  (test "all patterns must match" '() (selected bibtype: "book" author: "Wu"))
  (test "find" "Wu1992" (entry-key (scbib-find db (scbib-match year: "1992")))))

;; ---------------------------------------------------------------------
(test-group "updates"
  (define db (load-scbib-db "test.db"))
  (define db2 (scbib-add db (list '(bib (title "New") (author "A. Author") (year "2001")))))
  (test "adding returns a new database" '("Weinberg1986" "Wu1992" "Author:2001") (keys db2))
  (test "the old database is unchanged" '("Weinberg1986" "Wu1992") (keys db))
  (test "an entry with a known key replaces the old one" '("1993")
        (map (lambda (e) (entry-value e 'year))
             (scbib-select (scbib-add db (list (entry "Wu1992" 'article '(year "1993"))))
                           (scbib-match key: "Wu1992"))))
  (test "removing" '("Wu1992") (keys (scbib-remove db "Weinberg1986")))
  (test "removing by a generated key" '("Weinberg1986" "Wu1992") (keys (scbib-remove db2 "Author:2001")))
  (test "unknown records are kept" '((comment "kept"))
        (filter-map (lambda (i) (cases db-item i (OtherItem (x) x) (else #f)))
                    (scbib-items (scbib-add db (list '(comment "kept"))))))
  (test "records of every kind are accepted" 1
        (length (scbib-authorities (scbib-add db (list (make-authority 'person '((name "A B")))))
                                   'person))))

;; ---------------------------------------------------------------------
(test-group "cross-references"
  (define page-a '(wiki-page (Header (title "Page A"))
                    (body (section 2 "Intro" (p "a")))))
  (define file (make-pathname tmp "both.db"))
  (let* ((db (refdb-add-targets (load-scbib-db "test.db") "A" (export-xrefs (sxml->doc page-a) "A"))))
    (test "targets are added to the database" '("A" "intro")
          (sort (map xref-target-key (refdb-targets db)) string<?))
    (test "lookup" "intro" (xref-target-anchor (refdb-lookup-target db "A" "intro")))
    (test "adding the targets of a document again replaces them" 1
          (length (refdb-targets (refdb-add-targets db "A" (list (car (refdb-targets db)))))))
    (save-scbib-db db file))
  (let ((db (load-scbib-db file)))
    (test "one file holds entries and targets" '(2 2)
          (list (length (scbib-entries db)) (length (refdb-targets db))))
    (test "the database resolves links of another document" #t
          (and (string-contains
                (call-with-output-string
                 (lambda (port)
                   (convert '(body (p (int-link "A#Intro"))) to: 'html width: 200 port: port
                            options: `((standalone . #f) (refdb . ,db) (xref-suffix . ".html")))))
                "href=\"A.html#intro\">Intro</a>")
               #t))))


;; ---------------------------------------------------------------------
(define (quietly thunk) (parameterize ((current-error-port (open-output-string))) (thunk)))

(define (errors-of thunk)
  (let ((port (open-output-string)))
    (parameterize ((current-error-port port)) (thunk))
    (get-output-string port)))

(define (read-sample) (quietly (lambda () (call-with-input-file "sample.bib" read-bibtex-items))))

(define (sample-entries) (filter-map (lambda (i) (cases db-item i (BibItem (e) e) (else #f))) (read-sample)))

(define (sample-entry key) (find (lambda (e) (equal? (entry-key e) key)) (sample-entries)))

(test-group "BibTeX reader"
  (test "entries, in order" '("Wu1992" "Manber1994" "Knuth:1984" "Poussin1890")
        (map entry-key (sample-entries)))
  (test "types are lowercase symbols" '(article inproceedings book phdthesis)
        (map entry-type (sample-entries)))
  (test "a preamble is kept" '((preamble "\\newcommand{\\noopsort}[1]{}"))
        (filter-map (lambda (i) (cases db-item i (OtherItem (x) x) (else #f))) (read-sample)))
  (test "a macro" "Communications of the ACM" (entry-value (sample-entry "Wu1992") 'journal))
  (test "concatenation with a macro" "Proceedings of the ACM Winter Conference"
        (entry-value (sample-entry "Manber1994") 'booktitle))
  (test "month macros" "October" (entry-value (sample-entry "Wu1992") 'month))
  (test "numbers" '("35" "1992") (map (lambda (f) (entry-value (sample-entry "Wu1992") f)) '(volume year)))
  (test "inner braces are kept" "Fast Text Searching {A}llowing Errors"
        (entry-value (sample-entry "Wu1992") 'title))
  (test "whitespace is collapsed" "{GLIMPSE}: A Tool to Search Through Entire File Systems"
        (entry-value (sample-entry "Manber1994") 'title))
  (test "authors are split" '("Charles-Jean de la Vall{\\'e}e Poussin" "others")
        (entry-values (sample-entry "Poussin1890") 'author))
  (test "an entry without a final comma" "Recherches analytiques"
        (entry-value (sample-entry "Poussin1890") 'title))
  (test "text outside entries and in comments is skipped" #f (sample-entry "hidden"))
  (test "macros can be given" "Comm. ACM"
        (entry-value (car (read-bibtex (open-input-string "@article{a, journal = cacm}")
                                       strings: '(("cacm" . "Comm. ACM"))))
                     'journal))
  (let* ((messages (make-stack))
         (entries (read-bibtex (open-input-string
                                "@misc{bad, title = {x} = y}\n@misc{good, title = {kept}}\n@misc{open, title = {o}\n@misc{last, note = nomacro}")
                               on-warning: (lambda (m) (stack-push! messages m)))))
    (test "reading goes on after errors" '("good" "open" "last") (map entry-key entries))
    (test "errors are reported with their line" #t
          (every (lambda (part) (any (lambda (m) (and (string-contains m part) #t)) (stack->list messages)))
                 '("line 1:" "missing closing delimiter" "unknown macro nomacro"))))
  (test "a .db file is read unchanged beside a .bib file" 6
        (length (scbib-entries (make-scbib-db (append (load-inputs '("test.db")) (read-sample))))))
  (test-assert "the lexer and parser are reentrant enough to read twice"
               (equal? (map entry-key (sample-entries)) (map entry-key (sample-entries)))))

;; ---------------------------------------------------------------------
(test-group "BibTeX writer"
  (define file (make-pathname tmp "sample-out.bib"))
  (with-output-to-file file (lambda () (write-bibtex (read-sample))))
  (let ((back (quietly (lambda () (call-with-input-file file read-bibtex-items)))))
    (test "writing and reading gives the same entries" #t
          (every entry=? (sample-entries)
                 (filter-map (lambda (i) (cases db-item i (BibItem (e) e) (else #f))) back)))
    (test "and the same preamble" '((preamble "\\newcommand{\\noopsort}[1]{}"))
          (filter-map (lambda (i) (cases db-item i (OtherItem (x) x) (else #f))) back)))
  (test "an entry" "@article{Wu1992,\n  title = {Fast Text Searching Allowing Errors},\n  author = {Sun Wu and Udi Manber},\n  journal = {Communications of the ACM},\n  volume = {35},\n  number = {10},\n  pages = {83-91},\n  year = {1992},\n}\n"
        (with-output-to-string (lambda () (write-bibtex-entry (scbib-entry (load-scbib-db "test.db") "Wu1992")))))
  (test "web entries become misc with a url" "@misc{w,\n  title = {Home},\n  url = {http://x.org/~me},\n}\n"
        (with-output-to-string
          (lambda () (write-bibtex-entry (entry "w" 'web '(title "Home") '(web "http://x.org/~me"))))))
  (test "unbalanced braces are escaped" "  title = {a \\{ b},"
        (cadr (string-split (with-output-to-string
                              (lambda () (write-bibtex-entry (entry "u" 'misc '(title "a { b")))))
                            "\n")))
  (test "a database is written with its generated keys" '("Weinberg:1986" "Wu:1992")
        (map entry-key (read-bibtex (open-input-string
                                     (with-output-to-string
                                       (lambda () (write-bibtex (load-scbib-db (list "books.db" "papers.db"))))))))))

;; ---------------------------------------------------------------------
(test-group "TeX text"
  (test "accents" "Vall\xe9;e Poussin, M\xfc;ller, \xe7;a, \x141;\xf3;d\x17a;, \xed;"
        (tex->text "Vall{\\'e}e Poussin, M\\\"{u}ller, \\c{c}a, {\\L}\\'od\\'z, \\'{\\i}"))
  (test "letters" "\xdf; \xe6; \xf8;" (tex->text "\\ss{} \\ae{} \\o"))
  (test "dashes, quotes and ties" "83\x2013;91 a\x2014;b \x201c;q\x201d; A B" (tex->text "83--91 a---b ``q'' A~B"))
  (test "braces and other commands are dropped" "The TeXbook, Emphasis" (tex->text "The {\\TeX}book, \\emph{Emphasis}"))
  (test "escaped characters" "50% & $5" (tex->text "50\\% \\& \\$5")))

;; ---------------------------------------------------------------------
(test-group "bibliography styles"
  (define db (load-scbib-db "test.db"))
  (define wu (scbib-entry db "Wu1992"))
  (define names (parse-names "Sun Wu and Udi Manber and Gerald M. Weinberg"))
  (test "short, two authors" "Wu and Manber" (format-names (take names 2) 'short))
  (test "short, three authors" "Wu et al." (format-names names 'short))
  (test "short, with others" "Wu et al." (format-names (parse-names "Sun Wu and others") 'short))
  (test "initials" "S. Wu, U. Manber, and G. M. Weinberg" (format-names names 'initials))
  (test "last-initials" "Wu, S. and Manber, U." (format-names (take names 2) 'last-initials))
  (test "hyphenated given names" "J.-P. Sartre" (format-names (parse-names "Jean-Paul Sartre") 'initials))
  (test "particles belong to the family name" "de la Vall\xe9;e Poussin et al."
        (format-names (entry-names #f (sample-entry "Poussin1890") 'author) 'short))
  (test "a numeric entry"
        "S. Wu and U. Manber. Fast Text Searching Allowing Errors. Communications of the ACM, 35(10):83\x2013;91, 1992."
        (inlines->string (format-entry numeric-style wu #f db)))
  (test "an author-year entry"
        "Wu, S. and Manber, U. (1992). Fast Text Searching Allowing Errors. Communications of the ACM, 35(10):83\x2013;91."
        (inlines->string (format-entry author-year-style wu #f db)))
  (test "titles are emphasized" #t
        (any (lambda (x) (cases inline x (Emph (xs) #t) (else #f)))
             (format-entry numeric-style (scbib-entry db "Weinberg1986") #f db)))
  (test "a title ending in a question mark gets no period" "A. B. Why? X, 2000."
        (inlines->string (format-entry numeric-style
                                       (entry "q" 'book '(author "A. B.") '(title "Why?") '(publisher "X") '(year "2000"))
                                       #f #f)))
  (test "a thesis" "C.-J. de la Vall\xe9;e Poussin et al. Recherches analytiques. PhD thesis, Universit\xe9; de Louvain, 1890."
        (inlines->string (format-entry numeric-style (sample-entry "Poussin1890") #f #f)))
  (test "a custom style from the combinators" "Wu and Manber: Fast Text Searching Allowing Errors"
        (let ((s (make-bib-style name: 'mine
                                 entry-spec: (lambda (type) (BibJoin ": " (list (BibNames 'author 'short) (BibField 'title)))))))
          (inlines->string (format-entry s wu #f db))))
  (test "registered styles" '(author-year numeric) (registered-bib-styles)))

;; ---------------------------------------------------------------------
(test-group "citation processor"
  (define db (load-scbib-db "test.db"))
  (define doc
    '(body (p "A " (cite "Wu1992") " B " (cite "Wu1992") " C " (cite "Weinberg1986") ".")
           (p "D " (cite (@ (mode "author-in-text")) "Wu1992") " E "
              (cite (@ (prefix "see") (locator "p. 3")) "Weinberg1986") ".")
           (section 2 "References" (bibliography))))
  (define (out sxml to style #!key (extra '()))
    (quietly (lambda ()
               (call-with-output-string
                (lambda (port)
                  (convert sxml to: to width: 1000 port: port
                           options: `((standalone . #f) (citations . scbib) (scbib-db . ,db)
                                      (citation-style . ,style) ,@extra)))))))
  (let ((text (out doc 'plain 'numeric)))
    (test "numeric citations" #t (contains? text "A [1] B [1] C [2]."))
    (test "numeric author in text, prefix and locator" #t (contains? text "D Wu and Manber [1] E [see 2, p. 3]."))
    (test "the bibliography lists the cited entries in order" #t
          (and (contains? text "[1] S. Wu and U. Manber.") (contains? text "[2] G. M. Weinberg.")
               (< (string-contains text "[1] S. Wu") (string-contains text "[2] G. M."))))
    (test "the bibliography has two entries" 2
          (length (filter (lambda (l) (string-prefix? "[" l)) (string-split text "\n")))))
  (let ((text (out doc 'plain 'author-year)))
    (test "author-year citations" #t (contains? text "A (Wu and Manber, 1992) B (Wu and Manber, 1992) C (Weinberg, 1986)."))
    (test "author-year in text" #t (contains? text "D Wu and Manber (1992) E (see Weinberg, 1986, p. 3)."))
    (test "author-year entries are sorted by author" #t
          (< (string-contains text "Weinberg, G. M. (1986)") (string-contains text "Wu, S. and Manber, U. (1992)"))))
  (let ((html (out doc 'html 'numeric)))
    (test "citations link to the bibliography" #t (contains? html "[<a class=\"internal\" href=\"#ref-Wu1992\">1</a>]"))
    (test "entries have anchors" #t (contains? html "<div id=\"ref-Weinberg1986\" class=\"reference\">")))
  (test "without a bibliography, citations do not link" #f
        (contains? (out '(body (p (cite "Wu1992"))) 'html 'numeric) "href"))
  (test "the same authors and year get suffixes" #t
        (let ((db2 (scbib-add db (list (entry "Wu1992b" 'article '(author "Sun Wu" "Udi Manber")
                                              '(title "Another") '(year "1992"))))))
          (contains? (quietly (lambda ()
                                (call-with-output-string
                                 (lambda (port)
                                   (convert '(body (p (cite "Wu1992" "Wu1992b")) (bibliography))
                                            to: 'plain width: 1000 port: port
                                            options: `((citations . scbib) (scbib-db . ,db2) (standalone . #f)
                                                       (citation-style . author-year)))))))
                     "(Wu and Manber, 1992b; Wu and Manber, 1992a)")))
  (test "consecutive numbers are compressed" #t
        (let ((db3 (scbib-add db (list (entry "C" 'misc '(title "C"))))))
          (contains? (quietly (lambda ()
                                (call-with-output-string
                                 (lambda (port)
                                   (convert '(body (p (cite "Wu1992") (cite "Weinberg1986") (cite "C") " "
                                                      (cite "C" "Wu1992" "Weinberg1986")))
                                            to: 'plain width: 1000 port: port
                                            options: `((citations . scbib) (scbib-db . ,db3) (standalone . #f)))))))
                     "[1\x2013;3]")))
  (test "missing keys are marked and reported once" '(#t 1)
        (let* ((err (open-output-string))
               (text (parameterize ((current-error-port err))
                       (call-with-output-string
                        (lambda (port)
                          (convert '(body (p (cite "Nope") (cite "Nope"))) to: 'plain width: 1000 port: port
                                   options: `((citations . scbib) (scbib-db . ,db) (standalone . #f))))))))
          (list (contains? text "[Nope?]")
                (length (string-split (get-output-string err) "\n")))))
  (test "nocite * lists every entry" 2
        (length (filter (lambda (l) (string-prefix? "[" l))
                        (string-split (out '(body (bibliography)) 'plain 'numeric extra: '((nocite . "*"))) "\n"))))
  (test "the database can be a file" #t
        (contains? (quietly (lambda ()
                              (call-with-output-string
                               (lambda (port)
                                 (convert doc to: 'plain width: 1000 port: port
                                          options: '((citations . scbib) (scbib-db . "test.db") (standalone . #f)))))))
                   "A [1] B [1] C [2]."))
  (test "the database can be a BibTeX file" #t
        (contains? (quietly (lambda ()
                              (call-with-output-string
                               (lambda (port)
                                 (convert '(body (p (cite "Knuth:1984")) (bibliography))
                                          to: 'plain width: 1000 port: port
                                          options: '((citations . scbib) (scbib-db . "sample.bib")
                                                     (standalone . #f)))))))
                   "[1] D. E. Knuth. _The TeXbook_."))
  (test "the refdb option is used when it is a scbib database" #t
        (contains? (quietly (lambda ()
                              (call-with-output-string
                               (lambda (port)
                                 (convert doc to: 'plain width: 1000 port: port
                                          options: `((citations . scbib) (refdb . ,db) (standalone . #f)))))))
                   "A [1] B [1] C [2]."))
  (for-each (lambda (w)
              (test-assert (string-append "renders with the " (symbol->string w) " writer")
                           (> (string-length (out doc w 'numeric)) 0)))
            (registered-writers))
  (test "with the native processor, LaTeX gets natbib commands" #t
        (contains? (quietly (lambda ()
                              (call-with-output-string
                               (lambda (port)
                                 (convert doc to: 'latex width: 1000 port: port
                                          options: '((citations . native) (latex-citations . natbib)))))))
                   "\\citep{Wu1992}")))

;; ---------------------------------------------------------------------
(test-group "command line"
  (define (run . args)
    (let* ((out (open-output-string))
           (status (parameterize ((current-output-port out) (current-error-port (open-output-string)))
                     (scbib-main args))))
      (list status (get-output-string out))))
  (define db-file (make-pathname tmp "sample.db"))
  (define bib-file (make-pathname tmp "roundtrip.bib"))
  (test "import-bibtex" 0 (car (run "import-bibtex" "-o" db-file "sample.bib")))
  (test "the imported database has the entries" '("Wu1992" "Manber1994" "Knuth:1984" "Poussin1890")
        (keys (load-scbib-db db-file)))
  (test "export-bibtex" 0 (car (run "export-bibtex" "-o" bib-file db-file)))
  (test "import and export keep the entries" #t
        (every entry=? (sample-entries) (quietly (lambda () (call-with-input-file bib-file read-bibtex)))))
  (test "export-bibtex of chosen keys" '("Knuth:1984")
        (map entry-key (read-bibtex (open-input-string (cadr (run "export-bibtex" "-k" "Knuth:1984" "sample.bib"))))))
  (test "list" "Wu1992  1992  Wu and Manber  Fast Text Searching Allowing Errors\n"
        (cadr (run "list" "--author=Manber" "--bibtype=article" "test.db")))
  (test "format" #t (contains? (cadr (run "format" "-s" "author-year" "-w" "1000" "test.db"))
                               "Wu, S. and Manber, U. (1992)."))
  (test "check passes a good database" 0 (car (run "check" "test.db")))
  (test "check fails on duplicate keys" 1 (car (run "check" "test.db" "test.db")))
  (test "check reports missing fields" #t
        (contains? (cadr (run "check" (make-pathname tmp "sample-out.bib") "sample.bib"))
                   "Wu1992: error: key given to more than one entry"))
  (test "render runs multidoc with the processor" #t
        (let ((sxml (make-pathname tmp "cites.sxml")))
          (with-output-to-file sxml (lambda () (write '(body (p (cite "Wu1992"))))))
          (contains? (cadr (run "render" "-t" "plain" "--fragment" "-V" "scbib-db=test.db" sxml)) "[1]")))
  (test "long options take their value after =" '(0 0)
        (list (car (run "format" "--style=author-year" "--width=60" "test.db"))
              (car (run "export-bibtex" "--key=Wu1992" "-k" "Weinberg1986" "test.db"))))
  (test "-o - writes to standard output" #t
        (contains? (cadr (run "export-bibtex" "-o" "-" "-k" "Wu1992" "test.db")) "@article{Wu1992,"))
  (test "- as a database reads standard input" "Wu1992  1992  Wu and Manber  Fast Text Searching Allowing Errors\n"
        (parameterize ((current-input-port (open-input-file "test.db")))
          (cadr (run "list" "--author=Manber" "-"))))
  (test "repeated options keep their order" '("Wu1992" "Weinberg1986")
        (map entry-key (read-bibtex (open-input-string
                                     (cadr (run "export-bibtex" "-k" "Wu1992" "--key=Weinberg1986" "test.db"))))))
  (test "usage errors" '(2 2 2 2 2 2)
        (map (lambda (args) (car (apply run args)))
             '(() ("frobnicate") ("list" "--bogus" "x") ("list" "--author" "Wu" "test.db")
               ("format" "-w" "0" "test.db") ("check" "-x" "test.db")))))

(test-end "scbib")

(test-exit)
