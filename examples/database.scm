;;
;; Working with a scbib database.
;;
;; Loads refs.bib and authorities.db, and shows lookups, queries,
;; names, authority records, generated keys, functional updates,
;; saving, and BibTeX output.
;;
;;   csi -s database.scm
;;

(import scheme (chicken base) (chicken format) (chicken string)
        (srfi 1) (srfi 13)
        scbib scbib.bibtex)

(define db
  (make-scbib-db (append (read-bibtex-file "refs.bib")
                         (call-with-input-file "authorities.db" read-db-items))))

(define (show-keys label entries)
  (printf "~a: ~a~%" label (string-intersperse (map entry-key entries) " ")))

;; Entries are looked up by key.  Field values are BibTeX text; author,
;; editor and translator fields hold one value per name.
(define wadler (scbib-entry db "Wadler2003"))
(printf "~a, ~a (~a)~%"
        (entry-value wadler 'title) (entry-value wadler 'booktitle) (entry-type wadler))
(printf "editors: ~s~%~%" (entry-values wadler 'editor))

;; Names are parsed with the BibTeX rules: "First von Last", "von
;; Last, First" and "von Last, Jr, First", with braces keeping words
;; together.
(for-each (lambda (n)
            (printf "~s: given ~s, particle ~s, family ~s~%"
                    (name->string n) (name-given n) (name-particle n) (name-family n)))
          (append (entry-names db wadler 'editor)
                  (entry-names db (scbib-entry db "Lammel2003") 'author)))
(newline)

;; Queries.  scbib-match makes a predicate from patterns; a pattern is
;; a value, a predicate, or (not p), (or p ...), (and p ...).
(show-keys "books" (scbib-select db (scbib-match bibtype: 'book)))
(show-keys "articles or books before 1990"
           (scbib-select db (scbib-match bibtype: '(or "article" "book")
                                         year: (lambda (y) (< (string->number y) 1990)))))
(show-keys "with an author named Wu" (scbib-select db (scbib-match author: "Wu")))
(show-keys "with a url" (scbib-select db (scbib-match fields: `((url . ,string?)))))
(newline)

;; Authority records describe people, journals and publishers.  A
;; person is found however the name is written, a journal also by an
;; abbreviation.
(printf "Wadler's page: ~a~%" (authority-value (scbib-person db "Philip Wadler") 'web))
(printf "TOPLAS is ~a~%" (authority-name (scbib-journal db "TOPLAS")))
(show-keys "published by Addison-Wesley" (scbib-entries-of db 'publisher "Addison-Wesley"))
(show-keys "in Commun. ACM" (scbib-entries-of db 'journal "Commun. ACM"))
(show-keys "by Udi Manber" (scbib-entries-of db 'person "Manber, Udi"))
(newline)

;; Entries without a key get one: Family:Year, with a, b, ... when
;; keys clash, in an order that does not depend on the order of the
;; entries.  Here two entries by the same author and year, and one
;; real paper, are added without keys.
(define (note title)
  (make-entry #f 'misc `((author "A. Hacker") (title ,title) (year "2026"))))

(define db2
  (scbib-add db (list (note "Notes on Stacks")
                      (note "Notes on Queues")
                      (make-entry #f 'inproceedings
                                  '((author "Sun Wu" "Udi Manber")
                                    (title "Agrep: A Fast Approximate Pattern-Matching Tool")
                                    (booktitle "Proceedings of the USENIX Winter Technical Conference")
                                    (pages "153--162")
                                    (year "1992"))))))

;; Adding returns a new database; the old one is unchanged.
(printf "entries before and after adding: ~a, ~a~%"
        (length (scbib-entries db)) (length (scbib-entries db2)))
(for-each (lambda (e) (printf "~a: ~a~%" (entry-key e) (entry-value e 'title)))
          (filter (lambda (e) (string-index (entry-key e) #\:)) (scbib-entries db2)))

;; The same entries with another key style.
(show-keys "with a key style"
           (filter (lambda (e) (string-index (entry-key e) #\-))
                   (scbib-entries (make-scbib-db (scbib-items db2)
                                                 key-style: (lambda (family year)
                                                              (string-append (string-downcase family)
                                                                             "-" year))))))
(newline)

;; A database is saved in the S-expression format, and BibTeX is
;; written from the entries, with their keys.
(save-scbib-db db2 "refs-copy.db")
(printf "saved ~a records to refs-copy.db~%" (length (scbib-items (load-scbib-db "refs-copy.db"))))
(printf "~%")
(write-bibtex (list (scbib-entry db "DeRemer1982")))

;; tex->text turns the TeX markup of a value into text.
(printf "~a~%" (tex->text (entry-value (scbib-entry db "Lammel2003") 'author)))
