;;
;; scbib.processor - the scbib citation processor for multidoc
;;
;; The processor fills in the text of the citations of a document and
;; replaces its bibliography with the list of cited entries, written
;; in a bibliography style.  It is registered in multidoc under the
;; name scbib, and reads these rendering options:
;;
;;   citation-style  the name of a style: numeric (the default) or
;;                   author-year, or a style object
;;   scbib-db        the database of entries: a database, or a file
;;                   or list of files to load (scbib databases, or
;;                   BibTeX files ending in .bib).  Without it, the refdb
;;                   option is used when it is a scbib database.
;;   nocite          keys to list in the bibliography although they
;;                   are not cited, or "*" for every entry
;;
;; Citations become references to the entries of the bibliography
;; when the document has one.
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

(module scbib.processor

  (scbib-process cite-infos entry-anchor scbib-citation-processor
   read-bibliography-items)

  (import scheme (chicken base) (chicken string) (chicken format) (chicken sort)
          (chicken pathname) (only (chicken file posix) directory?)
          (srfi 1) (srfi 13) (srfi 69)
          datatype matchable
          multidoc.ir multidoc.refs
          scbib scbib.bibtex scbib.style)

  (include "box.scm")
  (include "stack.scm")


;; [entry-anchor key] is the anchor of an entry in the bibliography:
;; "ref-" followed by the key, with characters other than letters,
;; digits, hyphens and underscores replaced by hyphens.
(define (entry-anchor key)
  (string-append "ref-"
                 (list->string (map (lambda (c)
                                      (if (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_)))
                                          c
                                          #\-))
                                    (string->list key)))))

;; [cite-infos entries style db] is the list of cite-info records of
;; the entries of a bibliography, in the order of the style.  Numbers
;; follow that order.  Entries whose authors and year are the same get
;; the year suffixes a, b, ... in that order.
(define (cite-infos entries style db)
  (let* ((ordered (if (eq? (bib-style-order style) 'author)
                      (sort entries (lambda (a b) (string<? (entry-sort-key a db) (entry-sort-key b db))))
                      entries))
         (year (lambda (e) (let ((y (entry-value e 'year))) (if (string? y) y "n.d."))))
         (group-key (lambda (e) (cons (short-authors e db) (year e))))
         (groups (make-hash-table equal?)))
    (for-each (lambda (e) (hash-table-update!/default groups (group-key e) add1 0)) ordered)
    (let loop ((es ordered) (n 1) (seen (make-hash-table equal?)) (acc (make-stack)))
      (if (null? es)
          (reverse (stack->list acc))
          (let* ((e (car es))
                 (k (group-key e))
                 (i (hash-table-ref/default seen k 0))
                 (suffix (if (> (hash-table-ref groups k) 1)
                             (string (integer->char (+ (char->integer #\a) (remainder i 26))))
                             "")))
            (hash-table-set! seen k (+ i 1))
            (loop (cdr es) (+ n 1) seen
                  (stack-push! acc (make-cite-info (entry-key e) e n (string-append (year e) suffix)
                                                   (short-authors e db) (entry-anchor (entry-key e))))))))))

(define (option options key default)
  (cond ((assq key options) => cdr)
        (else default)))

;; [read-bibliography-items path] reads the records of a file: a
;; BibTeX file if its name ends in .bib, otherwise a scbib database.
;; A directory stands for all the .db files under it.
(define (read-bibliography-items path)
  (cond ((directory? path) (scbib-items (load-scbib-db path)))
        ((string-ci=? (or (pathname-extension path) "") "bib") (read-bibtex-file path))
        (else (call-with-input-file path read-db-items))))

(define (options-db refdb options)
  (let ((x (option options 'scbib-db #f)))
    (cond ((scbib-db? x) x)
          ((string? x) (make-scbib-db (read-bibliography-items x)))
          ((and (pair? x) (every string? x))
           (make-scbib-db (append-map read-bibliography-items x)))
          ((and refdb (scbib-db? refdb)) refdb)
          (else #f))))

(define (nocite-keys db options)
  (match (option options 'nocite '())
    ((or "*" '*) (if db (map entry-key (scbib-entries db)) '()))
    ((? string? k) (list k))
    ((? list? ks) ks)
    (else '())))

(define (has-bibliography? d)
  (query-blocks (lambda (b acc) (or acc (cases block b (Bibliography (a) #t) (else #f))))
                #f (doc-blocks d)))

;; [scbib-process d refdb options #!key style] is document d with its
;; citations and bibliography written in a style (by default that of
;; the citation-style option).  Keys that are not in the database are
;; written with a question mark, and reported once on the current
;; error port.
(define (scbib-process d refdb options #!key (style (option options 'citation-style 'numeric)))
  (let* ((style (lookup-bib-style style))
         (db (options-db refdb options))
         (keys (delete-duplicates (append (cited-keys d) (nocite-keys db options))))
         (found (filter-map (lambda (k)
                              (or (and db (scbib-entry db k))
                                  (begin
                                    (fprintf (current-error-port)
                                             "scbib: no bibliography entry for ~a~%" k)
                                    #f)))
                            keys))
         (infos (cite-infos found style db))
         (by-key (make-hash-table equal?))
         (link? (has-bibliography? d)))
    (for-each (lambda (i) (hash-table-set! by-key (cite-info-key i) i)) infos)
    (make-doc
     (doc-meta d)
     (walk-blocks
      (lambda (b)
        (cases block b
          (Bibliography (a)
            (Div (attr-add-class (attr-with-id a (or (attr-id a) "refs")) "references")
                 (map (lambda (info)
                        (let ((label (format-bib-label style info)))
                          (Div (make-attr (cite-info-anchor info) '("reference") '() #f)
                               (list (Para (append label
                                                   (if (null? label) '() (list (Space)))
                                                   (format-entry style (cite-info-entry info) info db)))))))
                      infos)))
          (else b)))
      (walk-inlines
       (lambda (x)
         (cases inline x
           (Cite (cs xs)
             (Cite cs (format-citation style
                                       (map (lambda (c) (cons c (hash-table-ref/default by-key (citation-key c) #f)))
                                            cs)
                                       (citation-mode (car cs))
                                       link?)))
           (else x)))
       (doc-blocks d))))))

(define scbib-citation-processor
  (register-citation-processor!
   (make-citation-processor 'scbib scbib-process)))

)
