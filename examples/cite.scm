;;
;; Citing entries of a BibTeX file in a multidoc document.
;;
;; Loads refs.bib (and authorities.db) into a scbib database, and
;; renders paper.sxml with the scbib citation processor: in the
;; numeric style as plain text, in the author-year style as HTML, and
;; with LaTeX's own natbib commands instead of the processor.
;;
;;   csi -s cite.scm
;;

(import scheme (chicken base) (chicken format)
        multidoc
        scbib scbib.bibtex scbib.processor)

;; The database holds the entries of the BibTeX file and the records
;; of authorities.db.  read-bibtex-file reports syntax errors and
;; unknown macros on the error port and goes on reading.
(define db
  (make-scbib-db (append (read-bibtex-file "refs.bib")
                         (call-with-input-file "authorities.db" read-db-items))))

(define paper (with-input-from-file "paper.sxml" read))

;; Importing scbib.processor registers the citation processor scbib.
;; The option citations selects it, scbib-db gives it the database and
;; citation-style the style.
(define (render-paper to style #!key (width 72) (standalone #f))
  (convert paper to: to width: width
           options: `((citations . scbib)
                      (scbib-db . ,db)
                      (citation-style . ,style)
                      (standalone . ,standalone))))

(printf "--- numeric, plain text~%")
(render-paper 'plain 'numeric)

(printf "~%--- author-year, plain text~%")
(render-paper 'plain 'author-year)

;; In HTML, citations link to the entries of the bibliography.
(printf "~%--- author-year, HTML~%")
(render-paper 'html 'author-year)

;; With the native processor, the LaTeX writer leaves citations to
;; LaTeX: here natbib commands, and \bibliography{refs} for a
;; refs.bib written with write-bibtex.
(printf "~%--- natbib commands for LaTeX~%")
(convert paper to: 'latex width: 72
         options: '((citations . native) (latex-citations . natbib)
                    (bibliography . "refs") (standalone . #f)))
