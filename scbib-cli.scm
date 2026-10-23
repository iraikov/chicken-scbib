;;
;; scbib.cli - the scbib command-line program
;;
;;   scbib COMMAND [OPTION ...] [FILE ...]
;;
;; Converts between BibTeX files and scbib databases, lists and checks
;; databases, writes bibliographies in the multidoc formats, and runs
;; multidoc with the scbib citation processor.  Wherever a database is
;; read, the files may be scbib databases (.db), BibTeX files (.bib)
;; or directories of .db files.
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

(module scbib.cli

  (scbib-main scbib-usage load-inputs check-db)

  (import scheme (only (scheme base) exact-integer?)
          (chicken base) (chicken format) (chicken string)
          (chicken pathname) (chicken condition) (chicken port)
          (only (chicken file posix) directory?)
          (srfi 1) (srfi 13) (only (srfi 14) char-set:full)
          datatype matchable getopt-long
          multidoc multidoc.cli
          scbib scbib.bibtex scbib.style scbib.processor)

  (include "box.scm")
  (include "stack.scm")


;; ---------------------------------------------------------------------
;; Errors
;; ---------------------------------------------------------------------

(define (report-error e)
  (let ((message   (and (condition? e) (get-condition-property e 'exn 'message #f)))
        (arguments (and (condition? e) (get-condition-property e 'exn 'arguments '()))))
    (fprintf (current-error-port) "scbib: ~a~a~%"
             (or message e)
             (if (null? arguments)
                 ""
                 (string-append ": " (string-intersperse
                                      (map (lambda (x) (if (string? x) x (->string x))) arguments)
                                      " "))))))

(define (usage-error message . arguments)
  (signal (make-composite-condition
           (make-property-condition 'exn 'message message 'arguments arguments)
           (make-property-condition 'usage))))


;; ---------------------------------------------------------------------
;; Arguments
;; ---------------------------------------------------------------------

;; [parse-args args grammar] parses the arguments of a command with a
;; getopt-long grammar.  It is (values opt files): opt is a procedure
;; from an option name to its value (#f if not given, a list for
;; options that may be given several times, newest first), and files
;; are the other arguments.
(define (parse-args args grammar)
  (let* ((opts (handle-exceptions e
                   (signal (make-composite-condition e (make-property-condition 'usage)))
                 (getopt-long args
                              grammar
                              long-option-value-cset: char-set:full
                              unknown-option-handler:
                              (lambda (names) (apply usage-error "unknown option" names)))))
         (opt (make-option-dispatch opts grammar)))
    (values opt (opt '@))))

;; [setting opt key #!optional default] is the value of an option, or
;; default when it was not given.
(define (setting opt key #!optional default)
  (let ((v (opt key)))
    (if (or (not v) (null? v)) default v)))

(define (require-files files what)
  (when (null? files) (usage-error (string-append "no " what " given"))))

;; [output-path opt] is the path given with -o, or #f for standard
;; output, which is also what "-o -" asks for.
(define (output-path opt)
  (let ((path (setting opt 'output #f)))
    (and path (not (equal? path "-")) path)))

;; [with-output path thunk] runs thunk with the current output port
;; going to path, or to standard output when path is #f.
(define (with-output path thunk)
  (if path (with-output-to-file path thunk) (thunk)))


;; ---------------------------------------------------------------------
;; Reading databases
;; ---------------------------------------------------------------------

;; [load-inputs files] reads the records of scbib databases, BibTeX
;; files and directories of databases, in order.  "-" reads a scbib
;; database from standard input.
(define (load-inputs files)
  (append-map (lambda (f)
                (if (equal? f "-")
                    (read-db-items (current-input-port))
                    (read-bibliography-items f)))
              files))

(define (inputs-db files)
  (make-scbib-db (load-inputs files)))


;; ---------------------------------------------------------------------
;; Checks
;; ---------------------------------------------------------------------

(define required-fields
  '((article      author title journal year)
    (book         (author editor) title publisher year)
    (booklet      title)
    (inbook       (author editor) title (chapter pages) publisher year)
    (incollection author title booktitle publisher year)
    (inproceedings author title booktitle year)
    (conference   author title booktitle year)
    (manual       title)
    (mastersthesis author title school year)
    (phdthesis    author title school year)
    (proceedings  title year)
    (techreport   author title institution year)
    (unpublished  author title note)))

;; [check-db db] is the list of problems found in a database, each a
;; list (level key message) where level is error or warning.
(define (check-db db)
  (let ((problems (make-stack))
        (has-authorities (lambda (kind) (pair? (scbib-authorities db kind)))))
    (define (report! level key fmt . args)
      (stack-push! problems (list level key (apply sprintf fmt args))))
    (for-each (lambda (k) (report! 'error k "key given to more than one entry"))
              (scbib-duplicate-keys db))
    (for-each
     (lambda (e)
       (let ((key (entry-key e)))
         (if (not (entry-type e))
             (report! 'warning key "no entry type (bibtype)")
             (for-each (lambda (req)
                         (let ((fields (if (pair? req) req (list req))))
                           (unless (any (lambda (f) (pair? (entry-values e f))) fields)
                             (report! 'warning key "~a entry without ~a" (entry-type e)
                                      (string-intersperse (map symbol->string fields) " or ")))))
                       (cond ((assq (entry-type e) required-fields) => cdr) (else '()))))
         (let ((original (entry-value e 'original-title)))
           (when (and (string? original) (not (scbib-entry-by-title db original)))
             (report! 'warning key "the original \"~a\" is not in the database" original)))
         (for-each (lambda (kind)
                     (when (has-authorities kind)
                       (for-each (lambda (name)
                                   (when (and (string? name) (not (scbib-authority db kind name)))
                                     (report! 'warning key "no ~a record for \"~a\"" kind name)))
                                 (entry-values e kind))))
                   '(journal publisher))))
     (scbib-entries db))
    (reverse (stack->list problems))))


;; ---------------------------------------------------------------------
;; Commands
;; ---------------------------------------------------------------------

(define output-option
  '(output "write to PATH instead of standard output (-)" (single-char #\o) (value (required PATH))))

(define (positive-integer-string? s)
  (let ((n (string->number s))) (and n (exact-integer? n) (> n 0))))

(define (import-bibtex opt files)
  (require-files files "BibTeX files")
  (let ((items (append-map read-bibtex-file files)))
    (with-output (output-path opt) (lambda () (write-db-items items)))
    0))

(define (export-bibtex opt files)
  (require-files files "databases")
  (let* ((db (inputs-db files))
         (keys (reverse (setting opt 'key '())))
         (entries (if (null? keys)
                      db
                      (filter-map (lambda (k)
                                    (or (scbib-entry db k)
                                        (begin (fprintf (current-error-port) "scbib: no entry ~a~%" k) #f)))
                                  keys))))
    (with-output (output-path opt) (lambda () (write-bibtex entries)))
    0))

(define (list-entries opt files)
  (require-files files "databases")
  (let* ((db (inputs-db files))
         (entries (scbib-select db (scbib-match bibtype: (setting opt 'bibtype #f)
                                                author: (setting opt 'author #f)
                                                year: (setting opt 'year #f))))
         (width (fold (lambda (e w) (max w (string-length (entry-key e)))) 0 entries)))
    (for-each (lambda (e)
                (printf "~a~a  ~a  ~a  ~a~%"
                        (entry-key e)
                        (make-string (- width (string-length (entry-key e))) #\space)
                        (let ((y (entry-value e 'year))) (if (string? y) y "----"))
                        (or (short-authors e db) "-")
                        (let ((t (entry-value e 'title))) (if (string? t) (tex->text t) "-"))))
              entries)
    0))

(define (format-bibliography opt files)
  (require-files files "databases")
  (let* ((db (inputs-db files))
         (name (string->symbol (setting opt 'to "plain")))
         (w (if (memq name (registered-writers))
                (lookup-writer name)
                (usage-error "unknown format" name)))
         (style (let ((s (string->symbol (setting opt 'style "numeric"))))
                  (if (memq s (registered-bib-styles)) s (usage-error "unknown style" s))))
         (d (make-doc '((title . "Bibliography")) (list (Bibliography null-attr)))))
    (receive (d c) (make-render-context
                    w d `((width . ,(setting opt 'width 80)) (standalone . ,(setting opt 'standalone #f))
                          (citations . scbib) (scbib-db . ,db) (nocite . "*")
                          (citation-style . ,style)))
      (write-output w d c (output-path opt)))
    0))

(define (check opt files)
  (require-files files "databases")
  (let* ((db (inputs-db files))
         (problems (check-db db))
         (errors (count (lambda (p) (eq? (car p) 'error)) problems)))
    (for-each (lambda (p) (printf "~a: ~a: ~a~%" (cadr p) (car p) (caddr p))) problems)
    (printf "~a entries, ~a errors, ~a warnings~%"
            (length (scbib-entries db)) errors (- (length problems) errors))
    (if (> errors 0) 1 0)))

;; The commands: name, arguments, description, getopt-long grammar and
;; procedure (opt files) -> exit status.
(define commands
  `((import-bibtex "FILE.bib ..." "Convert BibTeX files to a scbib database."
                   (,output-option)
                   ,import-bibtex)
    (export-bibtex "DB ..." "Write the entries of databases (all, or those with the given keys)\n      as BibTeX."
                   (,output-option
                    (key "export the entry KEY (repeatable)" (single-char #\k) (multiple #t)
                         (value (required KEY))))
                   ,export-bibtex)
    (list "DB ..." "List entries: key, year, authors and title."
          ((bibtype "only entries of this type" (value (required TYPE)))
           (author "only entries with this author" (value (required NAME)))
           (year "only entries of this year" (value (required YEAR))))
          ,list-entries)
    (format "DB ..." "Write a bibliography of all entries in a multidoc format and style."
            ((to "output format (default plain)" (single-char #\t) (value (required FORMAT)))
             (style "numeric (the default) or author-year" (single-char #\s) (value (required STYLE)))
             (width "line width (default 80)" (single-char #\w)
                    (value (required N) (predicate ,positive-integer-string?) (transformer ,string->number)))
             ,output-option
             (standalone "write a whole document"))
            ,format-bibliography)
    (check "DB ..." "Report duplicate keys, missing fields and other problems; exit\n      with status 1 if there are errors."
           ()
           ,check)))

(define (command-usage c)
  (match c
    ((name args description grammar proc)
     (string-append "  " (symbol->string name) (if (null? grammar) " " " [OPTION ...] ") args "\n"
                    "      " description "\n"
                    (if (null? grammar)
                        ""
                        (parameterize ((width 26) (indent 5)) (usage grammar)))
                    "\n"))))

(define scbib-usage
  (string-append
   "Usage: scbib COMMAND [OPTION ...] [FILE ...]\n\n"
   "Commands:\n\n"
   (apply string-append (map command-usage commands))
   "  render [MULTIDOC-OPTION ...] FILE.sxml ...\n"
   "      Run multidoc with the scbib citation processor.  Give the database\n"
   "      with -V scbib-db=FILE and the style with -V citation-style=STYLE.\n\n"
   "  help\n"
   "      Show this help.\n\n"
   "A DB is a scbib database (.db), a BibTeX file (.bib), a directory of\n"
   ".db files, or - for a database on standard input.\n"
   "A long option takes its value after =, as in --style=numeric."))

;; [scbib-main args] runs the program on a list of command-line
;; arguments and returns the exit status: 0 on success, 1 on failure
;; (or problems found by check), 2 for bad usage.
(define (scbib-main args)
  (handle-exceptions e
      (begin
        (report-error e)
        (if (and (condition? e) ((condition-predicate 'usage) e)) 2 1))
    (if (null? args)
        (usage-error "no command given; try scbib help")
        (let ((command (car args)) (rest (cdr args)))
          (cond ((assq (string->symbol command) commands)
                 => (lambda (c)
                      (match c
                        ((name args description grammar proc)
                         (receive (opt files) (parse-args rest grammar)
                           (proc opt files))))))
                ((equal? command "render") (multidoc-main (cons "--citations=scbib" rest)))
                ((member command '("help" "-h" "--help")) (display scbib-usage) (newline) 0)
                (else (usage-error "unknown command; try scbib help" command)))))))

)
