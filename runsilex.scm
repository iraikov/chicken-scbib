;; Runs SILex on the BibTeX lexer specification, writing bibtex.l.scm.

(import silex)

(lex "bibtex.l" "bibtex.l.scm" 'counters 'line)
