#!/bin/sh
#
# The scbib command line.
#
# Converts refs.bib to a scbib database, checks and lists it, writes
# bibliographies in several formats and styles, renders paper.sxml
# with its citations, and writes BibTeX back.  The results go to the
# directory out/.
#
#   sh cli.sh
#
set -e

mkdir -p out

# A BibTeX file becomes a scbib database.  Several files may be given;
# @string macros are expanded and @preamble kept.
scbib import-bibtex -o out/refs.db refs.bib

# Every command that reads a database also reads BibTeX files and
# directories of .db files, so the authority records can come along.
# check reports duplicate keys (errors, exit status 1), missing
# fields, and journals or publishers without a record (warnings).
scbib check out/refs.db authorities.db || true

# list prints key, year, authors and title, optionally selected.
scbib list out/refs.db
scbib list --bibtype=book --year=1994 out/refs.db
scbib list --author=Manber refs.bib

# format writes a bibliography of every entry, in a multidoc format
# and a style.
scbib format -s author-year -w 72 out/refs.db
scbib format -t html -s numeric -o out/bibliography.html --standalone out/refs.db
scbib format -t markdown -o out/bibliography.md out/refs.db

# render runs multidoc with the scbib citation processor.  The
# database and the style are writer options.
scbib render -t html -V scbib-db=out/refs.db -V citation-style=author-year \
      -o out/paper.html paper.sxml
scbib render -t plain -w 72 -V scbib-db=refs.bib paper.sxml

# For LaTeX, the database can instead go to BibTeX: export-bibtex
# writes the .bib file, and multidoc's native citations leave the
# rest to natbib and bibtex.
scbib export-bibtex -o out/paper.bib out/refs.db
multidoc -t latex --citations=native -V latex-citations=natbib -V bibliography=paper \
         -o out/paper.tex paper.sxml

# Chosen entries, written to standard output with -o -.
scbib export-bibtex -o - -k Knuth1984 -k Lamport1994 out/refs.db

ls out
