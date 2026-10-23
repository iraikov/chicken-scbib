; SILex specification of the BibTeX lexer.
;
; The lexer is used by scbib.bibtex, which defines the procedures
; called by the actions.  Text outside entries is a comment and is
; skipped; braced and quoted field values are read by the actions,
; which count nested braces.

space    [ \9\10\12\13]
ident    [^ \9\10\12\13\"#%'(),={}@]

%%

{space}+                  (yycontinue)
"@"{space}*{ident}+       (bib-at yytext yyline yycontinue yygetc yyungetc)
"{"                       (bib-open #\} yyline yycontinue yygetc)
"("                       (bib-open #\) yyline yycontinue yygetc)
"}"                       (bib-close #\} yyline yycontinue)
")"                       (bib-close #\) yyline yycontinue)
\"                        (bib-quoted yyline yycontinue yygetc)
"="                       (bib-token 'EQUALS yyline yycontinue)
"#"                       (bib-token 'HASH yyline yycontinue)
","                       (bib-token 'COMMA yyline yycontinue)
[0-9]+                    (bib-word 'NUMBER yytext yyline yycontinue)
{ident}+                  (bib-word 'IDENT yytext yyline yycontinue)
.                         (bib-word 'OTHER yytext yyline yycontinue)

<<EOF>>                   '*eoi*
<<ERROR>>                 (bib-lex-error yyline yygetc)
