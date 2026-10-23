;; The scbib command-line program; see scbib.cli.

(import scheme (chicken base) (chicken process-context) scbib.cli)

(exit (scbib-main (command-line-arguments)))
