;; -*- lexical-binding: t; -*-

(TeX-add-style-hook
 "multiverse"
 (lambda ()
   (TeX-add-to-alist 'LaTeX-provided-class-options
                     '(("sn-jnl" "pdflatex" "sn-mathphys-num")))
   (TeX-add-to-alist 'LaTeX-provided-package-options
                     '(("graphicx" "") ("multirow" "") ("amsmath" "") ("amssymb" "") ("amsfonts" "") ("amsthm" "") ("mathrsfs" "") ("appendix" "title") ("xcolor" "") ("textcomp" "") ("manyfoot" "") ("booktabs" "") ("algorithm" "") ("algorithmicx" "") ("algpseudocode" "") ("listings" "") ("hyperref" "")))
   (add-to-list 'LaTeX-verbatim-environments-local "lstlisting")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "href")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "hyperimage")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "hyperbaseurl")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "nolinkurl")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "url")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "path")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "lstinline")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "hyperref")
   (add-to-list 'LaTeX-verbatim-macros-with-delims-local "path")
   (add-to-list 'LaTeX-verbatim-macros-with-delims-local "lstinline")
   (TeX-run-style-hooks
    "latex2e"
    "sn-jnl"
    "sn-jnl10"
    "graphicx"
    "multirow"
    "amsmath"
    "amssymb"
    "amsfonts"
    "amsthm"
    "mathrsfs"
    "appendix"
    "xcolor"
    "textcomp"
    "manyfoot"
    "booktabs"
    "algorithm"
    "algorithmicx"
    "algpseudocode"
    "listings"
    "hyperref")
   (TeX-add-symbols
    '("paul" 1)
    '("david" 1))
   (LaTeX-add-labels
    "sec:intro"
    "sec:framework"
    "eq:outcome_equation"
    "eq:treatment_effect"
    "eq:test"
    "sec:evalues"
    "def:evariable"
    "ssec:define_evariables"
    "eq:univ_evalue_mixture"
    "eq:uip"
    "eq:calibrator1"
    "ssec:fdr_control"
    "sec:simulation"
    "ssec:simstudy_evalues"
    "fig:simlogreg"
    "tabtype1logreg"
    "fig:simlinreg"
    "tabtimereg"
    "ssec:simulation_multiverse"
    "fig:sim_multiverse_power"
    "fig:sim_multiverse_logevid"
    "sec:teenager"
    "tab:missings"
    "fig:exp.mcs"
    "tab:mcs_evalues"
    "ssec:teenager_multiplicity"
    "ssec:teenager_combining"
    "tab:mcs_overalltest"
    "sec:discussion")
   (LaTeX-add-bibliographies
    "../references")
   (LaTeX-add-amsthm-newtheorems
    "theorem"
    "proposition"
    "example"
    "remark"
    "definition"))
 :latex)

