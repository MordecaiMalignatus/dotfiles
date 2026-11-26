;;; org-pdf-export.el --- Compact LaTeX/PDF export defaults  -*- lexical-binding: t; -*-
;;; Commentary:
;; Replaces org's stock article export (TOC, numbered sections, 1.5in margins,
;; airy lists) with a dense one-column layout tuned for recipes:
;;
;; - LuaLaTeX, so umlauts, °, ½ etc. work without escaping.
;; - A4, 15mm margins, 11pt Libertinus, parskip instead of indentation.
;; - No TOC, no section numbers, a compact title block (title only).
;; - Tight lists via enumitem.  A blank line between list items in the org
;;   source (ingredient groups) becomes a small gap in the PDF instead of
;;   being silently merged into one list.
;;
;; Override per file as usual, e.g. `#+OPTIONS: toc:t' or
;; `#+LATEX_CLASS: article' to get the stock look back.  `#+LANGUAGE: de'
;; switches hyphenation to German.
;;; Code:

(require 'ox-latex)

(defconst az/org-latex-compact-header
  "\\documentclass[11pt,a4paper]{article}
[DEFAULT-PACKAGES]
[PACKAGES]
\\usepackage[AUTO]{babel}
\\usepackage{libertinus}
\\usepackage{microtype}
\\linespread{1.1}
\\usepackage[margin=15mm,footskip=8mm]{geometry}
\\usepackage[parfill]{parskip}
\\usepackage{xurl}
\\hypersetup{hidelinks}
\\urlstyle{same}

%% Lists: no extra vertical space; steps get a hair of air between them.
\\usepackage{enumitem}
\\setlist{nosep,leftmargin=*,labelindent=0.3em}
\\setlist[enumerate]{itemsep=0.25ex}
\\setlist[enumerate,1]{label=\\arabic*.}

%% Headings: small, bold, close to their content.
\\usepackage{titlesec}
\\titleformat{\\section}{\\large\\bfseries}{}{0pt}{}
\\titleformat{\\subsection}{\\normalsize\\bfseries}{}{0pt}{}
\\titleformat{\\subsubsection}{\\normalsize\\itshape}{}{0pt}{}
\\titlespacing*{\\section}{0pt}{1.6ex plus .4ex minus .2ex}{0.5ex}
\\titlespacing*{\\subsection}{0pt}{1.2ex plus .3ex minus .2ex}{0.3ex}
\\titlespacing*{\\subsubsection}{0pt}{1ex plus .2ex}{0.2ex}
\\titleformat{\\paragraph}{\\normalsize\\itshape}{}{0pt}{}
\\titleformat{\\subparagraph}{\\normalsize\\itshape}{}{0pt}{}
\\titlespacing*{\\paragraph}{0pt}{1ex plus .2ex}{0.2ex}
\\titlespacing*{\\subparagraph}{0pt}{1ex plus .2ex}{0.2ex}

%% Title block: just the title, no author/date, no big vertical gap.
\\makeatletter
\\renewcommand{\\maketitle}{{\\noindent\\LARGE\\bfseries\\@title\\par}\\vspace{0.4ex}}
\\makeatother
[EXTRA]"
  "LaTeX preamble for the `az-compact' export class.")

(add-to-list 'org-latex-classes
             `("az-compact" ,az/org-latex-compact-header
               ("\\section*{%s}" . "\\section*{%s}")
               ("\\subsection*{%s}" . "\\subsection*{%s}")
               ("\\subsubsection*{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph*{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph*{%s}" . "\\subparagraph*{%s}")))

(setq org-latex-default-class "az-compact"
      org-latex-compiler "lualatex"
      ;; latexmk reruns as often as needed and picks the engine from
      ;; `org-latex-compiler' via %latex.
      org-latex-pdf-process
      '("latexmk -%latex -interaction=nonstopmode -output-directory=%o %f")
      org-latex-remove-logfiles t
      ;; Global, so it applies to all backends; `#+OPTIONS: toc:t' re-enables.
      org-export-with-toc nil
      ;; Stock is 3: deeper headings (e.g. `**** Ingredients' in a whole-file
      ;; export) would turn into numbered lists instead of headings.
      org-export-headline-levels 5)

(defun az/org-latex-item-group-gap (orig item contents info)
  "Call ORIG on ITEM, CONTENTS and INFO; mark blank-line item groups.
If ITEM is followed by a blank line in the org source and another item
comes after it, append a small vertical gap so that ingredient groups
stay visually separated in the PDF."
  (let ((out (funcall orig item contents info)))
    (if (and (> (or (org-element-property :post-blank item) 0) 0)
             (org-export-get-next-element item info))
        (concat (string-trim-right out) "\n\\vspace{0.5\\baselineskip}\n")
      out)))

(advice-add 'org-latex-item :around #'az/org-latex-item-group-gap)

(provide 'org-pdf-export)
;;; org-pdf-export.el ends here
