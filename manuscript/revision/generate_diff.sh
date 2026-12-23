#!/bin/sh
set -eu

cd "$(dirname "$0")/.."
if ! command -v quarto >/dev/null; then
  PATH="$PATH:/Applications/RStudio.app/Contents/Resources/app/quarto/bin"
fi

quarto render revision/submitted/main.qmd --to pdf
quarto render main.qmd --to pdf

mkdir -p output/revision
latexdiff --graphics-markup=none revision/submitted/main.tex main.tex > output/revision/tracked.tex

# Ignore changes to column widths. Markup before a longtable caption breaks LaTeX.
perl -0777 -pi -e 's/\\DIFaddbegin (\\begin\{longtable\}[^\n]*(?:\n  >[^\n]*)*\n)\\DIFaddend (?=\\caption)/$1/g' output/revision/tracked.tex

# Leave room for both versions of the captions in the marked-up PDF.
perl -pi -e 's/height=\\textheight,keepaspectratio/height=0.55\\textheight,keepaspectratio/' output/revision/tracked.tex

# Both sets of subscripts appear side by side in the transmission ratio.
perl -pi -e 'if (/^\\\[.*household.*community.*\\DIFadd/) { s/^/{\\scriptsize /; s/$/}/ }' output/revision/tracked.tex

latexmk -pdf -halt-on-error -interaction=nonstopmode -outdir=output/revision output/revision/tracked.tex
