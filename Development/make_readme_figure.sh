#!/bin/bash
# Draw the pictures of README.md from the figures of the showcase (run Showcase/make_figures.wl first): the panels
# Documentation/readme_1.svg, readme_2.svg, ... (readme_gallery.tex) and the social preview of the repository,
# Logo/social_preview.png (social_preview.tex, with the panel that readme_gallery.tex gives when \socialpreviewpanel is
# defined; it needs the logo, python3 make_logo.py ../Logo). The formulas of the panels are read from
# ../Showcase/figures/formula_*.tex, and a sum of one order shown on its own, \fig{NAME_m_alone}, is written by
# Showcase/assemble.py. Needs pdflatex, perl and pdftocairo (poppler). Run from any folder.
set -e
cd "$(dirname "$0")"
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT
# The figures used, copied with one unit of length for all of them (the showcase draws them at 0.34 to 0.55 cm), the
# wavy lines and the lines scaled with it, and labels in \footnotesize: diagrams about twice the height of the text.
mkdir "$build/figures"
for name in $(grep -o '\\fig{[^}]*}' readme_gallery.tex | sed 's/\\fig{\(.*\)}/\1/' | sort -u); do
  unit=0.58; case $name in *_3|*_3_alone) unit=0.38 ;; esac      # a whole third order: many diagrams, smaller
  UNIT=$unit perl -pe 'BEGIN { $unit = $ENV{UNIT}; $lines = 1.4; $f = 1 }
    if (/x=([0-9.]+)cm, y=([0-9.]+)cm/) { $f = $unit / $1; s/x=[0-9.]+cm, y=[0-9.]+cm/sprintf("x=%.3fcm, y=%.3fcm", $unit, $unit)/e }
    s/(amplitude|segment length)=([0-9.]+)mm/sprintf("%s=%.3fmm", $1, $2 * $f)/ge;
    s/line width=([0-9.]+)pt/sprintf("line width=%.3fpt", $1 * $lines)/ge;
    s/font=\\(tiny|scriptsize)\b/font=\\footnotesize/g' "../Showcase/figures/$name.tex" > "$build/figures/$name.tex"
done
# typeset JOB DEFINITIONS: readme_gallery.tex with the figures just copied and some definitions of its own
typeset_gallery() {
  pdflatex -interaction=nonstopmode -halt-on-error -output-directory "$build" -jobname "$1" \
    "\def\figdir{$build/figures}$2\input{readme_gallery.tex}" > /dev/null || { tail -20 "$build/$1.log"; exit 1; }
}
typeset_gallery readme_gallery ""
# each panel as SVG; readme_pictures.py makes its ink, its accent and its paper follow the light and the dark theme
pages=$(pdfinfo "$build/readme_gallery.pdf" | awk '/^Pages:/ {print $2}')
for n in $(seq 1 "$pages"); do
  pdftocairo -svg -f "$n" -l "$n" "$build/readme_gallery.pdf" "../Documentation/readme_$n.svg"
done
# the outputs of DiagramPlot (1 and 2) once more, in a narrower page: the website shows them on a phone
typeset_gallery readme_narrow "\def\narrowpanels{}"
for n in 1 2; do
  pdftocairo -svg -f "$n" -l "$n" "$build/readme_narrow.pdf" "../Documentation/readme_${n}_narrow.svg"
done
python3 readme_pictures.py --theme ../Documentation/readme_[0-9]*.svg
echo "Documentation/readme_1.svg ... readme_$pages.svg written"
typeset_gallery social_panel "\def\socialpreviewpanel{}"
pdflatex -interaction=nonstopmode -halt-on-error -output-directory "$build" -jobname social_preview \
  "\def\panelpdf{$build/social_panel.pdf}\input{social_preview.tex}" > /dev/null ||
  { tail -20 "$build/social_preview.log"; exit 1; }
pdftocairo -png -r 144 -singlefile "$build/social_preview.pdf" "$build/social_preview"
mv "$build/social_preview.png" ../Logo/social_preview.png
echo "Logo/social_preview.png written"
