#!/bin/sh
# Are the PDFs of the package, the manual and the showcase, made from the sources that are here? Beside each PDF there is a
# list of the files that LaTeX read for it, with their checksums, NAME.sources: a source changed afterwards shows here.
#   sh Development/pdf_sources.sh                 checks the PDFs, without LaTeX or Mathematica (GitHub runs it on every push);
#                                                 it exits with 1 if one has to be made again
#   sh ../Development/pdf_sources.sh --record X   in the folder of X.tex, just typeset with pdflatex -recorder: writes X.sources
# A copy of the file of the common repository (github.com/n4sd4q/n4sd4q.github.io, design/): change it there.
export LC_ALL=C
if [ "$1" = --record ]; then
  { sed -n 's/^INPUT //p' "$2.fls" | sed 's|^\./||' | grep -v '^/' | grep -Ev '\.(aux|toc|out|listing)$' | sort -u; echo "$2.pdf"; } |
    while read -r file; do sha256sum "$file"; done > "$2.sources"
  exit
fi
cd "$(dirname "$0")/.." || exit 1
status=0
for pdf in Documentation/*_Manual.pdf Showcase/*_Showcase.pdf; do
  folder=$(dirname "$pdf") name=$(basename "$pdf" .pdf) pdf=$(basename "$pdf")
  if [ -f "$folder/$name.sources" ]; then changed=$(cd "$folder" && sha256sum -c "$name.sources" 2>/dev/null | sed -n 's/: FAILED.*//p')
  else changed="(there is no $folder/$name.sources)"; fi
  if [ -z "$changed" ]; then echo "ok   $folder/$pdf is made from the sources that are here"
  else echo "FAIL $folder/$pdf has to be made again ($folder/build_*.sh): changed since then"; echo "$changed" | sed 's/^/       /'; status=1; fi
done
exit $status
