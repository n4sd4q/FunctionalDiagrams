"""Writes index.html, the website of FunctionalDiagrams (GitHub Pages serves the main branch:
https://n4sd4q.github.io/FunctionalDiagrams/), from README.md, PacletInfo.wl, CITATION.cff and the PDFs, which state every fact on it.
How the page is made and how it looks is common to the packages: family_site.py, family.css, fonts.css and palette.json are copies of
the files of the hub (https://github.com/n4sd4q/n4sd4q.github.io, design/). The pictures are those of the README, drawn by
make_readme_figure.sh and written into the page, so that they follow its light and its dark theme. Standard library only.

The second page, functions.html, says what each function does: the usage messages of the kernel, in the groups of its comments.

    python3 Development/make_site.py            # writes index.html and functions.html
    python3 Development/make_site.py --check    # exits with 1 if they are not what the sources give
"""
import os

import family_site

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
KERNELS = ["FunctionalDiagrams.wl"]      # the files of the usage messages

if __name__ == "__main__":
    page = family_site.package_page(ROOT, "FunctionalDiagrams", info="PacletInfo.wl", kernels=KERNELS,
                                    typeset=True, one_session=True)
    family_site.write(page, os.path.join(ROOT, "index.html"))
    family_site.write(family_site.functions_page(ROOT, "FunctionalDiagrams", KERNELS), os.path.join(ROOT, "functions.html"))
