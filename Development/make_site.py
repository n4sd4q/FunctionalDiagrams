"""Writes the website of the package: index.html, the front page, guides/, with the guides, the list of the functions and the search, and manual/
(GitHub Pages serves the main branch). The pages are made by the repository of the common site, https://github.com/n4sd4q/n4sd4q.github.io,
design/layouts/publish.py, which must be in a folder next to this one. The words and the examples of the front page are there, in
design/layouts/content/functionaldiagrams/; the guides are the pages of Documentation/guides/, the manual
is the LaTeX source of its PDF, the functions are the usage messages of the kernel, their examples
those of the manual.

    python3 Development/make_site.py            # writes them
    python3 Development/make_site.py --check    # exits with 1 if they are not what the sources give
"""
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PUBLISH = ROOT.parent / "n4sd4q.github.io" / "design" / "layouts" / "publish.py"

if __name__ == "__main__":
    checking = "--check" in sys.argv
    if not PUBLISH.exists():
        print("the website was not %s: there is no n4sd4q.github.io next to this repository" % ("checked" if checking else "written"))
        sys.exit(0 if checking else 1)
    sys.exit(subprocess.run([sys.executable, PUBLISH, "--check" if checking else "--publish", "functionaldiagrams"]).returncode)
