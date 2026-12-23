"""family_site.py -- what the websites of the packages and of the hub have in common.

Every site is one page, index.html, written by a script of its repository (Development/make_site.py in a package,
design/make_hub.py in the hub) from its README and from the other files that state its facts. Here are the parts that are the
same everywhere: the stylesheet in the colour of the package, the Markdown that the READMEs use, the formulas, the cells of a
notebook, the frame of the page.

This file, family.css, fonts.css and palette.json live in the hub (github.com/n4sd4q/n4sd4q.github.io, design/), and each
package keeps a copy of the four in Development/: change them there, then copy them with design/copy_to_packages.sh.
Standard library only; pdflatex and pdftocairo are needed only by a page with formulas.
"""
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import tempfile
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
HUB = "https://n4sd4q.github.io/"
OWNER = "https://github.com/n4sd4q"


def fail(message):
    sys.exit("%s: %s" % (os.path.basename(sys.argv[0]), message))


def esc(text):
    return html.escape(text, quote=True)


def one_line(text):
    return re.sub(r"\s+", " ", text).strip()


def need(pattern, text, what, flags=re.S):
    """The match of a pattern that a source must have; the script stops with a message if the source has changed."""
    m = re.search(pattern, text, flags)
    if not m:
        fail("cannot find %s in the sources" % what)
    return m


def long_date(iso):
    """2026-11-12 -> 12 November 2026"""
    months = "January February March April May June July August September October November December".split()
    year, month, day = iso.split("-")
    return "%d %s %s" % (int(day), months[int(month) - 1], year)


# ------------------------------------------------------------------------------------------------ the stylesheet
def stylesheet(package):
    """fonts.css and family.css, with the colour of the package written in the marked places: its accent on light pages, its
    light tint on dark ones (palette.json)."""
    def read(name):
        with open(os.path.join(HERE, name), encoding="utf-8") as fh:
            return fh.read()

    palette = json.loads(read("palette.json"))
    colours = next(c for c in palette[package] if c["label"] == palette["chosen"][package])
    css = read("family.css").replace("/*ACCENT-LIGHT*/", "--accent: %s;" % colours["accent"])
    css = css.replace("/*ACCENT-DARK*/", "--accent: %s;" % colours["tint"])
    # the dark colours are written once, under data-theme="dark", and copied for the readers whose system is dark
    dark = need(r':root\[data-theme="dark"\] \{(.*?)\n\}', css, "the dark colours").group(1)
    css = css.replace("/*DARK-COPY*/", " ".join(line.strip() for line in dark.strip().splitlines()))
    return read("fonts.css") + css, colours


def mark(white_logo):
    """The logo as one flat drawing in the colour of the page, from its white version: what is white there takes the colour,
    the element in the light tint a lighter shade of it (.tint in family.css)."""
    svg = re.sub(r"<title>.*?</title>\s*", "", white_logo, flags=re.S)
    svg = re.sub(r'(<svg[^>]*?) width="[^"]*" height="[^"]*"', r'\1', svg, count=1)
    svg = svg.replace("#ffffff", "currentColor").replace('"white"', '"currentColor"')
    svg = re.sub(r'<(path|line|circle)\b([^>]*"#[0-9A-Fa-f]{6}"[^>]*)/>',
                 lambda m: '<%s class="tint"%s/>' % (m.group(1), re.sub(r"#[0-9A-Fa-f]{6}", "currentColor", m.group(2))), svg)
    return re.sub(r">\s+<", "><", svg.strip()).replace("<svg", '<svg class="mark" aria-hidden="true" focusable="false"', 1)


# ------------------------------------------------------------------------------------------------ formulas
class Formulas:
    """The formulas of a page, typeset in one run of pdflatex, one page each, and written as SVG in the colour of the text, so
    that they read on light and dark pages. The page is written with a placeholder for each; fill puts the drawings in."""
    PREAMBLE = (r"\documentclass{article}\usepackage[T1]{fontenc}\usepackage[sc]{mathpazo}\usepackage{amsmath,amssymb,bm}"
                r"\hoffset=-1in\voffset=-1in\topskip=0pt\begin{document}")
    # em per point: a formula in the text has the size of the text around it (10 pt = 1 em), a displayed one is a little larger
    INLINE, DISPLAY = 0.1, 0.11
    TEXT = 18                   # px, the size of the text of the page (family.css)

    def __init__(self):
        self.items = {}         # key -> (LaTeX, displayed or not)

    def add(self, tex, display):
        key = "m" + hashlib.sha1((("D" if display else "T") + tex).encode()).hexdigest()[:8]
        self.items[key] = (tex, display)
        return "\0%s\0" % key

    def fill(self, page):
        drawings, axes = self.render() if self.items else ({}, {})
        page = re.sub("\0(m[0-9a-f]{8})\0", lambda m: drawings[m.group(1)], page)
        return re.sub("\0axis (m[0-9a-f]{8})\0", lambda m: "%.0fpx" % axes[m.group(1)], page)

    def render(self):
        """The drawings, and the distance of the axis of each formula (where a minus sign is) from its top, in px of the page."""
        out, axes, keys = {}, {}, list(self.items)
        with tempfile.TemporaryDirectory() as tmp:
            body = []
            for k, key in enumerate(keys):
                tex, display = self.items[key]
                # the page has the size of the formula, with 1 pt around it; its dimensions go to the log
                body.append(r"\setbox0=\hbox{$%s %s$}\pdfpagewidth=\dimexpr\wd0+2pt\relax\pdfpageheight=\dimexpr\ht0+\dp0+2pt\relax"
                            r"\immediate\write16{DIM %d \the\wd0 x\the\ht0 x\the\dp0}"
                            r"\shipout\vbox{\kern1pt\hbox{\kern1pt\box0\kern1pt}\kern1pt}"
                            % (r"\displaystyle" if display else r"\textstyle", tex, k))
            with open(os.path.join(tmp, "f.tex"), "w", encoding="utf-8") as fh:
                fh.write(self.PREAMBLE + "\n" + "\n".join(body) + "\n\\end{document}\n")
            run = subprocess.run(["pdflatex", "-interaction=nonstopmode", "-halt-on-error", "f.tex"], cwd=tmp, capture_output=True, text=True)
            if run.returncode:
                fail("pdflatex failed on the formulas:\n" + run.stdout[-1500:])
            sizes = {int(m.group(1)): [float(x) for x in m.groups()[1:]] for m in
                     re.finditer(r"DIM (\d+) ([\d.]+)ptx([\d.]+)ptx([\d.]+)pt", run.stdout)}
            for k, key in enumerate(keys):
                tex, display = self.items[key]
                file = os.path.join(tmp, "f%d.svg" % k)
                subprocess.run(["pdftocairo", "-svg", "-f", str(k + 1), "-l", str(k + 1), os.path.join(tmp, "f.pdf"), file], check=True)
                width, height, depth = sizes[k]
                em = self.DISPLAY if display else self.INLINE
                with open(file, encoding="utf-8") as fh:
                    svg = own_ids(ink(fh.read()), key)
                out[key] = re.sub(r'<svg ([^>]*?)width="[^"]*" height="[^"]*"',
                                  lambda m: '<svg %swidth="%.3fem" height="%.3fem" role="img" aria-label="%s" style="vertical-align: %.3fem; margin: 0 %.2fem"'
                                  % (m.group(1), (width + 2) * em, (height + depth + 2) * em, esc(tex), -(depth + 1) * em, -em), svg, count=1).strip()
                axes[key] = (height + 1 - 2.5) * em * self.TEXT
        return out, axes


def ink(svg):
    """An SVG written by pdftocairo without its XML header, its black turned into the colour of the text."""
    svg = compact(svg[svg.index("<svg"):])
    return re.sub(r'(fill|stroke)="rgb\(0%, ?0%, ?0%\)"', r'\1="currentColor"', svg)


def compact(svg):
    """The same drawing in fewer characters: coordinates to a hundredth of a point, and without the attributes that say again what
    is the rule. pdftocairo writes one of them on every line, the limit of the mitres: here the whole drawing states it."""
    def path(m):
        d = re.sub(r"-?\d+\.\d+", lambda n: ("%.2f" % float(n.group(0))).rstrip("0").rstrip("."), m.group(1))
        return ' d="%s"' % re.sub(r" ?([A-Za-z]) ?", r"\1", re.sub(r"\s+", " ", d)).replace(" -", "-").strip()

    svg = re.sub(r'\sd="([^"]*)"', path, svg)
    svg = re.sub(r'\s(?:(?:fill|stroke)-opacity="1"|stroke-linecap="butt"|stroke-linejoin="miter"|fill-rule="nonzero")', "", svg)
    if ' stroke-miterlimit="10"' in svg:
        svg = svg.replace(' stroke-miterlimit="10"', "").replace("<svg", '<svg stroke-miterlimit="10"', 1)
    return svg


def own_ids(svg, prefix):
    """The ids of an SVG with a prefix, so that they do not meet those of the others in the same page."""
    return re.sub(r'(\bid="|href="#|url\(#)([^"\)]+)', lambda m: m.group(1) + prefix + "-" + m.group(2), svg)


def drawing(svg, name, alt, width=None, css=""):
    """An SVG of the repository written into the page, its ink in the colour of the text: without its own style and size, as wide
    as asked (px) and never wider than its place."""
    svg = own_ids(re.sub(r"<style>.*?</style>\s*", "", ink(svg), flags=re.S), re.sub(r"\W", "-", name))
    svg = re.sub(r'(<svg[^>]*?) width="[^"]*" height="[^"]*"', r"\1", svg, count=1)
    style = "display: block; width: %s; max-width: 100%%; height: auto; %s" % ("%dpx" % width if width else "100%", css)
    return svg.replace("<svg", '<svg role="img" aria-label="%s" style="%s"' % (esc(alt), style.strip()), 1).strip()


# ------------------------------------------------------------------------------------------------ Markdown
class Readme:
    """A README: its head (what comes before the first section) and its sections."""

    def __init__(self, path):
        with open(path, encoding="utf-8") as fh:
            self.text = fh.read()
        self.head = re.split(r"^## ", self.text, maxsplit=1, flags=re.M)[0]

    def section(self, title):
        return need(r"^## %s[ \t]*\n(.*?)(?=^## |\Z)" % re.escape(title), self.text, 'the section "%s" of the README' % title, re.S | re.M).group(1)


def blocks(text):
    """The blocks of a piece of Markdown, in their order: ("p", text), ("code", language, text), ("math", LaTeX), ("list", items),
    ("heading", text), ("html", text). The folded parts (<details>) are left out: they are the reference, and the page has the manual for that."""
    text = re.sub(r"<details>.*?</details>", "", text, flags=re.S)
    out, lines, i = [], text.split("\n"), 0
    while i < len(lines):
        line = lines[i]
        fence = re.match(r"^```\s*(\w*)\s*$", line)
        j = i + 1
        if not line.strip():
            i += 1
            continue
        if fence:
            while not lines[j].startswith("```"):
                j += 1
            body, language = "\n".join(lines[i + 1:j]), fence.group(1)
            out.append(("math", one_line(body)) if language == "math" else ("code", language, body))
            i = j + 1
            continue
        if line.startswith("$$"):
            j = i
            while not (lines[j].rstrip().endswith("$$") and (j > i or len(lines[j].strip()) > 2)):
                j += 1
            out.append(("math", from_github(" ".join(lines[i:j + 1]).strip()[2:-2])))
            i = j + 1
            continue
        if re.match(r"#+ ", line):
            out.append(("heading", line.lstrip("# ").strip()))
            i += 1
            continue
        # a paragraph, a list or a piece of HTML goes on until an empty line or a fence
        while j < len(lines) and lines[j].strip() and not lines[j].startswith("```"):
            j += 1
        chunk = lines[i:j]
        if line.startswith("- "):
            items = []
            for l in chunk:
                if l.startswith("- "):
                    items.append(l[2:].strip())
                else:
                    items[-1] += " " + l.strip()
            out.append(("list", items))
        elif line.lstrip().startswith("<") and not re.match(r"<(code|i|b|sub|sup)\b", line.lstrip()):
            out.append(("html", "\n".join(chunk)))
        else:
            out.append(("p", " ".join(l.strip() for l in chunk)))
        i = j
    return out


def from_github(tex):
    """A formula as GitHub needs it written in a README, whose Markdown runs before MathJax, back to plain LaTeX."""
    for github, latex in (("^{\\ast}", "^*"), ("\\\\{", "\\{"), ("\\\\}", "\\}"), ("\\thinspace ", "\\,")):
        tex = tex.replace(github, latex)
    return tex


class Links:
    """Where a link of the README leads on the site: to the files that GitHub Pages serves next to the page, to the sections of the
    page that a README anchor names, to GitHub for the sources."""
    SERVED = (".pdf", ".html", ".svg", ".png", ".mp4", ".webp", ".nb")

    def __init__(self, repo, site, anchors=()):
        self.repo, self.site, self.anchors = repo, site, dict(anchors)

    def __call__(self, target):
        if target.startswith(self.site) and target != self.site:
            return target[len(self.site):]
        if target.startswith("#"):
            return "#" + self.anchors[target[1:]] if target[1:] in self.anchors else self.repo + target
        if re.match(r"[a-z]+:", target) or target.partition("#")[0].lower().endswith(self.SERVED):
            return target
        folder = "." not in os.path.basename(target) and target.upper() != target     # Tests, but not LICENSE or NOTICE
        return "%s/%s/main/%s" % (self.repo, "tree" if folder else "blob", target)


# the superscripts and subscripts of Unicode, which the typeface of the pages does not have
RAISED = dict(zip("⁰¹²³⁴⁵⁶⁷⁸⁹", "0123456789"))
LOWERED = dict(zip("₀₁₂₃₄₅₆₇₈₉", "0123456789"))


def typographic(text):
    """A text (not code) as a printed page has it: curved apostrophes and quotation marks, a number like 853 776 on one line."""
    text = re.sub(r"(?<=\w)'", "’", re.sub(r'"([^"]*)"', r"“\1”", text))
    return re.sub(r"(?<=\d) (?=\d{3}\b)", "\u00a0", text)


def inline(md, link, formulas=None):
    """The Markdown of one paragraph as HTML: code, links, bold, italics, $formulas$ and the HTML tags it has."""
    held = []

    def hold(piece):
        held.append(piece)
        return "\1%d\1" % (len(held) - 1)

    def code(m):
        body = m.group(2)
        return hold("<code>%s</code>" % esc(body.strip() if body.startswith(" ") and body.endswith(" ") else body))

    text = re.sub(r"(`+)(.+?)(?<!`)\1(?!`)", code, one_line(md))
    if formulas is not None:
        # a formula stays on the line of the parenthesis before it and of the punctuation after it
        text = re.sub(r"(\(?)\$([^$]+)\$([,.;:)]*)", lambda m: hold('<span class="keep">%s%s%s</span>' % (
            m.group(1), formulas.add(from_github(m.group(2)), False), m.group(3))), text)
    text = re.sub(r"</?[A-Za-z][^>]*>", lambda m: hold(m.group(0)), text)
    text = re.sub(r"&(?![A-Za-z]+;|#\d+;)", "&amp;", typographic(text)).replace("<", "&lt;").replace(">", "&gt;")
    text = re.sub(r"\[([^\]]+)\]\(([^)\s]+)\)", lambda m: hold('<a href="%s">' % esc(link(m.group(2)))) + m.group(1) + hold("</a>"), text)
    text = re.sub("[%s]+" % "".join(RAISED), lambda m: "<sup>%s</sup>" % "".join(RAISED[c] for c in m.group(0)), text)
    text = re.sub("[%s]+" % "".join(LOWERED), lambda m: "<sub>%s</sub>" % "".join(LOWERED[c] for c in m.group(0)), text)
    text = re.sub(r"\*\*(.+?)\*\*", r"<strong>\1</strong>", text)
    text = re.sub(r"(?<![\w*])\*(?!\s)(.+?)(?<!\s)\*(?![\w*])", r"<em>\1</em>", text)
    while "\1" in text:
        text = re.sub("\1(\\d+)\1", lambda m: held[int(m.group(1))], text)
    return text


def image_of(chunk):
    """The src, the alt text and the width of the <img> of a piece of HTML."""
    tag = need(r"<img\b[^>]*>", chunk, "a picture of the README").group(0)
    get = lambda key: (re.search(r'\s%s="([^"]*)"' % key, tag, re.S) or [None, ""])[1]
    return get("src"), one_line(html.unescape(get("alt"))), int(get("width") or 0)


# ------------------------------------------------------------------------------------------------ code
NAME = r"\$?[A-Za-z][A-Za-z0-9]*"
TOKEN = re.compile(r'\(\*.*?\*\)|"(?:[^"\\]|\\.)*"|' + NAME, re.S)


USAGE = re.compile(r'^(?:\w+`)*(%s)::usage\s*=\s*"((?:[^"\\]|\\.)*)"|^\(\* -{10,} (.+?) \*\)$' % NAME, re.M | re.S)


def usage_names(*sources):
    """The names of a package: those with a usage message in its sources."""
    return {m.group(1) for text in sources for m in USAGE.finditer(text) if m.group(1)}


def highlight(code, names):
    """Wolfram Language as HTML, with the names of the package, the comments and the strings marked; `names` may be a dictionary of the
    pages that describe them, and the names are then links."""
    def token(m):
        t = m.group(0)
        kind = "comment" if t.startswith("(*") else "string" if t.startswith('"') else "fn" if t in names else None
        if kind == "fn" and isinstance(names, dict):
            return '\2<a class="fn" href="%s">%s</a>\2' % (names[t], esc(t))
        return '\2<span class="%s">%s</span>\2' % (kind, esc(t)) if kind else t

    parts = TOKEN.sub(token, code).split("\2")
    return "".join(p if k % 2 else html.escape(p, quote=False) for k, p in enumerate(parts))


def expressions(code):
    """The number of expressions of a cell: a notebook numbers each line that ends one (In[n]:= is the number of the first,
    Out[n]= that of the one that gives the output)."""
    flat = re.sub(r'\(\*.*?\*\)', "", code, flags=re.S)
    flat = re.sub(r'"(?:[^"\\]|\\.)*"', "0", flat, flags=re.S)
    count = depth = 0
    for line in flat.split("\n"):
        depth += sum(line.count(b) for b in "[({") - sum(line.count(b) for b in "])}")
        # a line that ends with a binary operator goes on in the next one
        if depth == 0 and line.strip() and not re.search(r"(?:[-+*/^=,~|<>:]|&&)$", line.strip()):
            count += 1
    return count


class Notebook:
    """A session: its cells, numbered as Mathematica numbers them."""

    def __init__(self, names):
        self.names, self.line = names, 1

    def cell(self, code, output=None, outputs=1, axis=None):
        """An input and, if it has one, its output (HTML); `outputs` is how many of its expressions give one. The label of the
        output is on the axis of a formula, at the given height of a drawing (axis, a CSS length), else on the first line."""
        first, last = self.line, self.line + expressions(code) - 1
        self.line = last + 1
        out = ('<div class="in"><span class="label">In[%d]:=</span><pre><code>%s</code></pre></div>' % (first, highlight(code, self.names)))
        if output is None:
            return '<div class="cell">%s</div>' % out
        label = "Out[%d]=" % last if outputs == 1 else "Out[%d–%d]=" % (last - outputs + 1, last)
        if re.fullmatch("\0m[0-9a-f]{8}\0", output):
            axis = "\0axis " + output[1:]
        out += '<div class="out"%s><span class="label">%s</span><div class="result">%s</div></div>' % (
            ' style="--axis: %s"' % axis if axis else "", label, output)
        return '<div class="cell evaluated">%s</div>' % out


class Copyable:
    """Lines of code with a button that copies them."""

    def __init__(self, names):
        self.names, self.count = names, 0

    def __call__(self, code, what="the code"):
        self.count += 1
        text = re.sub(r"https?://[^&\s<]+", lambda m: re.sub(r"(?<=[^/:]/)", "<wbr>", m.group(0)), highlight(code, self.names))
        kind = ' class="address"' if "<wbr>" in text and "\n" not in code else ""
        return ('<div class="copyable"><pre' + kind + '><code id="copy-%d">%s</code></pre><button class="copy" type="button" data-copy="copy-%d" '
                'aria-label="Copy %s">Copy</button></div>' % (self.count, text, self.count, esc(what)))


def rows(items, kind=""):
    """Rows separated by thin rules: (name, what it is) or (name, what it is, a note on the right)."""
    cells = lambda item: '<span class="term">%s</span><span class="what">%s</span>%s' % (
        item[0], item[1], '<span class="kind">%s</span>' % item[2] if len(item) > 2 else "")
    return '<ul class="rows%s">%s</ul>' % (" " + kind if kind else "", "".join("<li>%s</li>" % cells(i) for i in items))


# ------------------------------------------------------------------------------------------------ the page
MOON = ('<svg class="moon" viewBox="0 0 24 24" aria-hidden="true" focusable="false"><path d="M20.5 14.2A8.5 8.5 0 0 1 9.8 3.5a8.5 8.5 0 1 0 10.7 10.7z" '
        'fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"/></svg>')
SUN = ('<svg class="sun" viewBox="0 0 24 24" aria-hidden="true" focusable="false"><g fill="none" stroke="currentColor" stroke-width="1.5" '
       'stroke-linecap="round"><circle cx="12" cy="12" r="4.2"/><path d="M12 2.5v2.2M12 19.3v2.2M2.5 12h2.2M19.3 12h2.2M5.3 5.3l1.6 1.6M17.1 '
       '17.1l1.6 1.6M5.3 18.7l1.6-1.6M17.1 6.9l1.6-1.6"/></g></svg>')

# the choice between the light and the dark page is kept, for all the sites of the family (they share the address of the hub)
THEME_FIRST = """try { var t = localStorage.getItem('n4sd4q.theme'); if (t === 'light' || t === 'dark') document.documentElement.setAttribute('data-theme', t); } catch (e) {}"""

SCRIPT = """(function () {
  // the light and the dark page
  var root = document.documentElement, button = document.getElementById('theme'), system = matchMedia('(prefers-color-scheme: dark)');
  function dark() { var t = root.getAttribute('data-theme'); return t ? t === 'dark' : system.matches; }
  function label() { button.setAttribute('aria-label', dark() ? 'Switch to the light page' : 'Switch to the dark page'); }
  button.addEventListener('click', function () {
    var next = dark() ? 'light' : 'dark';
    root.setAttribute('data-theme', next);
    try { localStorage.setItem('n4sd4q.theme', next); } catch (e) {}
    label();
  });
  system.addEventListener('change', label);
  label();

  // the video starts, muted, when most of it is in view, and stops when it is not; it does not start by itself for a reader who
  // asks for reduced motion, nor again once it has been stopped by hand or has come to its end
  var film = document.getElementById('demo');
  if (film && 'IntersectionObserver' in window && !matchMedia('(prefers-reduced-motion: reduce)').matches) {
    var ours = false, left = true;
    film.addEventListener('pause', function () { if (!ours) left = false; ours = false; });
    new IntersectionObserver(function (entries) {
      var seen = entries[entries.length - 1].intersectionRatio >= 0.6;
      if (seen && left && film.paused && !film.ended) { var started = film.play(); if (started) started.catch(function () {}); }
      if (!seen && !film.paused) { ours = true; film.pause(); }
    }, { threshold: [0, 0.6] }).observe(film);
  }

  // the buttons that copy
  var status = document.getElementById('copy-status');
  document.querySelectorAll('.copy').forEach(function (copy) {
    copy.addEventListener('click', function () {
      function done(ok) {
        copy.classList.toggle('done', ok);
        copy.textContent = ok ? 'Copied' : 'Select it';
        status.textContent = ok ? 'Copied to the clipboard' : 'Could not copy: select the text and copy it';
        clearTimeout(copy.timer);
        copy.timer = setTimeout(function () { copy.classList.remove('done'); copy.textContent = 'Copy'; status.textContent = ''; }, 2000);
      }
      var text = document.getElementById(copy.getAttribute('data-copy')).textContent;
      if (navigator.clipboard) navigator.clipboard.writeText(text).then(function () { done(true); }, function () { done(false); });
      else done(false);
    });
  });
})();"""


def film(poster, caption):
    """The demo video of the package, with its caption."""
    return ('<figure class="film"><video id="demo" muted playsinline controls preload="metadata" width="1920" height="1080" poster="%s" '
            'aria-label="The demo video"><source src="Media/demo.mp4" type="video/mp4"><a href="Media/demo.mp4">The demo video (MP4)</a></video>'
            '<figcaption>%s</figcaption></figure>' % (esc(poster), caption))


def top(sections, away):
    """The top of the page: its sections, the other places, the button of the theme."""
    items = lambda links: "".join('<li><a href="%s">%s</a></li>' % (esc(url), esc(text)) for text, url in links)
    return ('<header class="top"><nav aria-label="Sections"><ul>%s</ul></nav><ul class="away">%s</ul>'
            '<button class="theme" id="theme" type="button" aria-label="Switch between the light and the dark page">%s%s</button></header>'
            % (items(sections), items(away), MOON, SUN))


def package_top(repo, gallery, home=""):
    """The top of the pages of a package; `home` is the address of its first page, from the others."""
    places = [("What it does", "#what"), ("Example", "#example"), ("Gallery", "#gallery"), ("Functions", "functions.html"),
              ("Install", "#install"), ("Documentation", "#docs"), ("Cite", "#cite")]
    return top([(text, url if url[0] != "#" else home + url) for text, url in places if gallery or url != "#gallery"],
               [("All packages", HUB), ("GitHub", repo)])


def title(name, white_logo):
    """The name of the package, with its mark in the margin."""
    return '<h1>%s%s</h1>' % (mark(white_logo), esc(name))


def page(title, description, address, icon, css, colours, body, comment, head=""):
    """The whole page: what a browser and a search engine need, the style, the body, the script."""
    return f"""<!doctype html>
<!-- {comment} -->
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{esc(title)}</title>
<meta name="description" content="{esc(description)}">
<link rel="canonical" href="{address}">
<link rel="icon" href="{icon}" type="image/svg+xml">
<meta name="color-scheme" content="light dark">
<meta property="og:type" content="website"><meta property="og:title" content="{esc(title)}">
<meta property="og:description" content="{esc(description)}"><meta property="og:url" content="{address}">
{head}<script>{THEME_FIRST}</script>
<style>
{css}</style>
</head>
<body id="top">
<a class="skip" href="#main">Skip to the content</a>
<div class="page">
{body}
</div>
<p class="sr-only" id="copy-status" aria-live="polite"></p>
<script>
{SCRIPT}
</script>
</body>
</html>
"""


def icon_link(root, *path):
    """The address of the icon with a hash of the file, so that a browser, which keeps an icon for long, asks for it again when
    the logo changes."""
    with open(os.path.join(root, *path), "rb") as fh:
        return "/".join(path) + "?v=" + hashlib.sha1(fh.read()).hexdigest()[:8]


def pdf_pages(path):
    """The number of pages of a PDF: the /Count of its root /Pages object, also inside a compressed stream of objects."""
    with open(path, "rb") as fh:
        data = fh.read()
    texts = [data]
    for m in re.finditer(rb"stream\r?\n", data):
        try:
            texts.append(zlib.decompressobj().decompress(data[m.end():data.find(b"endstream", m.end())]))
        except zlib.error:
            pass
    counts = set()
    for text in texts:
        for d in re.finditer(rb"<<((?:(?!<<|>>).|<<(?:(?!>>).)*>>)*?)>>", text, re.S):
            count = re.search(rb"/Count\s+(\d+)", d.group(1))
            if count and re.search(rb"/Type\s*/Pages\b", d.group(1)) and not re.search(rb"/Parent\b", d.group(1)):
                counts.add(int(count.group(1)))
    if len(counts) != 1:
        fail("cannot read the number of pages of " + path)
    return counts.pop()


def write(page_text, target):
    """Writes the page, or with --check compares it with the one there: a script exits with 1 if it is not up to date."""
    if "--check" in sys.argv:
        current = open(target, encoding="utf-8").read() if os.path.exists(target) else ""
        if current != page_text:
            fail("%s is not up to date: run this script" % os.path.basename(target))
        print("%s is up to date" % os.path.basename(target))
        return
    with open(target, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(page_text)
    print("written %s (%d kB)" % (os.path.basename(target), len(page_text.encode()) // 1024))


# ------------------------------------------------------------------------------------------------ the page of a package
def picture(root, chunk):
    """A picture of the README written into the page (readme_pictures.py draws them from the code): its ink and its accent take the
    colours of the page, and a drawing with colours of its own lies on a light card when the page is dark. NAME_narrow.svg, if
    there is one, is the same picture for a narrow window."""
    src, alt, width = image_of(chunk)
    path = os.path.join(root, *src.split("/"))
    if not src.endswith(".svg"):
        return '<img src="%s" width="%d" alt="%s">' % (esc(src), width, esc(alt))
    with open(path, encoding="utf-8") as fh:
        svg = fh.read()
    whole = drawing(svg, src, alt, width)
    if "background: #fff" in svg:
        whole = whole.replace("<svg ", '<svg class="card" ', 1).replace('fill="rgb(100%, 100%, 100%)"', 'class="card-fill"')
    narrow = path.replace(".svg", "_narrow.svg")
    if not os.path.exists(narrow):
        return whole
    size = lambda svg: float(need(r'viewBox="[\d.]+ [\d.]+ ([\d.]+) ', svg, "the size of " + src).group(1))
    with open(narrow, encoding="utf-8") as fh:
        slim = fh.read()
    return '<div class="wide">%s</div><div class="narrow" aria-hidden="true">%s</div>' % (       # at the same scale, if there is room
        whole, drawing(slim, src + "-narrow", alt, width * size(slim) / size(svg)))


def first_line(root, chunk):
    """Where the first line of text of a picture typeset by TeX is, as a fraction of its height: the label of an output stands there."""
    with open(os.path.join(root, *image_of(chunk)[0].split("/")), encoding="utf-8") as fh:
        svg = fh.read()
    height = float(need(r'viewBox="[\d.]+ [\d.]+ [\d.]+ ([\d.]+)"', svg, "the height of a picture").group(1))
    baseline = float(need(r'<use [^>]*\by="([\d.]+)"', svg, "the text of a picture").group(1))
    return "%.1f%%" % (100 * (baseline - 2.5) / height)


def session(items, notebook, link, formulas, root, typeset=False):
    """Paragraphs, and code blocks each with what the README shows after it (a formula, a text, a picture), as cells of a notebook.
    With `typeset`, the pictures are lines typeset by TeX, and the label of an output stands on the first one."""
    out, k = [], 0
    while k < len(items):
        kind = items[k][0]
        if kind == "code":
            after = items[k + 1] if k + 1 < len(items) else ("",)
            result = (formulas.add(after[1], True) if after[0] == "math" else
                      "<pre>%s</pre>" % esc(after[2]) if after[:2] == ("code", "text") else
                      picture(root, after[1]) if after[0] == "html" and "<img" in after[1] else None)
            axis = first_line(root, after[1]) if typeset and after[0] == "html" and result else None
            out.append(notebook.cell(items[k][2], result, axis=axis))
            k += 1 if result is None else 2
            continue
        if kind == "p":
            out.append("<p>%s</p>" % inline(items[k][1], link, formulas))
        elif kind == "html" and "<img" in items[k][1]:
            out.append('<div class="plate">%s</div>' % picture(root, items[k][1]))
        k += 1
    return "\n".join(out)


def package_page(root, name, info, kernels, axis=None, typeset=False, one_session=False):
    """The website of a package, from the sources of every fact on it: README.md (the opening with its example, what it does, the
    first example, the gallery if there is one, installation, the documents, checks, related software), the PacletInfo.wl at `info`
    (version, requirement, license), CITATION.cff (date, how to cite) and the PDFs (pages). `kernels` are the files of the usage
    messages, whose names are the functions of the package in the code; `axis` is the height of the label of the opening's result,
    when it is a formula; `typeset`: the pictures are lines typeset by TeX, with the label of an output on the first one; with
    `one_session` the first example goes on with the session of the opening."""
    def read(*path):
        with open(os.path.join(root, *path), encoding="utf-8") as fh:
            return fh.read()

    repo, site = "%s/%s" % (OWNER, name), HUB + name + "/"
    showcase, manual = "Showcase/%s_Showcase.pdf" % name, "Documentation/%s_Manual.pdf" % name
    readme, paclet, cff = Readme(os.path.join(root, "README.md")), read(info), read("CITATION.cff")
    link, formulas = Links(repo, site, {"installation": "install"}), Formulas()
    names = {n: "functions.html#" + n for n in usage_names(*map(read, kernels))}
    copyable = Copyable(names)
    css, colours = stylesheet(name)

    # the facts
    version = need(r'"Version" -> "([^"]+)"', paclet, "the version").group(1)
    requirement = need(r'"WolframVersion" -> "([\d.]+)\+"', paclet, "the Wolfram version").group(1)
    license_ = need(r'"License" -> "([^"]+)"', paclet, "the license").group(1)
    date = need(r"date-released: \"?([\d-]+)", cff, "the release date").group(1)
    tests = need(r"RunTests\.wls?`, (\d+) tests\)", readme.section("Checks"), "the number of tests").group(1)
    pages = {pdf: pdf_pages(os.path.join(root, pdf)) for pdf in (showcase, manual)}

    # the opening of the README: the sentence that says what the package is, an example with its result, the demo
    head = blocks(readme.head)
    tagline, about = need(r"^(.+?): (.+?)\.?$", next(b[1] for b in head if b[0] == "p"), "the first sentence").groups()
    k = next(k for k, b in enumerate(head) if b[0] == "code")
    opening = Notebook(names)
    plots = len(re.findall(r"^DiagramPlot\[", head[k][2], re.M)) or 1       # each gives an output
    cells = opening.cell('Needs["%s`"]' % name) + opening.cell(head[k][2], picture(root, head[k + 1][1]), plots,
                                                                     first_line(root, head[k + 1][1]) if typeset else axis)
    note, lead = [b[1] for b in head if b[0] == "p"][1:3]
    demo = need(r'alt="Preview of the\s+demo video: ([^"]+)"', readme.head, "the preview of the demo").group(1)
    install_line = need(r"```mathematica\n(PacletInstall\[.*?\])\n```", readme.section("Installation"), "the install line").group(1)

    # what it does: "- Name: what it is"
    what = blocks(readme.section("What it does"))
    items = [need(r"^(.+?): (.*)$", i, "a name in What it does").groups() for i in next(b[1] for b in what if b[0] == "list")]
    capital = lambda text: text[:1].upper() + text[1:]
    does = rows([(inline(term, link), inline(capital(text), link, formulas)) for term, text in items])
    after = "".join("<p>%s</p>" % inline(b[1], link, formulas) for b in what if b[0] == "p")

    example = session(blocks(readme.section("A first example")), opening if one_session else Notebook(names), link, formulas, root, typeset)
    gallery = ("" if "\n## Gallery\n" not in readme.text else '<section id="gallery"><h2>Gallery</h2>\n<div class="flow">%s</div></section>\n'
               % session(blocks(readme.section("Gallery")), None, link, formulas, root))
    install = "\n".join(copyable(b[2], "this line") if b[0] == "code" else "<p>%s</p>" % inline(b[1], link, formulas)
                        for b in blocks(readme.section("Installation")) if b[0] in ("code", "p"))

    # the documents: the table of the README, without the row of the website itself
    documents = []
    for title_, url, text in re.findall(r"^\| \[(.+?)\]\((.+?)\)(?: \(PDF\))? \| (.+?) \|$", readme.section("Documentation"), re.M):
        target = link(url)
        if url != site:
            kind = ("PDF, %d pages" % pages[target] if target in pages else "Notebook" if url.endswith(".wl") else
                    "Interactive page" if url.endswith(".html") else "On GitHub" if "/wiki" in url or url.endswith(".md") else "")
            documents.append(('<a href="%s">%s</a>' % (esc(target), esc(title_)), inline(capital(text), link, formulas), kind))

    prose = lambda section: "\n".join("<p>%s</p>" % inline(b[1], link, formulas) for b in blocks(readme.section(section)) if b[0] == "p")
    # BibTeX writes a title in lower case but for what is in braces
    about_cited = re.sub(r"\b[A-Z]\w*", lambda m: "{%s}" % m.group(0), need(r'title: "%s: (.*?)"' % name, cff, "the title").group(1))
    bibtex = ("@software{africani_%s,\n  author  = {Africani, Nazzareno},\n  title   = {{%s}: %s},\n  version = {%s},\n"
              "  year    = {%s},\n  url     = {%s}\n}" % (name.lower(), name, about_cited, version, date[:4], repo))

    body = f"""{package_top(repo, bool(gallery))}
<main id="main">
<div class="opening">
{title(name, read("Logo", name + "_logo_white.svg"))}
<p class="tagline">{esc(tagline)}</p>
<p class="about">{inline(capital(about), link, formulas)}</p>
<div class="cells">{cells}</div>
<p class="note">{inline(note, link, formulas)}</p>
<div class="get">{copyable(install_line, "the line that installs the package")}</div>
<ul class="links"><li><a href="{showcase}">Showcase</a> (PDF, {pages[showcase]} pages)</li><li><a href="{manual}">Manual</a> (PDF, {pages[manual]} pages)</li><li><a href="{repo}">Source on GitHub</a></li></ul>
<p class="facts">Version {version}, {long_date(date)}. Mathematica {requirement} or later. <a href="{repo}/tree/main/Tests">{tests} tests</a> pass. License {license_}.</p>
</div>
{film("Media/demo_poster.png", "One session: " + esc(typographic(one_line(demo))) + ".")}
<section id="what"><h2>What it does</h2>
<div class="text"><p>{inline(lead, link, formulas)}</p></div>
{does}
<div class="text after">{after}</div></section>
<section id="example"><h2>A first example</h2>
<div class="flow">{example}</div></section>
{gallery}<section id="install"><h2>Installation</h2>
<div class="flow">{install}</div></section>
<section id="docs"><h2>Documentation</h2>
{rows(documents, "documents")}</section>
<section id="checks"><h2>Checks</h2>
<div class="text">{prose("Checks")}</div></section>
<section id="related"><h2>Related software</h2>
<div class="text">{prose("Related software")}</div></section>
<section id="cite"><h2>How to cite</h2>
<div class="text"><p>If you use {name} in published work, please cite it (<a href="{repo}/blob/main/CITATION.cff">CITATION.cff</a>):</p></div>
{copyable(bibtex, "the BibTeX entry")}</section>
</main>
<footer class="foot"><p>{name} is written by Nazzareno Africani, SISSA, Trieste. <a href="{repo}/blob/main/CHANGELOG.md">Changelog</a>, <a href="{repo}/issues">issues</a>, <a href="{HUB}">all the packages</a>.</p>
<p>{inline(re.sub(r" Author: .*$", "", one_line(readme.section("License"))), link, formulas)}</p></footer>"""

    plain = re.sub(r"[`$]", "", about)
    comment = ("The website of %s, written by Development/make_site.py from README.md, %s, CITATION.cff and the\n"
               "     PDFs, with the common look of the packages: edit those, then run python3 Development/make_site.py." % (name, info))
    return page("%s: %s" % (name, tagline), "%s: %s. %s." % (name, tagline, plain[:1].upper() + plain[1:]), site,
                icon_link(root, "Logo", name + "_logo_small.svg"), css, colours, formulas.fill(body), comment)


# ------------------------------------------------------------------------------------------------ the functions of a package
LETTERS = dict(zip("Alpha Beta Gamma Delta Epsilon Zeta Eta Theta Kappa Lambda Mu Nu Xi Pi Rho Sigma Tau Phi CurlyPhi Chi Psi Omega".split(),
                   "αβγδϵζηθκλμνξπρστϕφχψω"))
CHARACTERS = dict(LETTERS, CapitalGamma="Γ", CapitalDelta="Δ", CapitalTheta="Θ", CapitalLambda="Λ", CapitalSigma="Σ", CapitalPhi="Φ",
                  CapitalPsi="Ψ", CapitalOmega="Ω", ADoubleDot="ä", EAcute="é", CenterDot="·", Conjugate="*", Dagger="†", Dash="–",
                  DownArrow="↓", UpArrow="↑", Ellipsis="…", Integral="∫", PartialD="∂", PlusMinus="±", Rule="->", Times="×", SmallCircle="∘",
                  ScriptCapitalF="ℱ", ScriptCapitalG="𝒢", ScriptL="ℓ")
ATOM = re.compile(r"\$?[^\W\d_][^\W_]*(?:`[^\W\d_][^\W_]*)*`?|\d+(?:\.\d+)?")          # a name, perhaps with its context, or a number
JOINED = re.compile(r"\s*(?:->|:>|/\.|\*\*|==|<>)\s*")                                    # what holds two pieces of code together


def wolfram_string(text):
    """The characters of a string of a .wl file, from its source."""
    def character(m):
        t = m.group(0)
        if t.startswith("\\["):
            return CHARACTERS.get(t[2:-1]) or fail("the character %s has no entry in CHARACTERS" % t)
        return {"\\n": "\n", "\\t": " ", "\\\n": ""}.get(t, t[1])
    return re.sub(r"\\\[\w+\]|\\.", character, text, flags=re.S)


def closing(text, k):
    """The end of the bracket (or of the string) that opens at text[k], or None."""
    pairs, stack = {"[": "]", "{": "}", "(": ")"}, []
    while k < len(text):
        if text[k] == '"':
            k = text.find('"', k + 1)
            if k < 0:
                return None
        elif text.startswith("<|", k) or text.startswith("|>", k):
            stack.append("|>") if text[k] == "<" else stack.pop() if stack else None
            k += 1
        elif text[k] in pairs:
            stack.append(pairs[text[k]])
        elif text[k] in "])}":
            if not stack or stack.pop() != text[k]:
                return None
        k += 1
        if not stack:
            return k
    return None


def code_at(text, k, names, inside=False):
    """The end of the code that begins at text[k], or None if a word of the sentence begins there: a call, a name of the package, a
    string, a list, an association, and what a rule or a product joins to them (`inside`: after a rule, where any name is code)."""
    if text[k] in '"{' or text.startswith("<|", k):
        end = closing(text, k)
        if end is None:
            return None
    else:
        m = ATOM.match(text, k)
        if not m:
            return None
        end = m.end()
        called = end < len(text) and text[end] == "["
        while end < len(text) and text[end] == "[":
            end = closing(text, end)
            if end is None:
                return None
        rule = re.match(r"\s*(?:->|:>)\s*\S", text[end:])
        if not (inside or called or rule or m.group(0) in names or m.group(0)[0] == "$" or m.group(0)[-1] == "`"):
            return None
    more = JOINED.match(text, end)
    after = more and more.end() < len(text) and code_at(text, more.end(), names, True)
    return after or end


def description(text, names, own):
    """The text of a usage message as HTML: its code in the typeface of the code, with links to the other functions."""
    others = {n: "#" + n for n in names if n != own}
    paragraphs = []
    for paragraph in filter(str.strip, text.split("\n")):
        out, k, words = [], 0, 0
        while k < len(paragraph):
            starts = k == 0 or not (paragraph[k - 1].isalnum() or paragraph[k - 1] in "$_")
            end = code_at(paragraph, k, names) if starts else None
            if end:
                out += [html.escape(paragraph[words:k], quote=False), "<code>%s</code>" % highlight(paragraph[k:end], others)]
                k = words = end
            else:
                k += 1
        paragraphs.append("<p>%s</p>" % "".join(out + [html.escape(paragraph[words:], quote=False)]))
    return "".join(paragraphs)


def functions_page(root, name, kernels):
    """The reference of a package: what each of its functions does, from the usage messages of its `kernels`, in the groups that
    their comments make ("(* ------------ the title of a group *)"); what is before the first group belongs to the package itself."""
    def read(*path):
        with open(os.path.join(root, *path), encoding="utf-8") as fh:
            return fh.read()

    package, groups = "the package", {}
    for text in map(read, kernels):
        group = package
        for m in USAGE.finditer(text):
            if m.group(3):
                group = m.group(3)
            else:
                groups.setdefault(group, []).append((m.group(1), wolfram_string(m.group(2))))
    groups = {g: groups[g] for g in sorted((g for g in groups if groups[g]), key=lambda g: g == package)}      # the package itself at the end
    names = {n for entries in groups.values() for n, _ in entries}
    example = next(n for n in re.findall(NAME, need(r"```mathematica\n(.*?)```", read("README.md"), "the opening").group(1)) if n in names)
    capital = lambda text: text[:1].upper() + text[1:]
    place = lambda group: re.sub(r"\W+", "-", group.lower())
    index = rows([('<a href="#%s">%s</a>' % (place(g), esc(capital(g))),
                   " ".join('<a href="#%s"><code>%s</code></a>' % (n, n) for n, _ in entries)) for g, entries in groups.items()], "index")
    entries = "\n".join('<section id="%s"><h2>%s</h2>\n%s</section>' % (place(g), esc(capital(g)), "\n".join(
        '<div class="entry" id="%s"><h3><a href="#%s">%s</a></h3>%s</div>' % (n, n, n, description(text, names, n)) for n, text in entries))
        for g, entries in groups.items())
    manual = "Documentation/%s_Manual.pdf" % name
    css, colours = stylesheet(name)
    about = "What each of the %d functions and variables of %s does" % (len(names), name)
    body = f"""{package_top(OWNER + "/" + name, "\n## Gallery\n" in read("README.md"), "./")}
<main id="main" class="reference">
<div class="opening">
{title("Functions", read("Logo", name + "_logo_white.svg"))}
<p class="about">{about}: the text that <code>?</code> prints in Mathematica, as in <code>?{example}</code>. The
<a href="{manual}">manual</a> (PDF, {pdf_pages(os.path.join(root, manual))} pages) has the options and an example of each.</p>
</div>
<div id="find" class="find" hidden><input type="search" id="query" placeholder="Find a function or a word" aria-label="Find a function or a word"
autocomplete="off" spellcheck="false"><span id="found" aria-live="polite"></span></div>
{index}
{entries}
</main>
<footer class="foot"><p><a href="./">{name}</a> is written by Nazzareno Africani, SISSA, Trieste.</p></footer>
<script>
{FIND}</script>"""
    comment = ("The functions of %s, written by Development/make_site.py from the usage messages of the package:\n"
               "     edit those, then run python3 Development/make_site.py." % name)
    return page("The functions of %s" % name, about + ".", HUB + name + "/functions.html",
                icon_link(root, "Logo", name + "_logo_small.svg"), css, colours, body, comment)


# the field that keeps the functions whose name or description has the words written in it; "/" goes to the field
FIND = """(function () {
  var field = document.getElementById('query'), found = document.getElementById('found');
  var entries = [].slice.call(document.querySelectorAll('.entry')), text = entries.map(function (e) { return e.textContent.toLowerCase(); });
  function update() {
    var words = field.value.toLowerCase().split(/\\s+/).filter(Boolean), shown = {}, count = 0;
    entries.forEach(function (e, k) {
      var yes = words.every(function (w) { return text[k].indexOf(w) >= 0; });
      e.hidden = !yes; shown[e.id] = yes; count += yes;
    });
    document.querySelectorAll('.reference section').forEach(function (s) { s.hidden = !s.querySelector('.entry:not([hidden])'); });
    document.querySelectorAll('.index code').forEach(function (c) { c.parentNode.classList.toggle('off', !shown[c.textContent]); });
    found.textContent = words.length ? count + (count === 1 ? ' function' : ' functions') : '';
  }
  document.getElementById('find').hidden = false;
  field.addEventListener('input', update);
  document.addEventListener('keydown', function (e) {
    if (e.key === '/' && document.activeElement !== field) { e.preventDefault(); field.focus(); }
  });
  if (field.value) update();
})();
"""
