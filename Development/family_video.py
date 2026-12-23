"""The demo video of a package: Media/demo.mp4 (1920 x 1080, 60 frames a second), its looping preview for the README,
Media/demo_preview.webp (960 x 540, 30 frames a second), and its poster, Media/demo_poster.png.

The video is the session of README.md, as a notebook that writes itself. Development/make_demo_video.py of a package says which
code blocks of the README it shows, in scenes with a title: family_site.session sets them as on the website, with the same type,
labels and pictures, so that nothing is typed here by hand and what checks the README checks the video. Firefox draws the whole
session as one long page, without a window; the frames are cut from that picture: the code appears letter by letter, its result
fades in, the page scrolls as it fills. One of the scenes, the one a package chooses, opens the video in full view and is written
again at its end, so that the last frame is the first one and the video loops without a seam: a player that does not play shows a
result.

It needs firefox, ffmpeg with libx264, python3 with numpy and PIL. A package calls make(...) and is run with
    python3 Development/make_demo_video.py            (the three files, a couple of minutes)
    python3 Development/make_demo_video.py --poster   (only the poster)
    python3 Development/make_demo_video.py --frames   (only the last frame of every scene, in build/video, to look at)
"""
import os
import re
import subprocess
import sys
import tempfile

import numpy
from PIL import Image

import family_site as site

# The page is that of the website in a window 1280 px wide, where the text begins at 228 px and ends at 1156 px; the video shows it
# from the margin with the labels to the brackets of the cells, 1067 x 600 px.
WINDOW, TEXT, LEFT, SCALE = 1280, 228, 108, 1.8      # px of the page, and pixels of the video for each of them
W, H, FPS = 1920, 1080, 60
at = lambda v: int(round(v * SCALE))
FOOT, HEAD, TOP, UNDER = at(44), at(32), at(16), at(20)     # the line at the bottom; the room over a title, over a line, under the last one
CODE_X, LETTER, LINE = at(TEXT - LEFT), 9 * SCALE, 24 * SCALE     # the code: where it begins, the size of a letter
MARKS = {(255, 0, 0): "title", (0, 255, 0): "in", (0, 0, 255): "out", (255, 0, 255): "foot"}
STYLE = """
html { zoom: %s; }
main { padding: 60px 0; }
main .scene { margin: 0 0 40px; padding: 0; }
.scene h2 { position: relative; margin: 0 0 24px; }
.scene .cell { margin: 0 0 28px; }
.reel-foot { position: relative; height: 44px; font: 15px/44px var(--text); color: var(--ink-3); display: flex; justify-content: space-between; }
.reel-foot .mark { position: absolute; left: -36px; top: 11px; width: 22px; height: 22px; }
.edge { position: absolute; left: -200px; width: 4px; top: 0; bottom: 0; }
""" % SCALE


def ease(u):
    """From 0 to 1, with a soft start and a soft end."""
    u = min(1.0, max(0.0, u))
    return u * u * u * (u * (6 * u - 15) + 10)


def edges(page):
    """The page with a coloured edge on the left of every part, which tells where the part is in the picture of the page."""
    edge = lambda kind: '<i class="edge" style="background: rgb(%d, %d, %d)"></i>' % next(c for c, k in MARKS.items() if k == kind)
    for pattern, kind in ((r"<h2>", "title"), (r'<div class="in">', "in"), (r'<div class="out"[^>]*>', "out"), (r'<div class="reel-foot">', "foot")):
        page = re.sub(pattern, lambda m: m.group(0) + edge(kind), page)
    return page


def photograph(page, height):
    """The page as Firefox draws it, without a window."""
    with tempfile.TemporaryDirectory() as tmp:
        source, shot, profile = (os.path.join(tmp, n) for n in ("page.html", "page.png", "profile"))
        os.mkdir(profile)
        with open(os.path.join(profile, "user.js"), "w") as fh:
            fh.write('user_pref("gfx.color_management.mode", 0);\n')
        with open(source, "w", encoding="utf-8") as fh:
            fh.write(page)
        subprocess.run(["firefox", "--headless", "--no-remote", "--profile", profile, "--window-size=%d,%d" % (at(WINDOW), at(height)),
                        "--screenshot", shot, "file://" + source], check=True, timeout=100, capture_output=True)
        return numpy.asarray(Image.open(shot).convert("RGB"))


class Part:
    """A piece of the page: a title, an input or an output, with the rows it takes and the times at which it appears."""

    def __init__(self, kind, top, bottom):
        self.kind, self.top, self.bottom, self.start, self.typing, self.code = kind, top, bottom, None, 0.0, None

    def draw(self, frame, page, camera, t):
        """The part on the frame at the time t; the rows of the page from `camera` on are in view."""
        if self.start is None or t < self.start:
            return
        a, b = max(self.top, camera + TOP - at(4)), min(self.bottom, camera + H - FOOT)
        if a >= b:
            return
        rows, view, passed = page[a:b], frame[a - camera:b - camera], t - self.start
        if self.kind != "in" or passed >= self.typing:
            fade = 1.0 if self.kind == "in" else ease(passed / 0.35)
            view[:] = rows if fade >= 1 else (255 - (255.0 - rows) * fade).astype(numpy.uint8)
            return
        # the letters typed so far, and the cursor after the last one
        letters = int(passed / self.typing * len(self.code))
        lines = self.code[:letters].split("\n")
        for k, line in enumerate(lines):
            y0, y1 = max(self.top + round(k * LINE), a), min(self.top + round((k + 1) * LINE), b)
            if y0 < y1:
                x = CODE_X + int(round(len(line) * LETTER))
                view[y0 - a:y1 - a, CODE_X:x] = page[y0:y1, CODE_X:x]
                if k == len(lines) - 1:
                    view[y0 - a + at(3):y1 - a - at(3), x + 1:x + at(1.2) + 1] = (27, 28, 31)


class Reel:
    """The session as a film: when every part appears, and which rows of the page are in view."""

    def __init__(self, page, scenes):
        """page: the picture; scenes: for each scene its parts, [title, input, output or None, input, ...], and how long it stays."""
        self.page, self.parts, self.moves, self.ends = page, [p for parts, _ in scenes for p in parts], [], []
        # the rows at which the view may begin, so that nothing is cut in two: over a title, an input or a line of code
        self.tops = sorted([p.top - HEAD for p in self.parts if p.kind == "title"] + [
            p.top + round(k * LINE) - TOP for p in self.parts if p.kind == "in" for k in range(p.code.count("\n") + 1)])
        self.camera, t = None, 0.0
        for k, (parts, stay) in enumerate(scenes):
            t = (self.opening(parts, t) if k == 0 else self.written(parts, t, alone=k == len(scenes) - 1)) + stay
            self.ends.append(t)
        self.duration = t

    def showing(self, bottom, limit):
        """The first row in view when what ends at the row `bottom` is all in view, or its first row `limit` if it is too tall."""
        wanted = max(self.camera or 0, bottom + UNDER - (H - FOOT))
        return min(next((y for y in self.tops if y >= wanted), limit), max(limit, self.camera or 0))

    def look(self, camera, t, last=0.75):
        """Scrolls to the row `camera`; the time at which the page stands still."""
        still = self.camera is None or camera == self.camera
        self.moves.append((t, 0.0, camera, camera) if still else (t, last, self.camera, camera))
        self.camera = camera
        return t if still else t + last

    def opening(self, parts, t):
        """The first scene, all there from the beginning."""
        for p in parts:
            p.start = -10.0
        self.camera = parts[0].top - HEAD
        camera, self.camera = self.showing(parts[-1].bottom, parts[-1].top - HEAD), None
        return self.look(camera, t)

    def written(self, parts, t, alone=False):
        """Writes a scene from the time t on, under the scenes before it if there is room (`alone`: at the top of the view); the
        time at which it is complete."""
        title = parts[0].top - HEAD
        arrived = self.look(title if alone else self.showing(parts[-1].bottom, title), t)
        parts[0].start = arrived - 0.3
        t = arrived + 0.25
        for p in parts[1:]:
            moved = self.look(self.showing(p.bottom, p.top - HEAD), t)
            if p.kind == "in":
                p.start, p.typing = moved, min(2.4, max(0.5, len(p.code) / 150))
                t = moved + p.typing + 0.15
            else:
                p.start = t
                t = max(moved, t + 0.35) + 0.65
        return t

    def rows(self, t):
        """The first row in view at the time t."""
        start, last, a, b = next(m for m in reversed(self.moves) if m[0] <= t + 1e-9)
        return int(round(b if last == 0 else a + (b - a) * ease((t - start) / last)))

    def frame(self, t, foot):
        frame, camera = numpy.full((H, W, 3), 255, numpy.uint8), self.rows(t)
        for p in self.parts:
            p.draw(frame, self.page, camera, t)
        frame[H - FOOT:] = foot
        return frame


def shoot(root, name, kernels, scenes, first=0, axis=None, typeset=False, style=""):
    """The film of the scenes, in the order of the session: (title, seconds it stays, the numbers of its code blocks: 0 the opening,
    1, 2... those of "A first example"; 0.1, 0.2... the pieces of a block between its empty lines, each a cell). The video goes round
    the session from the scene number `first`, at both of its ends. `axis` and `typeset` as for the website; `style`: more CSS,
    where #scene1, #scene2... are the scenes."""
    read = lambda *path: open(os.path.join(root, *path), encoding="utf-8").read()
    readme = site.Readme(os.path.join(root, "README.md"))
    link, formulas = site.Links("%s/%s" % (site.OWNER, name), site.HUB + name + "/"), site.Formulas()
    notebook = site.Notebook(site.usage_names(*map(read, kernels)))
    # the code blocks of the README, each with what is shown after it
    head = [b for b in site.blocks(readme.head)]
    k = next(k for k, b in enumerate(head) if b[0] == "code")
    sources = [head[k:k + 2]]
    items = [b for b in site.blocks(readme.section("A first example")) if b[0] != "p"]
    code = lambda b: b[0] == "code" and b[1] != "text"
    for k, b in enumerate(items):
        if code(b):
            sources.append(items[k:k + 1] if k + 1 == len(items) or code(items[k + 1]) else items[k:k + 2])
    # the cells, numbered as this session numbers them: the package is loaded before the first one
    notebook.line += 1
    plots = len(re.findall(r"^DiagramPlot\[", sources[0][0][2], re.M)) or 1
    def cell(number):
        k, piece = int(number), round(10 * (number % 1))
        text, after = sources[k][0][2], sources[k][1:]
        if piece:
            pieces = text.split("\n\n")
            text, after = pieces[piece - 1], after if piece == len(pieces) else []
        texts[number] = text
        if k == 0 and after:
            return notebook.cell(text, site.picture(root, after[0][1]), plots, site.first_line(root, after[0][1]) if typeset else axis)
        return site.session([(*sources[k][0][:2], text), *after], notebook, link, formulas, root, typeset)
    texts = {}
    cells = [(title, stay, "".join(map(cell, numbers)), numbers, k) for k, (title, stay, *numbers) in enumerate(scenes, 1)]
    order = cells[first:] + cells[:first] + [cells[first]]
    body = "\n".join('<section class="scene" id="scene%d"><h2>%s</h2>%s</section>' % (k, site.inline(title, link, formulas), html)
                     for title, _, html, _, k in order)
    foot = '<div class="reel-foot">%s<span>%s</span><span>%s</span></div>' % (
        site.mark(read("Logo", name + "_logo_white.svg")), name, re.sub("^https://|/$", "", site.HUB + name))
    css, colours = site.stylesheet(name)
    page = formulas.fill(site.page(name, name, site.HUB + name + "/", "", css + STYLE + style, colours, "<main>%s%s</main>" % (foot, body), ""))
    page = photograph(edges(page.replace("<html lang", '<html data-theme="light" lang', 1)), 1000 * len(order))
    # the parts, from the coloured edges on the left of the picture; then only what the video shows is kept
    column, parts = page[:, at(TEXT - 200 + 2)], []
    for y in numpy.flatnonzero(numpy.r_[True, (column[1:] != column[:-1]).any(axis=1)]):
        kind = MARKS.get(tuple(int(v) for v in column[y]))
        if kind:
            below = numpy.flatnonzero((column[y:] != column[y]).any(axis=1))
            parts.append(Part(kind, int(y), int(y + below[0])))
    page = page[:, at(LEFT):at(LEFT) + W]
    foot = page[parts[0].top:parts[0].top + FOOT]
    if len(parts) < 2 or parts[-1].bottom > len(page) - at(60):
        site.fail("the page of the session is longer than its picture")
    codes = iter([texts[number] for *_, numbers, _ in order for number in numbers])
    film = []
    for p in parts[1:]:
        if p.kind == "title":
            film.append([])
        if p.kind == "in":
            p.code = next(codes)
        film[-1].append(p)
    return Reel(page, list(zip(film, [stay for _, stay, *_ in order]))), foot


def encode(reel, foot, path):
    """The frames through ffmpeg, in the colours of a screen (BT.709)."""
    ffmpeg = subprocess.Popen(["ffmpeg", "-y", "-loglevel", "error", "-f", "rawvideo", "-pix_fmt", "rgb24", "-s", "%dx%d" % (W, H), "-r", str(FPS), "-i", "-",
                               "-vf", "scale=out_color_matrix=bt709:out_range=tv,format=yuv420p", "-c:v", "libx264", "-preset", "medium", "-crf", "17",
                               "-tune", "animation", "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709", "-movflags", "+faststart", path],
                              stdin=subprocess.PIPE)
    for n in range(int(reel.duration * FPS)):
        ffmpeg.stdin.write(reel.frame(n / FPS, foot).tobytes())
    ffmpeg.stdin.close()
    if ffmpeg.wait():
        site.fail("ffmpeg stopped on " + path)


def preview(reel, foot, path, fps=30):
    """The loop of the README: half the size and half the frames, a frame that does not change being shown for longer."""
    frames, times, last = [], [], None
    for n in range(int(reel.duration * fps)):
        frame = reel.frame(n / fps, foot)
        if last is not None and numpy.array_equal(frame, last):
            times[-1] += 1
        else:
            frames.append(Image.fromarray(frame).reduce(2)); times.append(1); last = frame
    frames[0].save(path, save_all=True, append_images=frames[1:], duration=[round(1000 * k / fps) for k in times], loop=0, quality=72, method=4)


def make(root, name, **kinds):
    reel, foot = shoot(root, name, **kinds)
    media, build = os.path.join(root, "Media"), os.path.join(root, "build", "video")
    if "--frames" in sys.argv:
        os.makedirs(build, exist_ok=True)
        for k, t in enumerate(reel.ends, 1):
            Image.fromarray(reel.frame(t - 0.01, foot)).save(os.path.join(build, "scene_%d.png" % k))
        print("%.1f s, %d scenes in %s" % (reel.duration, len(reel.ends) - 1, os.path.relpath(build, root)))
        return
    Image.fromarray(reel.frame(0, foot)).save(os.path.join(media, "demo_poster.png"), optimize=True)
    if "--poster" not in sys.argv:
        encode(reel, foot, os.path.join(media, "demo.mp4"))
        preview(reel, foot, os.path.join(media, "demo_preview.webp"))
    for f in sorted(os.listdir(media)):
        print("%-20s %6.0f kB" % (f, os.path.getsize(os.path.join(media, f)) / 1000))
    print("%.1f s" % reel.duration)
