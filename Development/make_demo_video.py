#!/usr/bin/env python3
"""The demo video, Media/demo.mp4, its looping preview and its poster: the session of README.md as a notebook that writes itself.
How it is made is common to the packages: family_video.py, a copy of the one of the hub. The scenes are listed here: the title,
how long the scene stays when it is complete (seconds), and its code blocks (0 the opening, 1, 2... those of "A first example"; 0.1, 0.2 the pieces of the
opening).

    python3 Development/make_demo_video.py            (--poster: only the poster; --frames: the scenes, in build/video)
"""
import os

import family_video

SCENES = [("Fermions with a two-body interaction", 1.2, 0.1),
          ("The Luttinger–Ward functional and its derivatives", 3.6, 0.2),
          ("The Green function", 2.8, 1),
          ("The self-energy of a local interaction", 3.0, 2),
          ("One-loop QED: the anomalous magnetic moment", 3.0, 3)]

if __name__ == "__main__":
    family_video.make(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "FunctionalDiagrams", scenes=SCENES, first=1, typeset=True,
                      kernels=["FunctionalDiagrams.wl"], style="#scene2 .result { zoom: 0.8; }")
