#!/usr/bin/env python3
"""Record a native program of clysm's ui drawn by Clairn (scripts/ui-build)
as the user drives it: the program runs in a window of a virtual screen
(Xvfb), the steps of a file are done with xdotool, and the screen is shot
after each step (and while it waits); the shots become a GIF.

  python3 scripts/ui-record.py PROGRAM STEPS OUT-DIR [--size 1100x720]

STEPS: one step a line ('#' starts a comment):
  click X Y           press and release the left button at X, Y of the window
  rclick X Y          the right button
  move X Y            move the pointer
  type TEXT           type TEXT (UTF-8 too)
  key NAME            a key of xdotool (Return, ctrl+p, Escape ...)
  css FILE            the user's style sheet becomes FILE (CLAIRN_UI_CSS: the
                      window takes it again when it changes); "css -" none
  wait MS             wait (shots every 100 ms meanwhile)
  shot [NAME]         a shot, also kept as OUT-DIR/NAME.png
  caption TEXT        the text written under the following shots

OUT-DIR gets the shots (frame-NNNN.png), the named ones, and demo.gif."""

import os
import shutil
import subprocess
import sys
import time

DISPLAY = os.environ.get("UI_RECORD_DISPLAY", ":97")


def run(*args, **kw):
    return subprocess.run(args, check=True, env={**os.environ, "DISPLAY": DISPLAY}, **kw)


def make_gif(frames, path, scale=0.8):
    """The shots FRAMES (0.1 s each) as a GIF: the same shots in a row are
    one longer frame."""
    from PIL import Image
    images, durations = [], []
    last = None
    for frame in frames:
        with open(frame, "rb") as f:
            data = f.read()
        if data == last:
            durations[-1] += 100
            continue
        last = data
        image = Image.open(frame).convert("RGB")
        image = image.resize((int(image.width * scale), int(image.height * scale)),
                             Image.LANCZOS)
        images.append(image.convert("P", palette=Image.ADAPTIVE, colors=256))
        durations.append(100)
    durations[-1] += 1500
    images[0].save(path, save_all=True, append_images=images[1:], duration=durations,
                   loop=0, optimize=True)


def main():
    args = sys.argv[1:]
    size = "1100x720"
    if "--size" in args:
        i = args.index("--size")
        size = args[i + 1]
        del args[i:i + 2]
    program, steps_file, out = args
    width, height = (int(n) for n in size.split("x"))
    os.makedirs(out, exist_ok=True)
    for name in os.listdir(out):
        if name.startswith("frame-"):
            os.remove(os.path.join(out, name))

    xvfb = None
    if subprocess.run(["xdpyinfo"], env={**os.environ, "DISPLAY": DISPLAY},
                      capture_output=True).returncode != 0:
        xvfb = subprocess.Popen(["Xvfb", DISPLAY, "-screen", "0", f"{width}x{height}x24"],
                                stderr=subprocess.DEVNULL)
        time.sleep(1)

    css = os.path.join(out, "user.css")
    open(css, "w").close()
    env = {**os.environ, "DISPLAY": DISPLAY, "CLAIRN_UI_CSS": css}
    env.pop("SDL_VIDEO_DRIVER", None)
    app = subprocess.Popen([program], env=env, stdout=subprocess.DEVNULL,
                           stderr=open(os.path.join(out, "program.log"), "w"))
    frames = []
    caption = ""

    def shot(name=None):
        path = os.path.join(out, f"frame-{len(frames):04d}.png")
        run("import", "-silent", "-window", "root", "-crop", f"{width}x{height}+0+0", path)
        if caption:
            subprocess.run(["convert", path, "-gravity", "south", "-background", "#202124",
                            "-fill", "white", "-font", "Noto-Sans-CJK-JP", "-pointsize", "20",
                            "-splice", "0x44", "-annotate", "+0+10", caption, path], check=True)
        frames.append(path)
        if name:
            shutil.copy(path, os.path.join(out, f"{name}.png"))

    def wait(ms):
        end = time.time() + ms / 1000
        while time.time() < end:
            time.sleep(0.1)
            shot()

    try:
        # the window: placed at the top left corner of the screen
        for _ in range(100):
            found = subprocess.run(["xdotool", "search", "--pid", str(app.pid)],
                                   env={**os.environ, "DISPLAY": DISPLAY},
                                   capture_output=True, text=True).stdout.split()
            if found:
                break
            if app.poll() is not None:
                sys.exit(f"the program ended: see {out}/program.log")
            time.sleep(0.2)
        time.sleep(1.0)
        # (the program's windows: the last one that can be placed is its window)
        xenv = {**os.environ, "DISPLAY": DISPLAY}
        found = subprocess.run(["xdotool", "search", "--pid", str(app.pid)], env=xenv,
                               capture_output=True, text=True).stdout.split() or found
        window = None
        for candidate in reversed(found):
            if subprocess.run(["xdotool", "windowmove", candidate, "0", "0"],
                              env=xenv, capture_output=True).returncode == 0:
                window = candidate
                break
        if window is None:
            sys.exit("the window of the program cannot be placed")
        run("xdotool", "windowsize", window, str(width), str(height))
        time.sleep(1.5)
        for line in open(steps_file, encoding="utf-8"):
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            verb, _, rest = line.partition(" ")
            if verb in ("click", "rclick", "move"):
                x, y = rest.split()
                run("xdotool", "mousemove", "--window", window, x, y)
                if verb != "move":
                    run("xdotool", "click", "1" if verb == "click" else "3")
                wait(400)
            elif verb == "type":
                run("xdotool", "type", "--delay", "120", rest)
                wait(400)
            elif verb == "key":
                run("xdotool", "key", rest)
                wait(400)
            elif verb == "css":
                if rest == "-":
                    open(css, "w").close()
                else:
                    shutil.copy(rest, css)
                wait(1200)
            elif verb == "wait":
                wait(int(rest))
            elif verb == "shot":
                shot(rest or None)
            elif verb == "caption":
                caption = rest
            else:
                sys.exit(f"unknown step: {line}")
    finally:
        app.terminate()
        if xvfb:
            xvfb.terminate()
    # (each shot 0.1 s; the same shots in a row kept once, longer)
    make_gif(frames, os.path.join(out, "demo.gif"))
    print(f"{len(frames)} shots: {out}/demo.gif")


if __name__ == "__main__":
    main()
