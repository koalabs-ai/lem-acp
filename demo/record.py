#!/usr/bin/env python3
"""Record the animations of the README: the real Lem, in tmux, with a scripted agent.

    python3 demo/record.py [--lem lem] [--out demo/out] [--only edit,ask,protect]

Needs tmux, ffmpeg, Pillow and a monospace font. It uses its own configuration of
Lem and projects in /tmp/<scene>-<theme>, which it creates and deletes.
"""
import argparse, os, re, shutil, subprocess, sys, tempfile, threading, time
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

ROOT = Path(__file__).resolve().parent.parent
COLS, ROWS, FPS, SIZE = 84, 27, 10, 18
FONTS = ["/usr/share/fonts/TTF/JetBrainsMono-%s.ttf", "/usr/share/fonts/truetype/jetbrains-mono/JetBrainsMono-%s.ttf"]
THEMES = {
    "dark": dict(lem="emacs-dark", bg=(28, 28, 28), fg=(214, 218, 226), bar=(44, 44, 46), key=(244, 200, 108)),
    "light": dict(lem="emacs-light", bg=(255, 255, 255), fg=(36, 41, 51), bar=(234, 236, 240), key=(150, 90, 0)),
}
BROKEN = """def total(prices):
    result = 0
    for price in prices:
        result = price
    return result
"""
TESTS = """import unittest
from cart import total


class TotalTest(unittest.TestCase):
    def test_total(self):
        self.assertEqual(total([2, 3]), 5)
"""

# A step is ("say", caption), ("keys", key...), ("type", text), ("wait", seconds)
# or ("until", text on the screen).
START = [("say", "M-x acp: start a conversation"), ("wait", .8), ("keys", "M-x"), ("wait", .4), ("type", "acp"),
         ("wait", .4), ("keys", "Enter"), ("until", "ready"), ("wait", .8)]
SCENES = {
    "edit": START + [
        ("say", "Ask. Your open file changes as the agent edits it"), ("wait", .5),
        ("type", "total is wrong, fix it"), ("wait", .4), ("keys", "Enter"), ("until", "[1] Allow once"),
        ("say", "Press 1 to allow the command"), ("wait", 2.2), ("keys", "C-c", "C-a"), ("wait", .8), ("keys", "1"),
        ("say", "It runs, and the result appears in the chat"), ("until", "tests pass."), ("wait", 3)],
    "review": START + [
        ("say", "Ask. The fix waits in the file as a hunk"), ("wait", .5),
        ("type", "total is wrong, fix it"), ("wait", .4), ("keys", "Enter"), ("until", "result += price"),
        ("say", "C-x o, then C-c C-h n finds it, C-c C-h y keeps it"), ("keys", "C-x", "o"), ("wait", .8),
        ("keys", "C-c", "C-h", "n"), ("wait", .6),
        ("keys", "C-c", "C-h", "y"), ("say", "Only the fix is left"), ("wait", 3)],
    "ask": START + [
        ("say", "Select some code"), ("keys", "C-x", "o"), ("wait", .3), ("keys", "M-<"), ("wait", .3),
        ("keys", "C-n"), ("wait", .3), ("keys", "C-Space"), ("wait", .3), ("keys", "C-e"), ("wait", .8),
        ("say", "M-x acp-send-region: ask about it"), ("keys", "M-x"), ("wait", .3), ("type", "acp-send-region"),
        ("wait", .3), ("keys", "Enter"), ("wait", .6), ("type", "why start at 0?"), ("wait", .3), ("keys", "Enter"),
        ("say", "The agent gets the code and where it is"), ("until", "costs 0."), ("wait", 3)],
    "mention": START + [
        ("say", "Type @ to complete a file, a buffer or a symbol"), ("wait", .6),
        ("type", "why does @car"), ("wait", .8), ("keys", "Enter"), ("wait", .3),
        ("say", "The file goes with the message, not just its name"),
        ("type", " cost 0 when empty?"), ("wait", .3), ("keys", "Enter"),
        ("until", "costs 0."), ("wait", 3)],
    "looks": START + [
        ("say", "The answer is drawn live, as it streams in"), ("wait", .5),
        ("type", "show me how this looks"), ("wait", .4), ("keys", "Enter"),
        ("say", "Bold, italic, code: the marks are dimmed, the text is not"),
        ("until", "**bold**"), ("wait", 1.8),
        ("say", "A finished tool folds to one line"), ("until", "[done] Check the tests"), ("wait", 1.5),
        ("say", "One key opens every one of them"), ("keys", "C-c", "C-e"), ("wait", .8),
        ("until", "3 passed"), ("wait", 1.2),
        ("say", "Code keeps its own colours as it arrives"), ("until", "def total"), ("wait", 2.5)],
    "protect": START + [
        ("say", "Files that can run code always ask first"), ("type", "add a commit hook"), ("wait", .3),
        ("keys", "Enter"), ("until", "Reject"), ("wait", 2.4), ("say", "Press 2 to reject"), ("keys", "C-c", "C-a"),
        ("wait", .8), ("keys", "2"), ("say", "Nothing was written"), ("until", "left the hook out."), ("wait", 3)],
    "doctor": [
        ("say", "M-x acp-doctor: is an agent ready to talk?"), ("wait", .8), ("keys", "M-x"), ("wait", .4),
        ("type", "acp-doctor"), ("wait", .4), ("keys", "Enter"),
        ("say", "It checks each one, and says what to do"), ("until", "Done."), ("wait", 3)],
    "status": START + [
        ("say", "The status line: model, effort, context, tokens, and cost"),
        ("wait", .6), ("type", "how are we doing?"), ("wait", .4), ("keys", "Enter"),
        ("until", "$0.45"), ("wait", 2),
        ("say", "M-x acp-status: everything known, and where each fact came from"), ("wait", .5),
        ("keys", "M-x"), ("wait", .3), ("type", "acp-status"), ("wait", .3), ("keys", "Enter"),
        ("until", "Cost: $0.45"), ("wait", 3.5)],
    "status-narrow": START + [
        ("say", "At 80 columns: the model and the context stay; the rest leaves first"),
        ("wait", .6), ("type", "how are we doing?"), ("wait", .4), ("keys", "Enter"),
        ("until", "status line."), ("wait", 3)],
    "global": START + [
        ("say", "Ask something that takes a moment"), ("wait", .5), ("type", "fix it"), ("wait", .4),
        ("keys", "Enter"),
        ("say", "C-x o: a short status follows the conversation into the file it is editing"),
        ("keys", "C-x", "o"),
        ("until", "demo working"), ("wait", 2),
        ("say", "It asks a question; the status says so from here too"),
        ("until", "demo asks 1"), ("wait", 2.5)],
    "style": START + [
        ("keys", "C-x", "1"), ("wait", .3),  # only the chat: no side window, ever, for the plan
        ("say", "The agent answers, plans, and asks before it runs a command"), ("wait", .5),
        ("type", "show me the style demo"), ("wait", .4), ("keys", "Enter"),
        ("until", "```cl"), ("wait", .6),
        ("until", "Run the tests"), ("wait", .5),
        ("say", "The plan stays in the status line; C-c C-y opens the whole thing"),
        ("keys", "C-c", "C-y"), ("wait", 2.2),
        ("until", "[1] Allow once"), ("wait", 1.5),
        ("say", "Press 1 to allow it"), ("keys", "C-c", "C-a"), ("wait", .5), ("keys", "1"),
        ("say", "The plan ticks off, and the agent finishes"), ("until", "Done."), ("wait", 2.5)],
    "reading": START + [
        ("say", "Four short turns"), ("wait", .3),
        ("type", "what does the loop do"), ("wait", .3), ("keys", "Enter"), ("until", "running total."),
        ("wait", .6),
        ("type", "why is it wrong"), ("wait", .3), ("keys", "Enter"), ("until", "should."), ("wait", .6),
        ("type", "where is the fix"), ("wait", .3), ("keys", "Enter"), ("until", "cart.py:4"), ("wait", .6),
        ("type", "thanks"), ("wait", .3), ("keys", "Enter"), ("until", "welcome."), ("wait", 1),
        ("say", "C-c C-p jumps to the previous item"), ("keys", "C-c", "C-p"), ("wait", 2),
        ("say", "Again: now on the message before it"), ("keys", "C-c", "C-p"), ("wait", 2),
        ("say", "A few more, back to the long answer"), ("keys", "C-c", "C-p"), ("wait", .4),
        ("keys", "C-c", "C-p"), ("wait", .4), ("keys", "C-c", "C-p"), ("wait", 2),
        ("say", "C-c C-f folds it to its first line and a count"), ("keys", "C-c", "C-f"), ("wait", 2.5),
        ("say", "C-c C-f again: back exactly as it was"), ("keys", "C-c", "C-f"), ("wait", 2.2),
        ("say", "C-c C-w copies the item under the cursor"), ("keys", "C-c", "C-w"), ("wait", 2.2),
        ("say", "C-c C-n: forward to the file reference"),
        ("keys", "C-c", "C-n"), ("wait", .4), ("keys", "C-c", "C-n"), ("wait", 1.2),
        ("keys", "C-e"), ("keys", "Left"), ("keys", "Left"), ("keys", "Left"), ("wait", .4),
        ("say", "Return opens it, at its line"), ("keys", "Enter"), ("wait", 2.2),
        ("say", "Back to the chat"), ("keys", "C-x", "o"), ("wait", 1.8)],
    "agents": START + [
        ("say", "Ask something slow"), ("wait", .4), ("type", "fix it"), ("wait", .3), ("keys", "Enter"),
        ("until", "[1] Allow once"), ("wait", .8),
        ("say", "Start another conversation: M-x acp-new"), ("wait", .6), ("keys", "M-x"), ("wait", .3),
        ("type", "acp-new"), ("wait", 1.5), ("keys", "Enter"), ("until", "ready"), ("wait", .8),
        ("say", "M-x acp-list: every conversation on one screen"), ("wait", .5), ("keys", "M-x"), ("wait", .3),
        ("type", "acp-list"), ("wait", 1.5), ("keys", "Enter"), ("until", "needs an answer"), ("wait", 3)],
    "working": START + [
        ("keys", "C-x", "1"), ("wait", .3),  # only the chat: nothing else should move
        ("say", "The status line shows the agent is working, while it is"), ("wait", .5),
        ("type", "show me the working demo"), ("wait", .4), ("keys", "Enter"),
        ("until", "working"), ("wait", 6.5),
        ("until", "All good."), ("wait", 1.5)],
    "image": START + [
        ("say", "The agent asks the running Lisp; you say yes first"), ("wait", .5),
        ("type", "what is open?"), ("wait", .4), ("keys", "Enter"), ("until", "Evaluate this"),
        ("say", "Press 1 to run it once"), ("wait", 2.2), ("keys", "C-c", "C-a"), ("wait", .8), ("keys", "1"),
        ("say", "It asked the live Lem, not a copy of it"), ("until", "cart.py"), ("wait", 3)],
}

# The same "style" scene, once per value of *CHAT-LOOK*,
# so the pictures can be put side by side. Every other scene keeps the look
# of 0.3 (:plain) and a file name with no look in it.
SCENE_LOOKS = {"style": ["plain", "bars", "cards"]}

# The same "working" scene, once per value of
# *WORKING-ANIMATION*, so the pictures can be put side by side. NIL and a
# custom list are not recorded: nothing moves in the first, and there is no
# one "the" custom style to show in the second.
SCENE_ANIMATIONS = {"working": ["bar", "wave", "blink", "line"]}

# A scene's own size, when the default 84x27 is not enough. "style" is the
# chat alone and shows a whole exchange in its last frame, so it gets more
# rows. "status" needs 148 columns for the whole status line, and more rows so
# M-x acp-status, split below the chat, shows every fact; from about 150 on Lem
# would split side by side instead. "status-narrow" is
# deliberately narrow, to show what such a window keeps.
SCENE_ROWS = {"style": 40, "status": 46}
SCENE_COLS = {"style": 120, "status": 148, "status-narrow": 80}


def folder_scene(shop, office):
    """The "folder" scene needs two real paths made fresh for this recording
    (SCENES is one static dict, built before any of those exist), so it is
    built here instead of as a plain entry of SCENES."""
    return [
        ("say", "A scratch file in the home folder: not one project"), ("wait", 1.2),
        ("say", "M-x acp: it asks first, instead of guessing"), ("wait", .5), ("keys", "M-x"), ("wait", .4),
        ("type", "acp"), ("wait", .4), ("keys", "Enter"), ("until", "Folder for this conversation:"),
        ("wait", 1.2), ("keys", "C-a"), ("keys", "C-k"), ("type", str(shop)), ("wait", .3), ("keys", "Enter"),
        ("until", "ready"), ("wait", 1.2),
        ("say", "M-x acp-cd moves the conversation to another folder"), ("wait", .6), ("keys", "M-x"),
        ("wait", .3), ("type", "acp-cd"), ("wait", .4), ("keys", "Enter"), ("until", "New folder:"),
        ("wait", .8), ("keys", "C-a"), ("keys", "C-k"), ("type", str(office)), ("wait", .3), ("keys", "Enter"),
        ("until", "now in"), ("say", "A new session, same chat, under a clear line"), ("wait", 3),
    ]

# What the last frame of a scene must NOT still show: a key that fell through
# as plain typing instead of running a command looks the same as a correct
# recording unless something checks for it, for example when the "lem" that runs
# has an older lem-acp built into it.
FINAL_MUST_NOT_SHOW = {
    "review": ["ACP-Review", "hunk waiting"],
}


def font(kind):
    for path in FONTS:
        if os.path.exists(path % kind):
            return ImageFont.truetype(path % kind, SIZE)
    sys.exit("JetBrains Mono was not found")


REGULAR, BOLD = font("Regular"), font("Bold")
CW, LH, PAD, BAR = REGULAR.getlength("M"), SIZE + 7, 16, 40


def width(cols):
    return int(cols * CW) + 2 * PAD


def height(rows):
    return rows * LH + 2 * PAD + BAR


def xterm(n):
    base = [(0, 0, 0), (205, 0, 0), (0, 205, 0), (205, 205, 0), (0, 0, 238), (205, 0, 205), (0, 205, 205),
            (229, 229, 229), (127, 127, 127), (255, 0, 0), (0, 255, 0), (255, 255, 0), (92, 92, 255),
            (255, 0, 255), (0, 255, 255), (255, 255, 255)]
    if n < 16:
        return base[n]
    if n >= 232:
        return (8 + 10 * (n - 232),) * 3
    n -= 16
    return tuple(0 if v == 0 else 55 + 40 * v for v in (n // 36, n // 6 % 6, n % 6))


def cells(line):
    """Yield (character, foreground, background, bold, underline) from a line of capture-pane -e."""
    fg = bg = None
    bold = under = reverse = False
    for sgr, char in re.findall(r"\x1b\[([\d;:]*)m|(.)", re.sub(r"\x1b(\(B|\][^\x07\x1b]*(\x07|\x1b\\))", "", line)):
        if char:
            yield char, bg if reverse else fg, fg if reverse else bg, bold, under, reverse
            continue
        codes = [int(c or 0) for c in re.split("[;:]", sgr)]
        while codes:
            c = codes.pop(0)
            if c == 0:
                fg = bg = None
                bold = under = reverse = False
            elif c == 1: bold = True
            elif c == 22: bold = False
            elif c == 4: under = True
            elif c == 24: under = False
            elif c == 7: reverse = True
            elif c == 27: reverse = False
            elif c in (38, 48):
                kind = codes.pop(0)
                color = xterm(codes.pop(0)) if kind == 5 else tuple(codes.pop(0) for _ in range(3))
                if c == 38: fg = color
                else: bg = color
            elif c == 39: fg = None
            elif c == 49: bg = None
            elif 30 <= c <= 37: fg = xterm(c - 30)
            elif 40 <= c <= 47: bg = xterm(c - 40)
            elif 90 <= c <= 97: fg = xterm(c - 82)
            elif 100 <= c <= 107: bg = xterm(c - 92)


def draw(screen, cursor, caption, theme, rows=ROWS, cols=COLS):
    t = THEMES[theme]
    w = width(cols)
    image = Image.new("RGB", (w, height(rows)), t["bg"])
    d = ImageDraw.Draw(image)
    d.rectangle([0, 0, w, BAR], fill=t["bar"])
    for i, color in enumerate([(255, 95, 86), (255, 189, 46), (39, 201, 63)]):
        d.ellipse([PAD + i * 24, 13, PAD + i * 24 + 13, 26], fill=color)
    d.text(((w - BOLD.getlength(caption)) / 2 + 30, 8), caption, font=BOLD, fill=t["key"])
    for row, line in enumerate(screen[:rows]):
        y = BAR + PAD + row * LH
        for column, (char, fg, bg, bold, under, reverse) in enumerate(cells(line)):
            x = PAD + column * CW
            here = cursor == (column, row)
            fg, bg = fg or (t["bg"] if reverse else t["fg"]), bg or (t["fg"] if reverse else None)
            if here:
                fg, bg = t["bg"], t["fg"]
            if bg:
                d.rectangle([x, y, x + CW, y + LH - 1], fill=bg)
            if char != " ":
                d.text((x, y + 1), char, font=BOLD if bold else REGULAR, fill=fg)
            if under:
                d.line([x, y + LH - 3, x + CW, y + LH - 3], fill=fg)
        if cursor[1] == row and cursor[0] >= len(list(cells(line))):
            x = PAD + cursor[0] * CW
            d.rectangle([x, y, x + CW, y + LH - 1], fill=t["fg"])
    return image


def record(scene, theme, lem, out, look=None, animation=None):
    tag = f"{scene}-{look}" if look else f"{scene}-{animation}" if animation else scene
    rows = SCENE_ROWS.get(scene, ROWS)
    cols = SCENE_COLS.get(scene, COLS)
    work = Path(tempfile.mkdtemp(prefix="lem-acp-demo-"))
    look_setting = f'(setf lem-acp:*chat-look* :{look})\n' if look and look != "plain" else ""
    animation_setting = f'(setf lem-acp:*working-animation* :{animation})\n' if animation else ""
    (work / "init.lisp").write_text(f'''(asdf:load-asd #p"{ROOT}/lem-acp.asd")
(asdf:load-system :lem-acp)
(setf lem-acp:*agents* '(("demo" "python3" "{ROOT}/demo/agent.py")))
(setf lem-acp:*image-tools* t)
{look_setting}{animation_setting}(load-theme "{THEMES[theme]['lem']}")
''')
    (work / "tmux.conf").write_text("set -g status off\nset -g default-terminal xterm-256color\n")
    project = Path(f"/tmp/{tag}-{theme}/shop")
    shutil.rmtree(project.parent, ignore_errors=True)
    (project / ".git/hooks").mkdir(parents=True)
    (project / "cart.py").write_text(BROKEN)
    (project / "test_cart.py").write_text(TESTS)
    home = office = None
    if scene == "folder":
        home, office = project.parent / "home", project.parent / "office"
        home.mkdir(parents=True)
        (home / "notes.txt").write_text("Nothing here yet.\n")
        office.mkdir(parents=True)
        (office / "notes.txt").write_text("Nothing here yet.\n")
    tmux = ["tmux", "-L", f"lem-acp-{tag}-{theme}", "-f", str(work / "tmux.conf")]

    def run(*args):
        return subprocess.run([*tmux, *args], capture_output=True, text=True, check=True).stdout

    frames, state = [], {"caption": "lem-acp", "on": False, "done": False}

    def watch():
        due = time.monotonic()
        while not state["done"]:
            if state["on"]:
                screen = run("capture-pane", "-p", "-e", "-N").split("\n")
                x, y = map(int, run("display-message", "-p", "#{cursor_x} #{cursor_y}").split())
                frames.append((screen, (x, y), state["caption"]))
            due += 1 / FPS
            time.sleep(max(0, due - time.monotonic()))

    def until(text, seconds=25):
        end = time.monotonic() + seconds
        while text not in run("capture-pane", "-p"):
            if time.monotonic() > end:
                raise SystemExit(f"{scene}: {text!r} never appeared:\n" + run("capture-pane", "-p"))
            time.sleep(.05)

    environment = {**os.environ, "LEM_HOME": f"{work}/", "COLORTERM": "truecolor"}
    start_dir, start_file, ready_text = project, "cart.py", "def total"
    if scene == "folder":
        environment["HOME"] = str(home)
        start_dir, start_file, ready_text = home, "notes.txt", "Nothing here yet."
    try:
        subprocess.run([*tmux, "new-session", "-d", "-x", str(cols), "-y", str(rows), "-c", str(start_dir),
                        f"{lem} -i ncurses {start_file}"], env=environment, check=True)
        run("resize-window", "-x", str(cols), "-y", str(rows))
        until(ready_text)
        time.sleep(2)
        watcher = threading.Thread(target=watch)
        watcher.start()
        state["on"] = True
        try:
            steps = folder_scene(project, office) if scene == "folder" else SCENES[scene]
            for kind, *rest in steps:
                if kind == "say": state["caption"] = rest[0]
                elif kind == "keys": run("send-keys", *rest)
                elif kind == "wait": time.sleep(rest[0])
                elif kind == "until": until(rest[0])
                elif kind == "type":
                    for char in rest[0]:
                        run("send-keys", "-l", char)
                        time.sleep(.045)
            final = run("capture-pane", "-p")
            for forbidden in FINAL_MUST_NOT_SHOW.get(scene, []):
                if forbidden in final:
                    raise SystemExit(
                        f"{scene}: {forbidden!r} is still on screen at the end — "
                        f"a key fell through instead of running a command:\n{final}")
        finally:
            state["done"] = True
            watcher.join()
    finally:
        subprocess.run([*tmux, "kill-server"], capture_output=True)
        shutil.rmtree(work, ignore_errors=True)
        shutil.rmtree(project.parent, ignore_errors=True)

    pictures = Path(tempfile.mkdtemp(prefix="lem-acp-frames-"))
    previous = image = None
    for i, frame in enumerate(frames):
        if frame != previous:
            image, previous = draw(*frame, theme, rows, cols), frame
        image.save(pictures / f"{i:05d}.png", compress_level=1)
    image.save(out / f"{tag}-{theme}.png")
    gif = out / f"{tag}-{theme}.gif"
    subprocess.run(["ffmpeg", "-y", "-loglevel", "error", "-framerate", str(FPS), "-i", str(pictures / "%05d.png"),
                    "-vf", "split[a][b];[a]palettegen=max_colors=96:stats_mode=diff[p];[b][p]paletteuse=dither=none:diff_mode=rectangle",
                    str(gif)], check=True)
    shutil.rmtree(pictures)
    print(f"{gif.name}: {len(frames) / FPS:.0f} s, {gif.stat().st_size // 1024} KiB", flush=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lem", default="lem")
    parser.add_argument("--out", default=ROOT / "demo/out", type=Path)
    parser.add_argument("--only", default=",".join(list(SCENES) + ["folder"]))
    parser.add_argument("--themes", default="dark")
    options = parser.parse_args()
    options.out.mkdir(parents=True, exist_ok=True)
    for scene in options.only.split(","):
        for theme in options.themes.split(","):
            for look in SCENE_LOOKS.get(scene, [None]):
                for animation in SCENE_ANIMATIONS.get(scene, [None]):
                    record(scene, theme, options.lem, options.out, look, animation)


main()
