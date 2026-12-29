#!/usr/bin/env python3
"""The picture that GitHub shows when someone shares the link: demo/out/social.png.

    python3 demo/record.py --only edit && python3 demo/social.py
"""
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

OUT = Path(__file__).resolve().parent / "out"
FONT = "/usr/share/fonts/TTF/JetBrainsMono-%s.ttf"
image = Image.new("RGB", (1280, 640), (18, 18, 20))
draw = ImageDraw.Draw(image)


def text(y, words, size, color, kind="Regular"):
    draw.text((56, y), words, font=ImageFont.truetype(FONT % kind, size), fill=color)


text(150, "lem-acp", 76, (240, 243, 248), "Bold")
text(270, "Chat with coding", 32, (214, 218, 226))
text(314, "agents inside Lem", 32, (214, 218, 226))
text(400, "Claude, OpenCode and", 20, (150, 156, 168))
text(430, "any agent that speaks ACP", 20, (150, 156, 168))
text(480, "Common Lisp, MIT", 20, (244, 200, 108))
shot = Image.open(OUT / "edit-dark.png").convert("RGB")
shot = shot.resize((720, round(shot.height * 720 / shot.width)), Image.LANCZOS)
image.paste(shot, (504, (640 - shot.height) // 2))
image.save(OUT / "social.png", optimize=True)
