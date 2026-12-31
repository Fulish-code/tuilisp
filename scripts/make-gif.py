"""Draw the frames written by scripts/demo-frames.lisp as an animated GIF.

    python scripts/make-gif.py frames.jsonl docs/images/live.gif

Needs Pillow and a monospaced TrueType font with box drawing (Cascadia Mono or DejaVu Sans Mono).
"""

import json
import sys

from PIL import Image, ImageDraw, ImageFont

CELL_W, CELL_H, PAD = 9, 19, 10
BACKGROUND, FOREGROUND = "#15171e", "#c9d1e3"
COLORS = {
    "black": "#2a2e3a", "red": "#e5566d", "green": "#8cc265", "yellow": "#e2b45f",
    "blue": "#5b8def", "magenta": "#c277dd", "cyan": "#42b9c5", "gray": "#aab2c5",
    "dark-gray": "#646c82", "light-red": "#ff7a8a", "light-green": "#a9dc86",
    "light-yellow": "#f8d675", "light-blue": "#82aaff", "light-magenta": "#dfa0f3",
    "light-cyan": "#6fe0ea", "white": "#f1f4fb",
}
FONTS = ["C:/Windows/Fonts/CascadiaMono.ttf",
         "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"]


def load_font():
    for path in FONTS:
        try:
            return ImageFont.truetype(path, 15)
        except OSError:
            pass
    sys.exit("No font found: add the path of a monospaced font to FONTS.")


def draw_block(draw, char, x, y, color):
    """Block elements as rectangles, so that they join without gaps. True if CHAR is one."""
    code = ord(char)
    if 0x2581 <= code <= 0x2588:        # lower eighths, up to the full block
        top = y + CELL_H - round(CELL_H * (code - 0x2580) / 8)
        draw.rectangle([x, top, x + CELL_W - 1, y + CELL_H - 1], fill=color)
    elif 0x2589 <= code <= 0x258F:      # left eighths
        width = round(CELL_W * (0x2590 - code) / 8)
        draw.rectangle([x, y, x + width - 1, y + CELL_H - 1], fill=color)
    else:
        return False
    return True


def draw_braille(draw, char, x, y, color):
    """A braille pattern as its eight dots, which fonts draw too small or not at all. True if CHAR
    is one."""
    bits = ord(char) - 0x2800
    if not 0 <= bits <= 0xFF:
        return False
    places = [(0, 0), (0, 1), (0, 2), (1, 0), (1, 1), (1, 2), (0, 3), (1, 3)]
    for bit, (column, row) in enumerate(places):
        if bits >> bit & 1:
            left, top = x + 1 + column * 4, y + 1 + row * 5
            draw.ellipse([left, top, left + 2, top + 2], fill=color)
    return True


def picture(frame, font):
    columns = frame.get("columns", 100)
    rows = len(frame["cells"]) // columns
    image = Image.new("RGB", (columns * CELL_W + 2 * PAD, rows * CELL_H + 2 * PAD), BACKGROUND)
    draw = ImageDraw.Draw(image)
    cursor = tuple(frame["cursor"])
    for index, (char, fg, bg, reversed_) in enumerate(frame["cells"]):
        row, column = divmod(index, columns)
        x, y = PAD + column * CELL_W, PAD + row * CELL_H
        fg = COLORS.get(fg, FOREGROUND)
        bg = COLORS.get(bg, BACKGROUND)
        if reversed_ or (column, row) == cursor:
            fg, bg = bg, fg
        if bg != BACKGROUND:
            draw.rectangle([x, y, x + CELL_W - 1, y + CELL_H - 1], fill=bg)
        if (char != " " and not draw_block(draw, char[0], x, y, fg)
                and not draw_braille(draw, char[0], x, y, fg)):
            draw.text((x, y), char, font=font, fill=fg)
    return image


def main(source, target):
    font = load_font()
    with open(source, encoding="utf-8") as stream:
        frames = [json.loads(line) for line in stream]
    pictures = [picture(frame, font) for frame in frames]
    # One palette, from the frame in the middle, so that the colors do not shimmer between frames.
    palette = pictures[len(pictures) // 2].quantize(colors=64, dither=Image.Dither.NONE)
    images = [image.quantize(palette=palette, dither=Image.Dither.NONE) for image in pictures]
    images[0].save(target, save_all=True, append_images=images[1:],
                   duration=[frame["ms"] for frame in frames], loop=0, optimize=True)


if __name__ == "__main__":
    main(*sys.argv[1:3])
