"""Generate src/unicode-width-data.lisp from the tables of the unicode-width crate.

Ratatui v0.30.2 gets its column widths from unicode-width 0.2.2 (Unicode 17.0). That crate's
src/tables.rs is itself generated from the Unicode data files; this script reads those tables
and writes them as Lisp vectors, so the Lisp code can use the same lookup algorithm.

Usage: python -I scripts/gen-unicode-width.py <unicode-width-0.2.2/src/tables.rs> <output file>

Only the non-CJK tables are used (Ratatui calls UnicodeWidthStr::width, never width_cjk).
"""

import re
import sys
from pathlib import Path


def block(source, name):
    """The text between `static NAME ... = [` and the closing `]);` or `];`."""
    match = re.search(r"static " + name + r"\b[^=]*=\s*(?:Align\d+\()?\[(.*?)\]\)?;\n", source, re.S)
    assert match, name
    return match.group(1)


def hex_bytes(text):
    return [int(v, 16) for v in re.findall(r"0x([0-9A-Fa-f]{2})", text)]


def ranges3(text):
    """Pairs of 3-byte little-endian code points."""
    values = hex_bytes(text)
    assert len(values) % 6 == 0
    pairs = []
    for i in range(0, len(values), 6):
        lo = values[i] | values[i + 1] << 8 | values[i + 2] << 16
        hi = values[i + 3] | values[i + 4] << 8 | values[i + 5] << 16
        pairs.append((lo, hi))
    return pairs


def merge(pairs):
    pairs = sorted(pairs)
    merged = []
    for lo, hi in pairs:
        if merged and lo <= merged[-1][1] + 1:
            merged[-1] = (merged[-1][0], max(merged[-1][1], hi))
        else:
            merged.append((lo, hi))
    return merged


def function_body(source, name):
    match = re.search(r"fn " + name + r"\(.*?\n}\n", source, re.S)
    assert match, name
    return match.group(0)


def emoji_presentation_ranges(source):
    """Expand the 1024-bit bitmaps of EMOJI_PRESENTATION_LEAVES into code point ranges."""
    body = function_body(source, "starts_emoji_presentation_seq")
    top_to_leaf = {int(t, 16): int(i) for t, i in re.findall(r"0x([0-9A-Fa-f]+) => (\d+),", body)}
    data = hex_bytes(block(source, "EMOJI_PRESENTATION_LEAVES"))
    assert len(data) == 7 * 128
    pairs = []
    for top, leaf in top_to_leaf.items():
        for byte_index in range(128):
            for bit in range(8):
                if data[leaf * 128 + byte_index] >> bit & 1:
                    cp = top << 10 | byte_index << 3 | bit
                    pairs.append((cp, cp))
    return merge(pairs)


def leaf_ranges(source, function, prefix):
    """Expand the per-256-block range lists used by two of the lookup functions."""
    body = function_body(source, function)
    pairs = []
    for top, leaf in re.findall(r"0x([0-9A-Fa-f]+) => &" + prefix + r"_(\d+),", body):
        text = block(source, f"{prefix}_{leaf}")
        values = hex_bytes(text)
        for lo, hi in zip(values[0::2], values[1::2]):
            pairs.append((int(top, 16) << 8 | lo, int(top, 16) << 8 | hi))
    return merge(pairs)


def lisp_bytes(name, values, doc, per_line=32):
    lines = []
    for i in range(0, len(values), per_line):
        lines.append("    " + " ".join(str(v) for v in values[i:i + per_line]))
    return "\n".join([
        f"(defparameter {name}",
        f"  (make-array {len(values)} :element-type '(unsigned-byte 8) :initial-contents",
        "   '(",
        *lines,
        "     ))",
        f'  "{doc}")',
        f"(declaim (type (simple-array (unsigned-byte 8) ({len(values)})) {name}))",
        "",
    ])


def lisp_ranges(name, pairs, doc, per_line=8):
    flat = [v for pair in pairs for v in pair]
    lines = []
    for i in range(0, len(flat), per_line * 2):
        lines.append("    " + " ".join(str(v) for v in flat[i:i + per_line * 2]))
    return "\n".join([
        f"(defparameter {name}",
        f"  (make-array {len(flat)} :element-type '(unsigned-byte 32) :initial-contents",
        "   '(",
        *lines,
        "     ))",
        f'  "{doc}")',
        f"(declaim (type (simple-array (unsigned-byte 32) ({len(flat)})) {name}))",
        "",
    ])


def main():
    tables, output = Path(sys.argv[1]), Path(sys.argv[2])
    source = tables.read_text(encoding="utf-8")

    version = re.search(r"UNICODE_VERSION: \(u8, u8, u8\) = \((\d+), (\d+), (\d+)\)", source).groups()
    root = hex_bytes(block(source, "WIDTH_ROOT"))
    assert len(root) == 256
    middle_len = int(re.search(r"#\[cfg\(not\(feature = \"cjk\"\)\)\]\nconst WIDTH_MIDDLE_LEN: usize = (\d+);", source).group(1))
    leaves_len = int(re.search(r"#\[cfg\(not\(feature = \"cjk\"\)\)\]\nconst WIDTH_LEAVES_LEN: usize = (\d+);", source).group(1))
    middle = hex_bytes(block(source, "WIDTH_MIDDLE"))[:middle_len * 64]
    leaves = hex_bytes(block(source, "WIDTH_LEAVES"))[:leaves_len * 32]
    assert len(middle) == middle_len * 64 and len(leaves) == leaves_len * 32
    assert max(root) < middle_len and max(middle) < leaves_len

    zero_widths = merge(ranges3(block(source, "NON_TRANSPARENT_ZERO_WIDTHS")))
    emoji_presentation = emoji_presentation_ranges(source)
    text_presentation = leaf_ranges(source, "starts_non_ideographic_text_presentation_seq", "TEXT_PRESENTATION_LEAF")
    modifier_bases = leaf_ranges(source, "is_emoji_modifier_base", "EMOJI_MODIFIER_LEAF")

    parts = [
        ";;;; src/unicode-width-data.lisp",
        ";;;;",
        ";;;; Generated by scripts/gen-unicode-width.py from the tables of unicode-width 0.2.2",
        f";;;; (Unicode {'.'.join(version)}), the version Ratatui v0.30.2 uses. Do not edit by hand.",
        ";;;;",
        ";;;; The width tables have three levels, as in the crate: the root is indexed by",
        ";;;; (cp >> 13), the middle table by (root value * 64 + ((cp >> 7) & #x3F)) and the leaves",
        ";;;; by (middle value * 32 + ((cp >> 2) & #x1F)). A leaf byte packs four 2-bit widths;",
        ";;;; the value 3 means the character needs the special handling in unicode.lisp.",
        ";;;; Range tables hold sorted, merged pairs LO HI of code points (both inclusive).",
        "",
        "(in-package #:tuilisp)",
        "",
        f"(defparameter *unicode-width-version* '({' '.join(version)})",
        '  "The Unicode version of the width tables, as a list (major minor update).")',
        "",
        lisp_bytes("*width-root*", root, "Width table, level 1."),
        lisp_bytes("*width-middle*", middle, "Width table, level 2."),
        lisp_bytes("*width-leaves*", leaves, "Width table, level 3 (four 2-bit widths per byte)."),
        lisp_ranges("*non-transparent-zero-widths*", zero_widths,
                    "Zero-width characters that are not Joining_Type=Transparent."),
        lisp_ranges("*emoji-presentation-starts*", emoji_presentation,
                    "Characters that start an emoji presentation sequence (with U+FE0F)."),
        lisp_ranges("*text-presentation-starts*", text_presentation,
                    "Non-ideographic characters that start a text presentation sequence (with U+FE0E)."),
        lisp_ranges("*emoji-modifier-bases*", modifier_bases, "Emoji_Modifier_Base characters."),
    ]
    output.write_text("\n".join(parts), encoding="utf-8", newline="\n")
    print(f"Unicode {'.'.join(version)}: {len(leaves)} leaf bytes, {len(middle)} middle, "
          f"{len(zero_widths)}+{len(emoji_presentation)}+{len(text_presentation)}+{len(modifier_bases)} ranges "
          f"written to {output}")


if __name__ == "__main__":
    main()
