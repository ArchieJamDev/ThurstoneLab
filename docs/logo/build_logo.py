"""
ThurstoneLab logo: builds the module icon, the jamovi ribbon icon and the
light/dark README logos as SVG, in the suite's visual system (MokkenLab,
EGAnetLab, PLSsemLab): a 256 px rounded tile (#F4F7FB), blue (#6B9DE8), amber
(#E6AC40) and grey (#9F9F9F) strokes with round caps, and the wordmark with
the method name in blue.

The mark is a forced-choice block of three statements: the one that describes
the person most (amber, plus), the one that describes them least (blue, minus)
and the one left without a mark. In the README logo it runs from the top of
the name to the bottom of the tagline and never beyond them.

ES: Logo de ThurstoneLab: genera el icono del módulo, el icono de la cinta de
jamovi y los logos claro y oscuro del README con el sistema visual de la
suite. El símbolo es un bloque de elección forzada con tres afirmaciones: la
que más describe a la persona (ámbar, más), la que menos (azul, menos) y la
que queda sin marcar. En el logo del README va de lo más alto del nombre a lo
más bajo del eslogan, sin sobresalir.

Run: python3 docs/logo/build_logo.py   (writes the SVGs next to this file and
jamovi/icons/thurstonelab.svg, the file declared under menuIcons:)
"""
from pathlib import Path

OUT = Path(__file__).resolve().parent
BLUE, AMBER, GREY = "#6B9DE8", "#E6AC40", "#9F9F9F"
FONT = "Segoe UI, Helvetica Neue, Arial, sans-serif"
NAME = "ThurstoneLab"
TAGLINE = "Forced-choice Thurstonian IRT scoring for jamovi"
WIDTH = 650  # wordmark width. ES: ancho del nombre.
# Top of the capitals of the name and bottom of the descenders of the tagline.
# ES: Borde superior de las mayúsculas del nombre e inferior del eslogan.
TOP, BOTTOM = 62, 177.5
THEMES = {
    "light": dict(fill="#FFFFFF", text="#1F2A44", accent="#4A86E0", tagline="#5B6B85"),
    "dark": dict(fill="#1E2533", text="#E8EDF5", accent="#7FA9EC", tagline="#A9B4C7"),
}


def path(d, colour, sw):
    return (f'  <path d="{d}" fill="none" stroke="{colour}" stroke-width="{sw:.2f}" '
            'stroke-linecap="round" stroke-linejoin="round"/>\n')


def mark(x, y, w, h, gap, sw, fill="#FFFFFF"):
    """The block inside a box; x, y, w and h are its outer edges, strokes included.
    ES: El bloque dentro de una caja; las medidas incluyen los trazos."""
    side = (h - 2 * gap) / 3
    out = ""
    for i, colour in enumerate((AMBER, GREY, BLUE)):
        top = y + i * (side + gap)
        cx, cy, arm = x + side / 2, top + side / 2, side * 0.25
        out += path(f"M{x + side + gap + sw / 2:.2f} {cy:.2f}H{x + w - sw / 2:.2f}", GREY, sw)
        if colour == GREY:
            edge = sw * 0.7
            out += (f'  <rect x="{x + edge / 2:.2f}" y="{top + edge / 2:.2f}" width="{side - edge:.2f}" '
                    f'height="{side - edge:.2f}" rx="{side * 0.12:.2f}" fill="{fill}" stroke="{GREY}" '
                    f'stroke-width="{edge:.2f}"/>\n')
            continue
        out += (f'  <rect x="{x:.2f}" y="{top:.2f}" width="{side:.2f}" height="{side:.2f}" '
                f'rx="{side * 0.18:.2f}" fill="{colour}"/>\n')
        upright = f"M{cx:.2f} {cy - arm:.2f}V{cy + arm:.2f}" if colour == AMBER else ""
        out += path(f"M{cx - arm:.2f} {cy:.2f}H{cx + arm:.2f}{upright}", fill, sw * 0.65)
    return out


def icon():
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 256 256" width="256" height="256" '
            f'role="img" aria-label="{NAME}">\n  <title>{NAME}</title>\n'
            '  <rect x="6" y="6" width="244" height="244" rx="52" fill="#F4F7FB" stroke="#D5DEEA" stroke-width="2"/>\n'
            f'{mark(41, 55.5, 174, 145, 14.5, 11)}</svg>\n')


def ribbon():
    # jamovi's Analyses ribbon (menuIcons): viewBox 74 x 44, squares of 11 units.
    # ES: Cinta de análisis de jamovi: 74 x 44, cuadros de 11 unidades.
    return ('<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">\n'
            f'{mark(13, 2, 48, 40, 3.5, 3)}</svg>\n')


def logo(theme):
    t = THEMES[theme]
    # The mark ends 24 units before the name; 14 units of margin on each side.
    # ES: El símbolo termina 24 unidades antes del nombre; margen lateral de 14.
    left, right = 88, 226
    w = 250 + WIDTH + 14 - (left - 14)
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{left - 14} 0 {w} 230" width="{w}" height="230" '
            f'role="img" aria-label="{NAME}">\n  <title>{NAME}</title>\n'
            f'{mark(left, TOP, right - left, BOTTOM - TOP, 11.55, 9, t["fill"])}'
            f'  <text x="250" y="128" font-family="{FONT}" font-size="94" font-weight="700" textLength="{WIDTH}" '
            f'lengthAdjust="spacing" fill="{t["text"]}" letter-spacing="-1"><tspan fill="{t["accent"]}">Thurstone</tspan>Lab</text>\n'
            f'  <text x="254" y="172" font-family="{FONT}" font-size="27" fill="{t["tagline"]}" textLength="{WIDTH - 6}" '
            f'lengthAdjust="spacing">{TAGLINE}</text>\n</svg>\n')


if __name__ == "__main__":
    icons = OUT.parent.parent / "jamovi" / "icons"
    icons.mkdir(parents=True, exist_ok=True)
    (OUT / "thurstonelab-icon.svg").write_text(icon(), encoding="utf-8")
    (icons / "thurstonelab.svg").write_text(ribbon(), encoding="utf-8")
    (OUT / "thurstonelab-logo.svg").write_text(logo("light"), encoding="utf-8")
    (OUT / "thurstonelab-logo-dark.svg").write_text(logo("dark"), encoding="utf-8")
