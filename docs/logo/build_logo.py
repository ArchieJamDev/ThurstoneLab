"""
ThurstoneLab logo: builds the module icon, the jamovi ribbon icon and the
light/dark README logos as SVG, in the suite's visual system (MokkenLab,
EGAnetLab, PLSsemLab): a 256 px rounded tile (#F4F7FB), white shapes with
thick strokes in blue (#6B9DE8) and amber (#E6AC40), grey connectors (#9F9F9F)
with round caps, and the wordmark with the method name in blue.

The mark is a forced-choice block of three statements (squares, as the items
of the suite) joined by its three paired comparisons; amber is the chosen one.

ES: Logo de ThurstoneLab: genera el icono del módulo, el icono de la cinta de
jamovi y los logos claro y oscuro del README con el sistema visual de la
suite. El símbolo es un bloque de elección forzada con tres afirmaciones
(cuadros) unidas por sus tres comparaciones por pares; la elegida, en ámbar.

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
THEMES = {
    "light": dict(fill="#FFFFFF", text="#1F2A44", accent="#4A86E0", tagline="#5B6B85"),
    "dark": dict(fill="#1E2533", text="#E8EDF5", accent="#7FA9EC", tagline="#A9B4C7"),
}


def square(cx, cy, side, sw, colour, fill):
    return (f'  <rect x="{cx - side / 2:g}" y="{cy - side / 2:g}" width="{side:g}" height="{side:g}" '
            f'fill="{fill}" stroke="{colour}" stroke-width="{sw:g}"/>\n')


def path(points, colour, sw):
    pts = " ".join(f"{x:.1f},{y:.1f}" for x, y in points)
    return (f'  <polyline points="{pts}" fill="none" stroke="{colour}" stroke-width="{sw:g}" '
            'stroke-linecap="round" stroke-linejoin="round"/>\n')


def triad(cx, half, top, low, side, sw, swl, fill):
    """The three paired comparisons inside a block of three.
    ES: Las tres comparaciones por pares de un bloque de tres."""
    a, b, c = (cx, top), (cx - half, low), (cx + half, low)
    out = path([a, b, c, a], GREY, swl)
    return out + square(*b, side, sw, BLUE, fill) + square(*c, side, sw, BLUE, fill) + square(*a, side, sw, AMBER, fill)


# Geometry per format; the ribbon keeps strokes of 3 units on a 74 x 44 grid.
# ES: Geometría por formato; la cinta usa trazos de 3 en una cuadrícula de 74 x 44.
GEOMETRY = {
    "tile": (128, 62, 76, 180, 40, 13, 11.6),
    "ribbon": (37, 18, 10, 34, 9, 3, 3),
    "logo": (132, 52, 66, 160, 30, 11.5, 10.8),
}


def draw(fmt, fill="#FFFFFF"):
    return triad(*GEOMETRY[fmt], fill)


def icon():
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 256 256" width="256" height="256" '
            f'role="img" aria-label="{NAME}">\n  <title>{NAME}</title>\n'
            '  <rect x="6" y="6" width="244" height="244" rx="52" fill="#F4F7FB" stroke="#D5DEEA" stroke-width="2"/>\n'
            f'{draw("tile")}</svg>\n')


def ribbon():
    return ('<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">\n'
            f'{draw("ribbon")}</svg>\n')


def logo(theme):
    t = THEMES[theme]
    w = 250 + WIDTH + 10 - 32
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {w} 230" width="{w}" height="230" '
            f'role="img" aria-label="{NAME}">\n  <title>{NAME}</title>\n  <g transform="translate(-32 0)">\n'
            f'{draw("logo", t["fill"])}'
            f'  <text x="250" y="128" font-family="{FONT}" font-size="94" font-weight="700" textLength="{WIDTH}" '
            f'lengthAdjust="spacing" fill="{t["text"]}" letter-spacing="-1"><tspan fill="{t["accent"]}">Thurstone</tspan>Lab</text>\n'
            f'  <text x="254" y="172" font-family="{FONT}" font-size="27" fill="{t["tagline"]}" textLength="{WIDTH - 6}" '
            f'lengthAdjust="spacing">{TAGLINE}</text>\n  </g>\n</svg>\n')


if __name__ == "__main__":
    icons = OUT.parent.parent / "jamovi" / "icons"
    icons.mkdir(parents=True, exist_ok=True)
    (OUT / "thurstonelab-icon.svg").write_text(icon(), encoding="utf-8")
    (icons / "thurstonelab.svg").write_text(ribbon(), encoding="utf-8")
    (OUT / "thurstonelab-logo.svg").write_text(logo("light"), encoding="utf-8")
    (OUT / "thurstonelab-logo-dark.svg").write_text(logo("dark"), encoding="utf-8")
