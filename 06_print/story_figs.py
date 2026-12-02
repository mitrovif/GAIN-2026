"""Figures for table pages in the language of the GAIN tracker and the GAIN story (2 Dec 2026, Filip): one dot or
figure per example or country, filled = using / yes, ring = not / no, red = country-led, teal = institution-led.
Units are mm (viewBox in mm). A 'strip' runs full width under the text, a 'col' fills the empty 46 mm left column."""
NAVY, CR, IT, GR, LG, INK, MUT = "#1d2c5b", "#e8615f", "#3fb8be", "#9aa3b2", "#e4e6ea", "#2c3550", "#5f6b87"
FONT = "font-family=\"'Avenir Next', Avenir, 'Helvetica Neue', Arial, sans-serif\""


def e(s):
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def svg(W, H, body):
    return f'<svg viewBox="0 0 {W} {H:.1f}" width="{W}mm" {FONT} xmlns="http://www.w3.org/2000/svg">{body}</svg>'


def T(x, y, s, size=2.6, w=400, c=INK, a="start", ls=0):
    return f'<text x="{x:.2f}" y="{y:.2f}" font-size="{size}" font-weight="{w}" fill="{c}" text-anchor="{a}" letter-spacing="{ls}">{e(s)}</text>'


def kicker(x, y, s, c=NAVY):
    return T(x, y, s.upper(), 2.15, 700, c, ls=0.18)


def dot(x, y, r, fill=None, ring=None, sw=0.28):
    if fill:
        return f'<circle cx="{x:.2f}" cy="{y:.2f}" r="{r}" fill="{fill}"/>'
    return f'<circle cx="{x:.2f}" cy="{y:.2f}" r="{r - sw / 2:.2f}" fill="#fff" stroke="{ring}" stroke-width="{sw}"/>'


def person(x, y, s, fill):
    """A small person icon of height s with its top-left corner at x, y."""
    return (f'<circle cx="{x + s * .35:.2f}" cy="{y + s * .2:.2f}" r="{s * .19:.2f}" fill="{fill}"/>'
            f'<path d="M{x + s * .05:.2f},{y + s:.2f} v{-s * .3:.2f} a{s * .3:.2f},{s * .3:.2f} 0 0 1 {s * .6:.2f},0 v{s * .3:.2f} z" fill="{fill}"/>')


def legend(x, y, items, W, size=2.2):
    o, cx = [], x
    for lab, kind, col in items:
        w = 4 + len(lab) * size * .5
        if cx > x and cx + w > x + W:
            cx = x; y += 4
        o.append((dot(cx + 1.1, y - .75, 1.05, fill=col) if kind == "dot" else dot(cx + 1.1, y - .75, 1.05, ring=col, sw=.35) if kind == "ring"
                  else f'<rect x="{cx:.2f}" y="{y - 1.9:.2f}" width="2.4" height="2.4" rx=".4" fill="{col}"/>') + T(cx + 3.2, y, lab, size, 400, INK))
        cx += w + 3
    return "".join(o), y + 4


def dotrow(x, y, specs, per, d=2.0, r=.78):
    """specs: list of (fill, ring) per dot; wraps every `per` dots. Returns (svg, height)."""
    o = []
    for k, (f, rg) in enumerate(specs):
        cx, cy = x + (k % per) * d + r, y + (k // per) * d + r
        o.append(dot(cx, cy, r, fill=f) if f else dot(cx, cy, r, ring=rg))
    rows = (len(specs) + per - 1) // per if specs else 1
    return "".join(o), rows * d
