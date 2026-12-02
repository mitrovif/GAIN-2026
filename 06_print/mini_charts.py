"""Narrow charts for the empty left column of table pages without an Annual Report figure (2 Dec 2026, Filip).
46 mm wide, drawn in a 150-unit viewBox; each builder fits its items into the height of the text beside it, so a page never grows."""
import re
W = 150.0
MM = 46.0 / W                      # mm per unit
NAVY, C_D, I_D, GREY, LG = "#1d2c5b", "#3d6cc0", "#4cc3c9", "#8d96a8", "#e4e6ea"
FONT = "font-family=\"'Avenir Next', Avenir, 'Helvetica Neue', Arial, sans-serif\""


def _e(s):
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def _wrap(s, n):
    out, cur = [], ""
    for w in str(s).split():
        if len(cur) + len(w) + (1 if cur else 0) > n:
            out.append(cur); cur = w
        else:
            cur = (cur + " " + w) if cur else w
    if cur:
        out.append(cur)
    return out or [""]


def _num(v):
    try:
        return float(str(v).replace(",", "").rstrip("*"))
    except Exception:
        return 0.0


class Fig:
    def __init__(self):
        self.p, self.y = [], 0.0

    def title(self, s):
        for ln in _wrap(s.upper(), 30):
            self.y += 8.2
            self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="6.6" font-weight="700" letter-spacing=".3" fill="{NAVY}">{_e(ln)}</text>')
        self.y += 4

    def big(self, n, text, color=NAVY):
        self.y += 27
        self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="31" font-weight="700" fill="{color}">{_e(n)}</text>')
        for ln in _wrap(text, 34):
            self.y += 8.4
            self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="7" fill="#2c3550">{_e(ln)}</text>')
        self.y += 7

    def bars(self, items, color=C_D, suffix="", vmax=None, lab_n=34):
        vmax = vmax or max([v for _, v in items] + [1])
        for k, v in items:
            for ln in _wrap(k, lab_n)[:2]:
                self.y += 7.6
                self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="6.6" fill="#2c3550">{_e(ln)}</text>')
            self.y += 2
            w = max(1.5, (W - 24) * v / vmax)
            self.p.append(f'<rect x="0" y="{self.y:.1f}" width="{w:.1f}" height="5.6" rx="1" fill="{color}"/>')
            self.p.append(f'<text x="{w + 3:.1f}" y="{self.y + 4.8:.1f}" font-size="6.8" font-weight="700" fill="{NAVY}">{_e(str(int(v)) if float(v).is_integer() else v)}{suffix}</text>')
            self.y += 7.4
        self.y += 3

    def pairs(self, items, names=("Country-led", "Institution-led"), cols=(C_D, I_D), lab_n=34):
        vmax = max([max(a, b) for _, a, b in items] + [1])
        self.legend(list(zip(names, cols)))
        for k, a, b in items:
            for ln in _wrap(k, lab_n)[:2]:
                self.y += 7.6
                self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="6.6" fill="#2c3550">{_e(ln)}</text>')
            self.y += 1.6
            for v, c in ((a, cols[0]), (b, cols[1])):
                self.y += 1.4
                w = max(1.2, (W - 24) * v / vmax)
                self.p.append(f'<rect x="0" y="{self.y:.1f}" width="{w:.1f}" height="4.2" rx="1" fill="{c}"/>')
                self.p.append(f'<text x="{w + 3:.1f}" y="{self.y + 3.9:.1f}" font-size="6.2" font-weight="700" fill="{NAVY}">{int(v)}</text>')
                self.y += 4.2
            self.y += 3.4
        self.y += 3

    def split(self, rows, names, cols):
        """rows: [(label, [v1, v2, ...])] as 100 per cent bars."""
        self.legend(list(zip(names, cols)))
        for k, vs in rows:
            tot = sum(vs) or 1
            self.y += 7.6
            self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="6.6" fill="#2c3550">{_e(k)}</text>')
            self.y += 2; x = 0
            for v, c in zip(vs, cols):
                w = W * v / tot
                if w > 0:
                    self.p.append(f'<rect x="{x:.1f}" y="{self.y:.1f}" width="{w:.1f}" height="9" fill="{c}"/>')
                    if w > 9:
                        fg = NAVY if c in (LG, I_D) else "#fff"
                        self.p.append(f'<text x="{x + 2.5:.1f}" y="{self.y + 6.6:.1f}" font-size="6.6" font-weight="700" fill="{fg}">{int(v)}</text>')
                x += w
            self.y += 12
        self.y += 2

    def legend(self, items):
        x = 0; self.y += 7
        for n, c in items:
            wd = 9 + len(n) * 3.05
            if x > 0 and x + wd > W:
                x = 0; self.y += 8
            self.p.append(f'<rect x="{x:.1f}" y="{self.y - 5:.1f}" width="5" height="5" rx="1" fill="{c}"/>'
                          f'<text x="{x + 7:.1f}" y="{self.y:.1f}" font-size="6.2" fill="#2c3550">{_e(n)}</text>')
            x += wd + 5
        self.y += 3

    def note(self, s):
        for ln in _wrap(s, 40):
            self.y += 7.4
            self.p.append(f'<text x="0" y="{self.y:.1f}" font-size="6.2" font-style="italic" fill="#5f6b87">{_e(ln)}</text>')

    def svg(self):
        h = self.y + 3
        return (f'<svg viewBox="0 0 {W:.0f} {h:.1f}" width="46mm" {FONT} xmlns="http://www.w3.org/2000/svg">' + "".join(self.p) + "</svg>", h * MM)


def fit(build, items, max_mm, keep=3):
    """Largest number of items (at least `keep`) whose figure fits max_mm."""
    for n in range(len(items), keep - 1, -1):
        svg, h = build(items[:n])
        if h <= max_mm:
            return svg, h
    return "", 0
