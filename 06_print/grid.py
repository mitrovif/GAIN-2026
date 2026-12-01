import re, html as H
def grid(path):
    h = open(path, encoding="utf-8").read()
    cap = re.search(r"<caption.*?>(.*?)</caption>", h, flags=re.S)
    cap = H.unescape(re.sub(r"<[^>]+>", "", cap.group(1))).strip() if cap else ""
    def part(tag):
        m = re.search(rf"<{tag}>(.*?)</{tag}>", h, flags=re.S)
        if not m: return []
        rows = re.findall(r"<tr[^>]*>(.*?)</tr>", m.group(1), flags=re.S)
        out, pend = [], {}
        for r in rows:
            cells = [(int((re.search(r'rowspan="(\d+)"', a) or [0, 1])[1]), int((re.search(r'colspan="(\d+)"', a) or [0, 1])[1]),
                      H.unescape(re.sub(r"<[^>]+>", "", inner)).strip()) for a, inner in re.findall(r"<t[hd]\s*([^>]*)>(.*?)</t[hd]>", r, flags=re.S)]
            row, j, k = [], 0, 0
            while k < len(cells) or j in pend:
                if j in pend:
                    t, left = pend[j]; row.append(t)
                    if left > 1: pend[j] = (t, left - 1)
                    else: del pend[j]
                    j += 1; continue
                rs, cs, t = cells[k]; k += 1
                for c in range(cs):
                    row.append(t)
                    if rs > 1: pend[j] = (t, rs - 1)
                    j += 1
            out.append(row)
        return out
    return cap, part("thead"), part("tbody"), part("tfoot")
if __name__ == "__main__":
    import sys
    for p in sys.argv[1:]:
        cap, hd, bd, ft = grid(p)
        print("###", cap)
        for r in hd: print("H|", " | ".join(r))
        for r in bd: print(" |", " | ".join(r))
