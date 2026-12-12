"""执行 catbox.lsp -> 输出 catbox.dxf (真 CAD 图) 与 catbox.pdf (4 页 A4 1:1)。

用法: python3 tools/build_catbox.py [--lsp catbox.lsp] [--outdir .]
"""

import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import lispkit  # noqa: E402

SHEETS = [(0.0, 0.0), (230.0, 0.0), (460.0, 0.0), (690.0, 0.0)]
W, H = 210.0, 297.0


def _attr(pairs, code, default=None):
    for c, v in pairs:
        if c == code:
            return v
    return default


def _pt(v):
    if isinstance(v, (list, tuple)):
        return (float(v[0]), float(v[1]))
    return (float(v), 0.0)


def build_dxf(entities, layers, path):
    import ezdxf
    from ezdxf import units

    doc = ezdxf.new("R2000", setup=False)
    doc.units = units.MM
    doc.header["$INSUNITS"] = 4
    doc.header["$LUNITS"] = 2

    palette = {"CUT": 7, "ENGRAVE": 4, "DRILL": 1, "TEXT": 3, "A4_FRAME": 8}
    for name in palette:
        if name not in doc.layers:
            doc.layers.add(name, color=layers.get(name, palette[name]))
    doc.layers.get("0").dxf.color = 7

    msp = doc.modelspace()
    for e in entities:
        t, p = e["type"], e["pairs"]
        lay = str(_attr(p, 8, "0"))
        if lay not in doc.layers:
            doc.layers.add(lay, color=layers.get(lay, 7))
        att = {"layer": lay}
        if t == "LINE":
            msp.add_line(_pt(_attr(p, 10)), _pt(_attr(p, 11)), dxfattribs=att)
        elif t == "CIRCLE":
            msp.add_circle(_pt(_attr(p, 10)), float(_attr(p, 40, 1.0)), dxfattribs=att)
        elif t == "TEXT":
            txt = str(_attr(p, 1, ""))
            if not txt.strip():
                continue
            msp.add_text(txt, height=float(_attr(p, 40, 3.2)),
                         dxfattribs=dict(att, insert=_pt(_attr(p, 10))))
        elif t == "LWPOLYLINE":
            pts, cur = [], None
            for c, v in p:
                if c == 10:
                    cur = [_pt(v)[0], _pt(v)[1], 0.0]
                    pts.append(cur)
                elif c == 42 and cur is not None:
                    cur[2] = float(v or 0.0)
            closed = bool(int(_attr(p, 70, 0)) & 1)
            if pts:
                msp.add_lwpolyline(pts, format="xyb", close=closed, dxfattribs=att)
        elif t == "ARC":
            msp.add_arc(_pt(_attr(p, 10)), float(_attr(p, 40, 1.0)),
                        float(_attr(p, 50, 0.0)), float(_attr(p, 51, 360.0)), dxfattribs=att)

    doc.saveas(path)
    return len(doc.modelspace())


def build_pdf(doc_path, pdf_path, dpi=200):
    import ezdxf
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from ezdxf.addons.drawing import Frontend, RenderContext
    from ezdxf.addons.drawing.matplotlib import MatplotlibBackend

    from matplotlib.backends.backend_pdf import PdfPages

    doc = ezdxf.readfile(doc_path)
    # 白底渲染: ACI 7 在 CAD 里是"白/黑自适应", 转 PDF 时必须改成深灰, 否则看不见。
    for layer in doc.layers:
        if layer.dxf.color in (7, 0):
            layer.dxf.color = 250
    pdf = PdfPages(pdf_path)

    for i, (x0, y0) in enumerate(SHEETS, 1):
        fig = plt.figure(figsize=(W / 25.4, H / 25.4))
        ax = fig.add_axes([0, 0, 1, 1])
        ax.set_axis_off()
        ctx = RenderContext(doc)
        backend = MatplotlibBackend(ax)
        Frontend(ctx, backend).draw_layout(doc.modelspace(), finalize=False)
        ax.set_xlim(x0, x0 + W)
        ax.set_ylim(y0, y0 + H)
        ax.set_aspect("equal")
        pdf.savefig(fig, dpi=dpi)
        plt.close(fig)

    pdf.close()
    return len(SHEETS)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--lsp", default="catbox.lsp")
    ap.add_argument("--outdir", default=".")
    args = ap.parse_args()

    m = lispkit.Machine()
    m.run(args.lsp)
    lispkit.run_command(m, "c:CATBOX")

    os.makedirs(args.outdir, exist_ok=True)
    dxf = os.path.join(args.outdir, "catbox.dxf")
    pdf = os.path.join(args.outdir, "catbox.pdf")

    n = build_dxf(m.entities, m.layers, dxf)
    print("entities: %d -> %s" % (n, dxf))
    pages = build_pdf(dxf, pdf)
    print("pages: %d -> %s" % (pages, pdf))

    from collections import Counter
    c = Counter(e["type"] for e in m.entities)
    print("by type:", dict(c))
    print("layers:", m.layers)


if __name__ == "__main__":
    main()
