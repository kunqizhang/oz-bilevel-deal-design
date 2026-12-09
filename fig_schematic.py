"""Fig. 1: (a) structure of an OZ deal, with the property test drawn as a ratio that out-of-zone
assets dilute; (b) the bilevel (leader-follower) problem. Drawn at print size (165 mm = 6.5 in wide),
so font sizes are final: 8 pt labels, 9 pt box titles, 10 pt panel titles."""
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle, FancyArrowPatch

plt.rcParams.update({"font.family": "Liberation Sans", "pdf.fonttype": 42, "ps.fonttype": 42,
                     "mathtext.fontset": "custom", "mathtext.rm": "Liberation Sans",
                     "mathtext.it": "Liberation Sans:italic", "mathtext.bf": "Liberation Sans:bold"})
INK, GREY, LIGHT = "#222222", "#6E6E6E", "#E3E3E3"
FS, FSB, FST = 8.0, 9.0, 10.0   # labels, box titles, panel titles


def box(ax, x, y, w, h, text="", fc="white", ec=INK, lw=0.7, ls="-", fs=FS, bold=False, va="center", dy=0):
    ax.add_patch(Rectangle((x, y), w, h, fc=fc, ec=ec, lw=lw, ls=ls))
    if text:
        ty = y + h / 2 + dy if va == "center" else y + h - 2.5
        ax.text(x + w / 2, ty, text, ha="center", va=va, fontsize=fs,
                fontweight="bold" if bold else "normal", color=INK, linespacing=1.3)


def arrow(ax, p0, p1, text="", tpos=None, ha="center", ls="-", rad=0.0, fs=FS):
    ax.add_patch(FancyArrowPatch(p0, p1, arrowstyle="-|>", mutation_scale=7, color=INK, lw=0.7,
                                 linestyle=ls, shrinkA=0, shrinkB=0, connectionstyle=f"arc3,rad={rad}"))
    if text:
        ax.text(*tpos, text, fontsize=fs, ha=ha, va="center", color=INK, linespacing=1.3)


W_IN, H_IN = 6.5, 128 / 25.4
fig = plt.figure(figsize=(W_IN, H_IN))
H_A, H_B = 84.0, 44.0          # panel heights in mm (total 128 mm)

# ---------------- (a) structure and flows; axis units are millimetres of the printed figure
ax = fig.add_axes([0, H_B / (H_A + H_B), 1, H_A / (H_A + H_B)])
ax.set_xlim(0, 165); ax.set_ylim(0, H_A); ax.axis("off")
ax.text(1, 81.5, "(a) Structure and flows", fontsize=FST, fontweight="bold", va="center")

box(ax, 1, 38, 27, 15, "Transportation\nagency", fs=FSB, bold=True)
box(ax, 51, 2, 67, 74, lw=1.0)
ax.text(84.5, 71.5, "Special-purpose vehicle (SPV)", ha="center", va="center", fontsize=FSB, fontweight="bold")
box(ax, 54, 45, 30, 22, "In-zone assets ($Z$)\n\ne.g., station air rights,\nbus depot", fc=LIGHT, ec=GREY, lw=0.5)
box(ax, 85, 45, 30, 22, "Out-of-zone assets ($N$)\n\ne.g., outer-station\nretail; in-kind works $\\kappa$", ec=GREY, lw=0.5, ls=":")

# property test as two ratio bars, one passing and one failing: in-zone share (K_Z + L) vs. out-of-zone share (K_N + kappa)
ax.text(84.5, 40.5, "Property test, applied to the whole SPV", ha="center", va="center", fontsize=FS, fontweight="bold")
bx, bw, bh = 66, 48, 5
x70 = bx + 0.7 * bw
for by, share, lab in ((28.5, 0.80, "passes"), (19.5, 0.60, "fails")):
    ax.add_patch(Rectangle((bx, by), bw * share, bh, fc=LIGHT, ec=GREY, lw=0.5))
    ax.add_patch(Rectangle((bx + bw * share, by), bw * (1 - share), bh, fc="white", ec=GREY, lw=0.5, hatch="////"))
    ax.text(bx - 1.5, by + bh / 2, lab, ha="right", va="center", fontsize=FS)
ax.text(bx + bw * 0.80 / 2, 28.5 + bh / 2, "$K_Z + L$ (in zone)", ha="center", va="center", fontsize=FS)
ax.text(bx + bw * 0.80 + bw * 0.20 / 2, 28.5 + bh + 2.0, "$K_N + \\kappa$", ha="center", va="center", fontsize=FS)
ax.plot([x70, x70], [18.5, 28.5 + bh + 1.0], color=INK, lw=0.8, ls=(0, (2, 1.5)))
ax.text(x70 - 1.0, 28.5 + bh + 2.4, "70%", ha="right", va="center", fontsize=FS)
ax.text(84.5, 10.5, "More out-of-zone assets dilute the in-zone share;\nbelow 70%, the benefit is lost on every asset.\n"
        "Income test: in-zone share of gross income $\\geq$ 50%.", ha="center", va="center", fontsize=FS, linespacing=1.3)

box(ax, 137, 38, 27, 15, "Investor\n(through a QOF)", fs=FSB, bold=True)
box(ax, 137, 65, 27, 10, "U.S. Treasury", fs=FSB, bold=True)
box(ax, 137, 5, 27, 12, "Senior lenders\n(incl. TIFIA)")
arrow(ax, (28, 49), (51, 49), "land, air rights:\nbundle $x$", (39.5, 55.5))
arrow(ax, (51, 42), (28, 42), "ground rent $P$,\nrevenue share $s$,\nin-kind works $\\kappa$", (39.5, 33))
arrow(ax, (137, 49), (118, 49), "equity $E$", (127.5, 51.6))
arrow(ax, (118, 42), (137, 42), "income and\nsale proceeds", (127.5, 36.5))
arrow(ax, (137, 11), (118, 11), "debt $D$", (127.5, 14.5))
arrow(ax, (158, 65), (158, 53), "OZ benefit $\\chi B$;\n$\\chi = 1$ only if\nboth tests pass", (156.5, 58.8), ha="right", ls=(0, (3, 2)))

# ---------------- (b) the bilevel problem
ax2 = fig.add_axes([0, 0, 1, H_B / (H_A + H_B)])
ax2.set_xlim(0, 165); ax2.set_ylim(0, H_B); ax2.axis("off")
ax2.text(1, 41, "(b) The agency designs the deal anticipating the investor's response", fontsize=FST, fontweight="bold", va="center")
specs = [(1, 46, "Agency (leader)", "chooses the design $a = (x, P, s, \\kappa)$\nto maximize its value $W$"),
         (59, 46, "Investor (follower)", "one investor or $n$ bidders (Prop. 2);\nchooses scale $m$ or declines\nto maximize $\\Pi^{OZ} = \\Pi^{c} + \\chi B$"),
         (117, 47, "OZ tests $\\chi(a, m)$", "pass: benefit on every asset\nfail: no benefit on any asset,\nso a smaller deal or none")]
for x0, w, title, body in specs:
    box(ax2, x0, 11, w, 24)
    ax2.text(x0 + w / 2, 30.5, title, ha="center", va="center", fontsize=FSB, fontweight="bold")
    ax2.text(x0 + w / 2, 20, body, ha="center", va="center", fontsize=FS, linespacing=1.3)
arrow(ax2, (47, 23), (59, 23), "$a$", (53, 25.5))
arrow(ax2, (105, 23), (117, 23), "$m$", (111, 25.5))
ax2.plot([82, 82, 24], [11, 6, 6], color=INK, lw=0.7, ls=(0, (3, 2)))
arrow(ax2, (24, 6), (24, 11), ls=(0, (3, 2)))
ax2.text(53, 2.2, "best response $m^{*}(a)$, anticipated by the agency", ha="center", va="center", fontsize=FS)

for ext in ("png", "pdf", "eps"):
    fig.savefig(f"out/Figure_1.{ext}", dpi=600 if ext == "png" else None)
plt.close(fig)
print("saved")
