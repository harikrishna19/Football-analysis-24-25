import math
import random
import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.lines import Line2D

OUT_DIR = sys.argv[1] if len(sys.argv) > 1 else "."
LOGO_DIR = sys.argv[2] if len(sys.argv) > 2 and sys.argv[2] else None
DATA_CSV = sys.argv[3] if len(sys.argv) > 3 else None
os.makedirs(OUT_DIR, exist_ok=True)
OUT = os.path.join(OUT_DIR, "bundesliga_infographic.png")
EXP = 1.83                      # Pythagorean exponent used for expected points
rng = random.Random(7)

# Clockwise from top-right: chronological order
SEASONS = ["2022/23", "2023/24", "2024/25", "2025/26"]

# Top 3 and bottom 3 (name, pts, gf, ga, wins, draws) - illustrative dummy data
TOP = {
    "2022/23": [("Bayern", 71, 55, 36, 22, 5), ("Dortmund", 71, 59, 40, 22, 5), ("Frankfurt", 68, 59, 34, 19, 11)],
    "2023/24": [("Leverkusen", 90, 73, 28, 28, 6), ("Leipzig", 73, 63, 38, 22, 7), ("Stuttgart", 73, 63, 41, 22, 7)],
    "2024/25": [("Bayern", 82, 65, 30, 25, 7), ("Leipzig", 75, 56, 29, 22, 9), ("Dortmund", 73, 57, 36, 22, 7)],
    "2025/26": [("Bayern", 79, 62, 26, 23, 10), ("Dortmund", 77, 60, 34, 22, 11), ("Leverkusen", 76, 60, 32, 23, 7)],
}
BOTTOM = {
    "2022/23": [("Bochum", 28, 30, 60, 6, 10), ("Kiel", 27, 33, 58, 7, 6), ("St. Pauli", 26, 31, 63, 6, 8)],
    "2023/24": [("Bochum", 28, 35, 60, 7, 7), ("Kiel", 26, 33, 62, 6, 8), ("St. Pauli", 21, 28, 63, 5, 6)],
    "2024/25": [("Bochum", 35, 40, 58, 9, 8), ("Kiel", 29, 36, 60, 8, 5), ("St. Pauli", 26, 34, 65, 7, 5)],
    "2025/26": [("St. Pauli", 35, 41, 57, 9, 8), ("Heidenheim", 30, 38, 59, 8, 6), ("Kiel", 25, 33, 66, 7, 4)],
}
# Mid-table (12 clubs per season): name, points; goals/record are generated
MID = {
    "2022/23": [("Leverkusen", 62), ("Freiburg", 60), ("Leipzig", 58), ("Union", 57), ("Wolfsburg", 56),
                ("Gladbach", 55), ("Hoffenheim", 54), ("Köln", 52), ("Mainz", 50), ("Stuttgart", 49),
                ("Augsburg", 47), ("Bremen", 46)],
    "2023/24": [("Dortmund", 62), ("Frankfurt", 60), ("Hoffenheim", 53), ("Heidenheim", 51), ("Bremen", 50),
                ("Freiburg", 48), ("Augsburg", 47), ("Wolfsburg", 46), ("Gladbach", 44), ("Mainz", 42),
                ("Köln", 40), ("Union", 39)],
    "2024/25": [("Leverkusen", 70), ("Frankfurt", 64), ("Stuttgart", 61), ("Hoffenheim", 57), ("Freiburg", 55),
                ("Gladbach", 52), ("Heidenheim", 50), ("Mainz", 48), ("Wolfsburg", 46), ("Augsburg", 45),
                ("Union", 43), ("Bremen", 42)],
    "2025/26": [("Leipzig", 70), ("Stuttgart", 66), ("Frankfurt", 62), ("Hoffenheim", 58), ("Freiburg", 56),
                ("Gladbach", 53), ("Mainz", 50), ("Union", 49), ("Wolfsburg", 47), ("Augsburg", 45),
                ("Köln", 43), ("Bremen", 41)],
}
# Extra season facts (dummy except the champion home figures, which match the original chart)
INFO = {
    "2022/23": dict(run=11, hgf=30, hw=71),
    "2023/24": dict(run=34, hgf=43, hw=94),
    "2024/25": dict(run=14, hgf=36, hw=71),
    "2025/26": dict(run=9, hgf=33, hw=71),
}


def make(name, pts, gf, ga, w, d):
    gd = gf - ga
    losses = 34 - w - d
    p = gf ** EXP / (gf ** EXP + ga ** EXP)
    xpts = 3 * 34 * p
    return dict(name=name, pts=pts, gf=gf, ga=ga, gd=gd, w=w, d=d, l=losses,
                wp=w / 34 * 100, xpts=xpts, dx=pts - xpts)


def build(season):
    clubs = [make(*row) for row in TOP[season] + BOTTOM[season]]
    for name, pts in MID[season]:
        d = rng.randint(4, 11)
        w = (pts - d) // 3
        d = pts - 3 * w
        gf = round(18 + pts * 0.55 + rng.randint(-4, 4))
        ga = round(45 - pts * 0.25 + rng.randint(-4, 4))
        clubs.append(make(name, pts, gf, ga, w, d))
    clubs.sort(key=lambda c: -c["pts"])   # stable: ties keep listed order
    assert len(clubs) == 18
    return clubs


def theta_for(q, idx):
    return math.radians(q * 90 + 7 + idx * (76 / 17))


def R(p):
    return 0.25 + 0.6 * (p - 20) / 70


COL_CHAMP = "#E08A1E"
COL_CL = "#059669"
COL_MID = "#9CA3AF"
COL_REL = "#DC2626"

fig = plt.figure(figsize=(12, 12), dpi=200, facecolor="white")
ax = fig.add_axes([0.2, 0.19, 0.6, 0.6], projection="polar")
ax.set_theta_zero_location("N")
ax.set_theta_direction(-1)
ax.set_ylim(0, 1.22)
ax.set_xticks([])
ax.set_rgrids([R(30), R(50), R(70), R(90)], labels=["30", "50", "70", "90"], fontsize=8, color="#6B7280")
ax.yaxis.grid(True, color="#E5E7EB", linewidth=1)
ax.spines["polar"].set_color("#E5E7EB")

all_blocks = {}
for q, season in enumerate(SEASONS):
    clubs = build(season)
    for k, c in enumerate(clubs):
        c["idx"] = 17 - k
        c["theta"] = theta_for(q, c["idx"])
        c["r"] = R(c["pts"])

    # divider between seasons
    t0 = math.radians(q * 90)
    ax.plot([t0, t0], [0, 1.2], ls="--", color="#D1D5DB", lw=0.8, zorder=0)

    # shaded bands: CL places (top) and relegation places (bottom)
    lo, hi = theta_for(q, 15) - math.radians(2.2), theta_for(q, 17) + math.radians(2.2)
    ax.bar((lo + hi) / 2, 1.2, width=hi - lo, bottom=0, color="#10B981", alpha=0.10, linewidth=0, zorder=0)
    lo, hi = theta_for(q, 0) - math.radians(2.2), theta_for(q, 2) + math.radians(2.2)
    ax.bar((lo + hi) / 2, 1.2, width=hi - lo, bottom=0, color="#EF4444", alpha=0.08, linewidth=0, zorder=0)

    # survival line: points of the 15th-placed club
    s15 = clubs[14]["pts"]
    th = np.linspace(q * math.pi / 2, q * math.pi / 2 + math.pi / 2, 60)
    ax.plot(th, [R(s15)] * 60, ls=(0, (2, 2)), color="#B45309", lw=1, zorder=2)

    # title margin bracket between 1st and 2nd
    th1, th2 = clubs[0]["theta"], clubs[1]["theta"]
    margin = clubs[0]["pts"] - clubs[1]["pts"]
    ax.plot(np.linspace(th2, th1, 30), [1.1] * 30, color="#374151", lw=1.1, zorder=3)
    ax.text((th1 + th2) / 2, 1.13, f"+{margin}" if margin else "tie", ha="center", va="bottom",
            fontsize=9, fontweight="bold", color="#374151")

    # dots
    for k, c in enumerate(clubs):
        size = float(np.clip(70 + 3.5 * c["gd"], 40, 260))
        if k == 0:
            color = COL_CHAMP
        elif k <= 3:
            color = COL_CL
        elif k >= 15:
            color = COL_REL
        else:
            color = COL_MID
        ax.scatter(c["theta"], c["r"], s=size, c=color, edgecolors="white", linewidths=1.2, zorder=4)
        if c["l"] == 0:   # unbeaten halo
            ax.scatter(c["theta"], c["r"], s=size * 1.9, facecolors="none", edgecolors="#D4A017",
                       linewidths=2.2, zorder=5)
        if k == 0:
            ax.text(c["theta"], c["r"] + 0.09, c["name"], ha="center", va="bottom", fontsize=7.5,
                    color="#111827", zorder=6)

    # text block content
    header = f"{'Club':<13}{'Pts':>4}{'GF':>4}{'GA':>4}{'GD':>5}{'Win%':>6}{'xΔ':>6}"
    lines = [season, header]
    for k, c in enumerate(clubs[:3], 1):
        lines.append(f"{k}. {c['name']:<10}{c['pts']:>4}{c['gf']:>4}{c['ga']:>4}"
                     f"{c['gd']:>+5}{c['wp']:>5.0f}%{c['dx']:>+6.1f}")
    lines.append(f"Title margin: {'tied on points' if margin == 0 else f'+{margin} pts'}")
    if clubs[0]["l"] == 0:
        lines.append(f"Unbeaten all season: {clubs[0]['w']}W {clubs[0]['d']}D 0L")
    else:
        lines.append(f"Longest unbeaten run: {INFO[season]['run']} games")
    lines.append(f"Champion home: GF {INFO[season]['hgf']}, home win {INFO[season]['hw']}%")
    lines.append(f"Survival line (15th): {s15} pts")
    lines.append("Relegated: " + ", ".join(f"{c['name']} {c['pts']}" for c in clubs[15:]))
    all_blocks[season] = "\n".join(lines)

POS = {
    "2025/26": (0.03, 0.885, "left", "top"),
    "2022/23": (0.97, 0.885, "right", "top"),
    "2024/25": (0.03, 0.12, "left", "bottom"),
    "2023/24": (0.97, 0.12, "right", "bottom"),
}
for season, (x, y, ha, va) in POS.items():
    fig.text(x, y, all_blocks[season], family="monospace", fontsize=7.6, ha=ha, va=va, linespacing=1.45,
             bbox=dict(boxstyle="round,pad=0.6", fc="#F8FAFC", ec="#D1D5DB"))

fig.text(0.5, 0.49, "One quadrant per season\nClockwise = more points\nDot size = goal difference",
         ha="center", va="center", fontsize=9, color="#6B7280", linespacing=1.6)

fig.text(0.03, 0.975, "Bundesliga title races and competitive tiers", fontsize=20, fontweight="bold",
         color="#1F2937", va="top")
fig.text(0.03, 0.935, "Points, goal difference and expected points across four seasons. "
         "Colour shows final league place.", fontsize=10.5, color="#6B7280", va="top")

handles = [
    Line2D([], [], marker="o", ls="", color=COL_CHAMP, markersize=9, label="Champion"),
    Line2D([], [], marker="o", ls="", color=COL_CL, markersize=9, label="Champions League place (2nd–4th)"),
    Line2D([], [], marker="o", ls="", color=COL_MID, markersize=9, label="Mid-table (5th–15th)"),
    Line2D([], [], marker="o", ls="", color=COL_REL, markersize=9, label="Relegated (16th–18th)"),
    Line2D([], [], marker="o", ls="", mfc="none", mec="#D4A017", mew=2, markersize=13, label="Unbeaten season"),
    Line2D([], [], ls=(0, (2, 2)), color="#B45309", label="Survival line (15th-place points)"),
    Line2D([], [], color="#374151", label="Title margin (1st vs 2nd)"),
]
fig.legend(handles=handles, loc="lower center", bbox_to_anchor=(0.5, 0.045), ncol=4, frameon=False,
           fontsize=8.5)

fig.text(0.03, 0.012, "xΔ = actual points minus expected points from goals scored/conceded "
         "(Pythagorean, exponent 1.83). Win % = wins / 34. Illustrative dummy data, not official standings.",
         fontsize=7.8, style="italic", color="#6B7280")

fig.savefig(OUT, dpi=200, facecolor="white")

for season in SEASONS:
    print(all_blocks[season])
    print()
