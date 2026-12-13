"""Bundesliga 2026/27 publication infographic.

- C3: circular dot plot of points for the four completed seasons (2022-2025),
      with the leader-to-runner-up gap marked in every quarter.
- C4: the current (2026) table, top two highlighted.
- C5: goal difference of 1st and 2nd place per season, all five seasons.
- C6: points and goal-difference gap between 1st and 2nd, per season.

Usage:
    python reprex.py OUT_DIR "" standings.csv

Standings CSV columns: team, GP, W, D, L, gf, ga, gd, Pts, Pos, Season
Season is the start year: "2022" = 2022/23, "2026" = 2026/27.
"""
import math
import os
import subprocess
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.gridspec import GridSpec
from matplotlib.lines import Line2D
from matplotlib.patches import FancyBboxPatch, Rectangle
from matplotlib.path import Path

# shield icon, used to mark each season's champion
SHIELD = Path([(-0.6, 0.7), (0.6, 0.7), (0.6, 0.05), (0.0, -0.7), (-0.6, 0.05), (-0.6, 0.7)],
              [Path.MOVETO, Path.LINETO, Path.LINETO, Path.LINETO, Path.LINETO, Path.CLOSEPOLY])

# ---------------------------------------------------------------- settings
OUT_DIR = sys.argv[1] if len(sys.argv) > 1 else "."
DATA_CSV = sys.argv[3] if len(sys.argv) > 3 else "standings.csv"
result = subprocess.run(
    ["Rscript", "pull_data.R"],
    capture_output=True, text=True, check=True
)
print(result.stdout)  # R's console output, if you want it
os.makedirs(OUT_DIR, exist_ok=True)
OUT_PNG = os.path.join(OUT_DIR, "bundesliga_infographic.png")
OUT_PDF = os.path.join(OUT_DIR, "bundesliga_infographic.pdf")

ALL_SEASONS = ["2022", "2023", "2024", "2025", "2026"]
LIVE = "2026"                                             # season in progress
HIST = [s for s in ALL_SEASONS if s != LIVE]              # completed seasons on the circle
SEASON_MATCHDAYS = 34

# one type scale, used everywhere
FS_TITLE = 30
FS_HEAD = 13      # section headings
FS_KICK = 12      # kicker line, season labels
FS_BIG = 20       # card values
FS_LABEL = 10     # card labels, legend, tables, axis labels
FS_SMALL = 8.5    # card detail, notes, footer, club names on the circle
FS_TICK = 7       # ring numbers only

BG = "#FAFAF7"
CARD = "#FFFFFF"
GRID = "#E2E8F0"
RING = "#CBD5E1"
SPOKE = "#CBD5E1"
INK = "#0F172A"
MUTED = "#475569"
COL_CHAMP = "#D97706"
COL_CL = "#0F9D8A"
COL_MID = "#94A3B8"
COL_REL = "#E11D48"
ACCENT = "#4F46E5"
HIGHLIGHT_ROW = "#EEF2FF"
ROSE_ROW = "#FFF1F3"

# Inter if installed, otherwise DejaVu Sans (matplotlib uses the first font it finds)
plt.rcParams.update({"font.family": ["DejaVu Sans"]})

# ---------------------------------------------------------------- data
if not os.path.exists(DATA_CSV):
    sys.exit(f"Data file not found: {DATA_CSV}")
df = pd.read_csv(DATA_CSV)
df.columns = df.columns.str.strip()
REQUIRED = ["team", "GP", "W", "D", "L", "gf", "ga", "gd", "Pts", "Pos", "Season"]
missing = [c for c in REQUIRED if c not in df.columns]
if missing:
    sys.exit(f"Missing columns in {DATA_CSV}: {missing}")
df["team"] = df["team"].astype(str).str.strip()
df["Season"] = df["Season"].astype(str).str.strip()
df = df[df["Season"].isin(ALL_SEASONS)]
absent = [s for s in ALL_SEASONS if s not in set(df["Season"])]
if absent:
    sys.exit(f"Seasons missing from the data: {absent}")

cur = df[df["Season"] == LIVE].sort_values("Pos").reset_index(drop=True)
MATCHDAYS = int(cur["GP"].max())

PMAX = int(np.ceil((df["Pts"].max() + 5) / 10) * 10)   # outer ring, shared by all seasons
K = 0.08                                               # radius per point, same for every season
SEASON_R = PMAX * K + 1.4
YLIM = SEASON_R + 0.8
QUARTER = math.pi / 2
HALF_SPREAD = math.radians(24)
MIN_DIST = 0.34


def sname(season):
    """'2022' -> '2022/23'."""
    y = int(season)
    return f"{y}/{(y + 1) % 100:02d}"


def ring_value(points):
    """Snap a points total to its ring: the nearest multiple of 10 (exact 5s go to the even ten)."""
    return round(points / 10) * 10


def season_table(season):
    rows = df[df["Season"] == season].sort_values("Pos")
    return rows.to_dict("records")  # index 0 = 1st place


def top_two(season):
    rows = df[df["Season"] == season].sort_values("Pos").reset_index(drop=True)
    a, b = rows.iloc[0], rows.iloc[1]
    return a, b, int(a["Pts"] - b["Pts"]), int(a["gd"] - b["gd"])


def swarm(clubs, q):
    """Place each dot in its quarter, nudging it sideways until it no longer overlaps."""
    centre = q * QUARTER + QUARTER / 2
    step = math.radians(0.6)
    placed = []
    angles = {}
    for k in sorted(range(len(clubs)), key=lambda i: -clubs[i]["Pts"]):
        r = ring_value(clubs[k]["Pts"]) * K
        chosen = None
        for n_step in range(0, 400):
            offset = ((n_step + 1) // 2) * step * (1 if n_step % 2 else -1)
            if n_step == 0:
                offset = 0.0
            if abs(offset) > HALF_SPREAD:
                break
            theta = centre + offset
            x, y = r * math.sin(theta), r * math.cos(theta)
            if all(math.hypot(x - px, y - py) >= MIN_DIST for px, py in placed):
                chosen = theta
                placed.append((x, y))
                break
        if chosen is None:
            chosen = centre
            placed.append((r * math.sin(centre), r * math.cos(centre)))
        angles[k] = chosen
    return angles


def colour_for(k, n):
    if k == 0:
        return COL_CHAMP
    if k <= 3:
        return COL_CL
    if k >= n - 3:
        return COL_REL
    return COL_MID


def card(ax, x, w, value, label, detail, accent=False):
    ax.add_patch(FancyBboxPatch((x, 0.04), w, 0.92, boxstyle="square,pad=0",
                                fc="white", ec=GRID, lw=1))
    ax.add_patch(FancyBboxPatch((x, 0.04), 0.012, 0.92, boxstyle="square,pad=0",
                                fc=ACCENT, ec="none"))
    ax.text(x + 0.03, 0.72, value, fontsize=FS_BIG, fontweight="bold",
            color=ACCENT if accent else INK, va="center")
    ax.text(x + 0.03, 0.44, label, fontsize=FS_LABEL, fontweight="bold", color=INK, va="center")
    ax.text(x + 0.03, 0.2, detail, fontsize=FS_SMALL, color=MUTED, va="center")


def style_table(tbl, ncols, top_rows=0, bottom_rows=0, bold_cols=()):
    """Shared table style: dark header, highlighted top rows, rose bottom rows."""
    cells = tbl.get_celld()
    n_rows = max(r for r, _ in cells) # last row index = number of data rows
    for (row, col), cell in cells.items():
        cell.set_edgecolor(GRID)
        cell.set_linewidth(0.6)
        txt = cell.get_text()
        if row == 0:
            cell.set_facecolor(INK)
            txt.set_color("white")
            txt.set_fontweight("bold")
            continue
        k = row - 1
        if k < top_rows:
            cell.set_facecolor(HIGHLIGHT_ROW)
            txt.set_fontweight("bold")
        elif bottom_rows and k >= n_rows - bottom_rows:
            cell.set_facecolor(ROSE_ROW)
            txt.set_color(COL_REL)
        else:
            cell.set_facecolor(CARD if row % 2 else "#F8FAFC")
        if col in bold_cols:
            txt.set_fontweight("bold")


# ---------------------------------------------------------------- figure
fig = plt.figure(figsize=(14, 18), facecolor=BG)
gs = GridSpec(6, 2, figure=fig,
              height_ratios=[1.6, 0.5, 1.5, 7.4, 4.0, 2.2],
              width_ratios=[1.6, 1.0],
              hspace=0.32, wspace=0.08,
              left=0.06, right=0.94, top=0.975, bottom=0.035)

# C1 — title
ax_t = fig.add_subplot(gs[0, :])
ax_t.set_xlim(0, 1)
ax_t.set_ylim(0, 1)
ax_t.axis("off")
ax_t.text(0, 0.90, f"BUNDESLIGA {sname(LIVE)}  ·  MATCHDAY {MATCHDAYS} (TO DATE)",
          fontsize=FS_KICK, color=ACCENT, fontweight="bold", va="center")
ax_t.text(0, 0.62, "Bundesliga Over the Years", fontsize=FS_TITLE,
          fontweight="bold", color=INK, va="center")
ax_t.text(0, 0.32, "Will it be a 4 horse race this year?", fontsize=FS_HEAD + 3,
          fontweight="bold", color=ACCENT, va="center")
ax_t.text(0, 0.06, f"Let's re-visit the stats over the last four years and the {sname(LIVE)} season",
          fontsize=FS_LABEL + 1, color=MUTED, va="center")

# logo: your own file (bundesliga_logo.png next to the script) if present, else a text badge
LOGO_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "bundesliga_logo.png")
if os.path.exists(LOGO_PATH):
    ax_logo = fig.add_axes([0.80, 0.885, 0.14, 0.085])
    ax_logo.imshow(plt.imread(LOGO_PATH))
    ax_logo.axis("off")
else:
    ax_t.text(1.0, 0.62, "BUNDESLIGA", ha="right", va="center", fontsize=FS_HEAD,
              fontweight="bold", color="white",
              bbox=dict(boxstyle="round,pad=0.6", fc=INK, ec="none"))

# Season strip
ax_se = fig.add_subplot(gs[1, :])
ax_se.set_xlim(0, 1)
ax_se.set_ylim(0, 1)
ax_se.axis("off")
played = min(MATCHDAYS, SEASON_MATCHDAYS) / SEASON_MATCHDAYS
ax_se.text(0, 0.5, f"SEASON {sname(LIVE)}", fontsize=FS_LABEL + 2, fontweight="bold",
           color=INK, va="center")
ax_se.text(0.2, 0.5, f"Matchday {MATCHDAYS} of {SEASON_MATCHDAYS}", fontsize=FS_LABEL + 1,
           color=MUTED, va="center")
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36, 0.28, fc=GRID, ec="none"))
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36 * played, 0.28, fc=ACCENT, ec="none"))
ax_se.text(0.88, 0.5, f"{played:.0%} played", fontsize=FS_LABEL + 1, color=MUTED, va="center")

# C2 — four insight cards under the season strip
gap_1_4 = int(cur.loc[0, "Pts"] - cur.loc[3, "Pts"])   # 1st vs 4th, from the live table
ax_i = fig.add_subplot(gs[2, :])
ax_i.set_xlim(0, 4)
ax_i.set_ylim(0, 1)
ax_i.axis("off")
w = 0.94
card(ax_i, 0.03, w, "122", "Bayern's goals, 2025/26",
     "Most in Bundesliga history (club record)")
card(ax_i, 1.03, w, "0 pts", "Bayern vs Dortmund, 2022/23",
     "Level on 71 pts; GD +54 vs +39")
card(ax_i, 2.03, w, "0", "Leverkusen losses, 2023/24",
     "Alonso's unbeaten title season")
card(ax_i, 3.03, w, f"{gap_1_4} pts", "1st vs 4th, today",
     f"After {MATCHDAYS} matchdays: a four-horse race?", accent=True)

# C3 — circular dot plot, completed seasons
ax = fig.add_subplot(gs[3, 0], projection="polar")
ax.set_facecolor(CARD)
ax.set_theta_zero_location("N")
ax.set_theta_direction(-1)
ax.set_ylim(0, YLIM)
ax.set_xticks([])
ax.set_yticks([])
ax.grid(False)
ax.spines["polar"].set_color(SPOKE)
# keep the circle round: shrink its cell to a square, centred in the grid cell
_p = ax.get_position()
_side = min(_p.width * fig.get_figwidth(), _p.height * fig.get_figheight())
_w, _h = _side / fig.get_figwidth(), _side / fig.get_figheight()
ax.set_position([_p.x0 + (_p.width - _w) / 2, _p.y0 + (_p.height - _h) / 2, _w, _h])
ax.set_title(f"C3 · Points by club, {sname(HIST[0])} to {sname(HIST[-1])}", loc="left",
             fontsize=FS_HEAD, fontweight="bold", color=INK, pad=30)

rings = list(range(10, PMAX + 1, 10))
for t in rings:
    circle = np.linspace(0, 2 * np.pi, 240)
    ax.plot(circle, np.full(240, t * K), color=RING, lw=0.9, zorder=0.5)
for t in rings:
    for spoke in (0, math.pi / 2, math.pi, 3 * math.pi / 2):
        ax.text(spoke, t * K, str(t), ha="center", va="center", fontsize=FS_TICK, color=MUTED,
                zorder=7, bbox=dict(boxstyle="round,pad=0.08", fc=CARD, ec="none"))

for q, season in enumerate(HIST):
    clubs = season_table(season)
    n = len(clubs)
    angles = swarm(clubs, q)

    if q % 2 == 0:
        ax.bar(q * QUARTER + QUARTER / 2, PMAX * K + 0.5, width=QUARTER, bottom=0,
               color="#F1F5F9", linewidth=0, zorder=0)
    ax.plot([q * QUARTER, q * QUARTER], [0, PMAX * K + 0.5], color=SPOKE, lw=1.0,
            ls=(0, (3, 3)), zorder=1)

    mean_pts = np.mean([c["Pts"] for c in clubs])
    arc = np.linspace(q * QUARTER, (q + 1) * QUARTER, 80)
    ax.plot(arc, np.full(80, ring_value(mean_pts) * K), color=ACCENT, lw=1.6,
            ls=(0, (4, 2)), zorder=3)

    for k, c in enumerate(clubs):
        theta = angles[k]
        r = ring_value(c["Pts"]) * K
        colour = colour_for(k, n)
        ax.scatter(theta, r, s=340, c=colour, alpha=0.18, linewidths=0, zorder=4)
        ax.scatter(theta, r, s=72, c=colour, edgecolors=CARD, linewidths=0.8, zorder=5)

    # top two: ring both dots, join them, and label the points gap on the join
    a, b, pts_gap, _ = top_two(season)
    th0, r0 = angles[0], ring_value(clubs[0]["Pts"]) * K
    th1, r1 = angles[1], ring_value(clubs[1]["Pts"]) * K
    x0, y0 = r0 * math.sin(th0), r0 * math.cos(th0)
    x1, y1 = r1 * math.sin(th1), r1 * math.cos(th1)
    for th, r in ((th0, r0), (th1, r1)):
        ax.scatter(th, r, s=260, facecolors="none", edgecolors=INK, linewidths=1.4, zorder=6)
    # shield on the champion (the season's leader)
    ax.scatter(th0, r0, marker=SHIELD, s=190, c=COL_CHAMP, edgecolors=INK, linewidths=0.8, zorder=7)
    xs, ys = np.linspace(x0, x1, 60), np.linspace(y0, y1, 60)
    ax.plot(np.arctan2(xs, ys), np.hypot(xs, ys), color=INK, lw=1.2, zorder=5.5)
    mx, my = (x0 + x1) / 2, (y0 + y1) / 2
    lab_r = math.hypot(mx, my) + 0.7  # sit just outside the pair, clear of the dots
    unit = "pt" if pts_gap == 1 else "pts"
    ax.text(math.atan2(mx, my), lab_r, f"+{pts_gap} {unit}", ha="center", va="center",
            fontsize=FS_SMALL, fontweight="bold", color=INK, zorder=8,
            bbox=dict(boxstyle="round,pad=0.2", fc=CARD, ec=INK, lw=0.8))

    # leader name sits just outside the outer ring, so it never covers a dot
    ax.text(angles[0], PMAX * K + 0.3, clubs[0]["team"],
            ha="center", va="center", fontsize=FS_SMALL, fontweight="bold", color=COL_CHAMP, zorder=6)

    ax.text(q * QUARTER + QUARTER / 2, SEASON_R, sname(season), ha="center", va="center",
            fontsize=FS_KICK, fontweight="bold", color=INK, zorder=6)

# C4 — current table (Pos, Club, Pts), top two highlighted
ax_tb = fig.add_subplot(gs[3, 1])
ax_tb.axis("off")
ax_tb.set_title(f"C4 · Bundesliga {sname(LIVE)} table", loc="left", fontsize=FS_HEAD,
                fontweight="bold", color=INK, pad=12)
cols = ["Pos", "Club", "Pts"]
cell_text = [[int(r.Pos), r.team, int(r.Pts)] for r in cur.itertuples()]
tbl = ax_tb.table(cellText=cell_text, colLabels=cols, cellLoc="center",
                  colWidths=[0.14, 0.66, 0.20], bbox=[0, 0, 1, 1])
tbl.auto_set_font_size(False)
tbl.set_fontsize(FS_LABEL + 1)
style_table(tbl, 3, top_rows=2, bottom_rows=3, bold_cols=(1, 2))

# C5 — goal difference of 1st and 2nd, every season
ax_gd = fig.add_subplot(gs[4, 0])
ax_gd.set_title("C5 · Goal difference: 1st vs 2nd", loc="left", fontsize=FS_HEAD,
                fontweight="bold", color=INK, pad=12)
gd_rows = [top_two(s) for s in ALL_SEASONS]
xs_gd = np.arange(len(ALL_SEASONS))
g1 = np.array([r[0]["gd"] for r in gd_rows], dtype=float)
g2 = np.array([r[1]["gd"] for r in gd_rows], dtype=float)
for i in xs_gd:
    ax_gd.plot([i, i], [g2[i], g1[i]], color=INK, lw=1.4, zorder=2)
ax_gd.scatter(xs_gd, g1, s=90, color=COL_CHAMP, zorder=3, label="1st place")
ax_gd.scatter(xs_gd, g2, s=90, color=COL_CL, zorder=3, label="2nd place")
ax_gd.axhline(10, color=ACCENT, lw=1.0, ls="--", zorder=1)
ax_gd.text(len(ALL_SEASONS) - 0.55, 10.8, "+10", color=ACCENT, fontsize=FS_SMALL, ha="right")
ax_gd.axhline(0, color=SPOKE, lw=0.9, zorder=1)
for i in xs_gd:
    ax_gd.text(i + 0.1, g1[i], f"{int(g1[i]):+d}", va="center", fontsize=FS_SMALL, color=INK)
    ax_gd.text(i + 0.1, g2[i], f"{int(g2[i]):+d}", va="center", fontsize=FS_SMALL, color=MUTED)
ax_gd.set_xticks(xs_gd)
ax_gd.set_xticklabels([sname(s) + ("\nto date" if s == LIVE else "") for s in ALL_SEASONS],
                      fontsize=FS_LABEL)
ax_gd.set_ylabel("Goal difference", fontsize=FS_LABEL, color=MUTED)
ax_gd.tick_params(axis="y", labelsize=FS_SMALL, colors=MUTED)
ax_gd.set_xlim(-0.5, len(ALL_SEASONS) - 0.4)
ax_gd.set_ylim(min(g2.min(), 0) - 8, max(g1.max(), 10) + 22)  # headroom for the legend
for side in ("top", "right", "left"):
    ax_gd.spines[side].set_visible(False)
ax_gd.grid(axis="y", color=GRID, lw=0.8, zorder=0)
ax_gd.tick_params(axis="y", length=0)
ax_gd.legend(loc="upper left", frameon=False, fontsize=FS_SMALL, ncol=2)

# C6 — gap between 1st and 2nd, per season
ax_gt = fig.add_subplot(gs[4, 1])
ax_gt.axis("off")
ax_gt.set_title("C6 · Gap between 1st and 2nd", loc="left", fontsize=FS_HEAD,
                fontweight="bold", color=INK, pad=12)
gap_cells = []
for s, (a, b, pg, gg) in zip(ALL_SEASONS, gd_rows):
    label = sname(s) + (" · to date" if s == LIVE else "")
    gap_cells.append([label, f"{pg}", f"{gg:+d}"])
gt = ax_gt.table(cellText=gap_cells, colLabels=["Season", "Pts gap", "GD gap"],
                 cellLoc="center", colWidths=[0.46, 0.27, 0.27], bbox=[0, 0.15, 1, 0.85])
gt.auto_set_font_size(False)
gt.set_fontsize(FS_LABEL)
style_table(gt, 3, bold_cols=(1, 2))
ax_gt.text(0, 0.02, "Pts gap = 1st minus 2nd points. GD gap = 1st minus 2nd goal difference.",
           fontsize=FS_SMALL, color=MUTED, va="bottom", transform=ax_gt.transAxes)

# Key (full width)
ax_k = fig.add_subplot(gs[5, :])
ax_k.axis("off")
key_handles = [
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_CHAMP, markeredgecolor="none",
           markersize=9, label="Leader"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_CL, markeredgecolor="none",
           markersize=9, label="Champions League places (2nd–4th)"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_MID, markeredgecolor="none",
           markersize=9, label="Mid-table"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_REL, markeredgecolor="none",
           markersize=9, label="Bottom three (16th–18th)"),
    Line2D([], [], color=ACCENT, lw=1.6, ls="--", label="Season average"),
    Line2D([], [], color=INK, lw=1.2, label="Leader–runner-up gap (pts)"),
    Line2D([], [], marker=SHIELD, ls="", markerfacecolor=COL_CHAMP, markeredgecolor=INK,
           markersize=11, label="Champion (season leader)"),
]
leg = ax_k.legend(handles=key_handles, loc="upper left", ncol=3, frameon=False,
                  fontsize=FS_LABEL, title="How to read it",
                  title_fontproperties={"weight": "bold", "size": FS_HEAD})
for text in leg.get_texts():
    text.set_color(INK)
ax_k.text(0.0, 0.0, "Distance from the centre = points. Every season uses the same scale. "
          "Dots with similar totals are spread sideways.", fontsize=FS_SMALL, color=MUTED,
          va="bottom", transform=ax_k.transAxes)

fig.text(0.06, 0.012, f"Source: {os.path.basename(DATA_CSV)}, seasons {sname(ALL_SEASONS[0])} to "
         f"{sname(LIVE)}. Dots sit on the nearest 10-point ring; same scale in every quarter.",
         fontsize=FS_SMALL, style="italic", color=MUTED)

fig.savefig(OUT_PNG, dpi=300, facecolor=BG)  # same drawing as the PDF, at print resolution
# fig.savefig(OUT_PDF, facecolor=BG)
# print("saved", OUT_PNG, OUT_PDF)
plt.show()  # opens a window when a GUI backend is active
