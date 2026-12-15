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
import textwrap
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

ALL_SEASONS = ["2022", "2023", "2024", "2025", "2026"]
LIVE = "2026"                                             # season in progress
HIST = [s for s in ALL_SEASONS if s != LIVE]              # completed seasons on the circle
SEASON_MATCHDAYS = 34

# one type scale, used everywhere
FS_TITLE = 28
FS_HEAD = 13      # section headings
FS_KICK = 11      # kicker line, season labels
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
COL_EUR = "#0EA5E9"     # European qualification (5th–6th)
COL_PO = "#FCA5A5"      # relegation play-off (16th), light red
ACCENT = "#4F46E5"
HIGHLIGHT_ROW = "#EEF2FF"
ROSE_ROW = "#FFF1F3"

# Inter if installed, otherwise DejaVu Sans (matplotlib uses the first font it finds)
plt.rcParams.update({"font.family": ["Inter", "DejaVu Sans"]})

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
# proper club spellings for the publication (the CSV uses transliterated names)
NAME_MAP = {"Bayern Munchen": "Bayern München", "Bor. Moenchengladbach": "Bor. Mönchengladbach",
            "1. FC Koeln": "1. FC Köln", "SC Paderborn 07": "SC Paderborn 07"}
df["team"] = df["team"].replace(NAME_MAP)
df["Season"] = df["Season"].astype(str).str.strip()
df = df[df["Season"].isin(ALL_SEASONS)]
absent = [s for s in ALL_SEASONS if s not in set(df["Season"])]
if absent:
    sys.exit(f"Seasons missing from the data: {absent}")

cur = df[df["Season"] == LIVE].sort_values("Pos").reset_index(drop=True)
MATCHDAYS = int(cur["GP"].max())

PMAX = int(np.ceil((df["Pts"].max() + 5) / 10) * 10)   # outer ring, shared by all seasons
K = 0.08                                               # radius per point, same for every season
SEASON_R = PMAX * K + 3.8  # season labels (two lines) sit clear of the leader name and gap label
YLIM = SEASON_R + 0.6
QUARTER = math.pi / 2
HALF_SPREAD = math.radians(24)
MIN_DIST = 0.34


def sname(season):
    """'2022' -> '2022/23'."""
    y = int(season)
    return f"{y}/{(y + 1) % 100:02d}"


def ring_value(points):
    """Exact points total, no snapping: 72 sits between the 70 and 80 rings, at 72."""
    return points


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
        return COL_CHAMP            # 1st
    if k <= 5:
        return COL_CL               # 2nd–6th, European places
    if k == n - 3:
        return COL_PO               # 16th, play-off
    if k >= n - 2:
        return COL_REL              # 17th–18th, automatic relegation
    return COL_MID                  # 7th–15th


def card(ax, x, w, value, label, detail, accent=False):
    ax.add_patch(FancyBboxPatch((x, 0.04), w, 0.92, boxstyle="square,pad=0",
                                fc="white", ec=GRID, lw=1))
    ax.add_patch(FancyBboxPatch((x, 0.04), 0.012, 0.92, boxstyle="square,pad=0",
                                fc="#EF5350", ec="none"))
    ax.text(x + 0.03, 0.72, value, fontsize=FS_BIG, fontweight="bold",
            color="#EF5350", va="center")
    ax.text(x + 0.03, 0.44, label, fontsize=FS_LABEL, fontweight="bold", color=INK, va="center")
    ax.text(x + 0.03, 0.2, detail, fontsize=FS_SMALL, color=MUTED, va="center",fontweight="bold")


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
        elif bottom_rows and k >= n_rows - bottom_rows:
            cell.set_facecolor(ROSE_ROW)
            txt.set_color(COL_REL)
        else:
            cell.set_facecolor(CARD if row % 2 else "#F8FAFC")
        if col in bold_cols:
            txt.set_fontweight("bold")


# ---------------------------------------------------------------- figure
fig = plt.figure(figsize=(13, 12.6), facecolor=BG)
# rows: 0 title, 1 KPI cards, 2 legend (above C3), 3 chart + table, 4 reading note (left) + captions (right)
gs = GridSpec(5, 2, figure=fig,
              height_ratios=[1.2, 1.2, 1.0, 6.4, 0.95],
              width_ratios=[2.0, 1.0],
              hspace=0.20, wspace=0.07,
              left=0.085, right=0.945, top=0.975, bottom=0.04)



def sign_col(v):
    return GREEN if v >= 0 else "#EF5350"

# title block: title, then the three supporting lines
ax_t = fig.add_subplot(gs[0, :])
ax_t.set_xlim(0, 1)
ax_t.set_ylim(0, 1)
ax_t.axis("off")

# Header
ax_t.text(0, 0.84,
          f"Bundesliga over the years ({sname(ALL_SEASONS[0])} – Ongoing Season)",
          fontsize=20,
          fontfamily="Verdana",
          fontweight="bold",
          color="#111111",
          va="center")

# Storytelling lines
ax_t.text(0, 0.54,
          "Four seasons. Bayern's reign. Leverkusen's revolution.",   fontfamily="Verdana",
          fontsize=FS_HEAD, color="black", va="center")

ax_t.text(0, 0.34,
          "Three seasons of double-digit leads. Only 2022/23 kept the title race close.",
          fontsize=FS_HEAD, color="black", va="center",   fontfamily="Verdana")

ax_t.text(0, 0.14,
          "Could 2026/27 bring four genuine contenders for the crown?",
          fontsize=FS_HEAD, color="black", va="center",   fontfamily="Verdana")

# Bundesliga badge
ax_t.text(1.0, 0.84, "BUNDESLIGA",
          ha="right", va="center",
          fontsize=FS_HEAD, fontweight="bold", color="white",
          bbox=dict(boxstyle="round,pad=0.6", fc=INK, ec="none"))


# KPI cards
gap_1_4 = int(cur.loc[0, "Pts"] - cur.loc[3, "Pts"])   # 1st vs 4th, from the live table
ax_i = fig.add_subplot(gs[1, :])
ax_i.set_xlim(-0.03, 4)
ax_i.set_ylim(0, 1)
ax_i.axis("off")
w = 0.97
card(ax_i, 0.0, w, "122", "Bayern's goals, 2025/26",
     "Most in Bundesliga history (club record)")
card(ax_i, 1.0, w, "0 Points", "Bayern vs Dortmund, 2022/23",
     "Level on 71 pts; GD +54 vs +39")
card(ax_i, 2.0, w, "0 Losses", "Leverkusen losses, 2023/24",
     "Alonso's unbeaten title season")
card(ax_i, 3.0, w, f"{gap_1_4} Points", "1st vs 4th,Currrent season",
     f"After {MATCHDAYS} matchdays: a four-horse race?", accent=True)

# legend, above the C3 plot
ax_k = fig.add_subplot(gs[2, 0])
ax_k.axis("off")
key_handles = [
    Line2D([], [], marker=SHIELD, ls="", markerfacecolor=COL_CHAMP, markeredgecolor=INK,
           markersize=11, label="1: Champions"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_CL, markeredgecolor="none",
           markersize=9, label="2–6: European places"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_MID, markeredgecolor="none",
           markersize=9, label="7–15: Mid-table"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_PO, markeredgecolor="none",
           markersize=9, label="16: Relegation play-off"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_REL, markeredgecolor="none",
           markersize=9, label="17–18: Automatic relegation"),
]
leg = ax_k.legend(handles=key_handles, loc="lower left", ncol=2, frameon=False,
                  fontsize=FS_LABEL + 1, title="",
                  title_fontproperties={"weight": "bold", "size": FS_LABEL + 1},
                  bbox_to_anchor=(0.0, 0.0), handletextpad=0.4, columnspacing=1.6)
for text in leg.get_texts():
    text.set_color(INK)

# C3 — horizontal beeswarm: one row per completed season, x-axis = points
ax = fig.add_subplot(gs[3, 0])
ax.set_facecolor(CARD)
ax.set_title(f"Points by Seasons, {sname(HIST[0])} to {sname(HIST[-1])}", loc="left",
             fontsize=FS_HEAD, fontweight="bold", color=INK, pad=12)

n_rows = len(HIST)
XMIN, XMAX = -2, PMAX + 44          # right-hand room for each row's champion and gap text
ax.set_xlim(XMIN, XMAX)
ax.set_ylim(-0.6, n_rows - 0.4)
ax.invert_yaxis()                    # first season at the top

# sizes in inches, so the swarm spacing matches the drawn dots
AX_W_IN, AX_H_IN = 6.2, 5.6
IN_PER_PT = AX_W_IN * (PMAX / (XMAX - XMIN)) / PMAX
IN_PER_ROW = AX_H_IN / n_rows
DOT_IN = 0.13


def hswarm(clubs, yc):
    """Spread dots up/down within a row so no two dots overlap."""
    placed, pos = [], {}
    for k in sorted(range(len(clubs)), key=lambda i: -clubs[i]["Pts"]):
        x = clubs[k]["Pts"]
        chosen = yc
        for step in range(0, 80):
            dy = (((step + 1) // 2) * 0.06) * (1 if step % 2 else -1) if step else 0.0
            if abs(dy) > 0.42:
                break
            if all(math.hypot((x - px) * IN_PER_PT, (yc + dy - py) * IN_PER_ROW) >= DOT_IN
                   for px, py in placed):
                chosen = yc + dy
                break
        placed.append((x, chosen))
        pos[k] = (x, chosen)
    return pos


# grid every 10 points, and light bands behind alternate rows
for t in range(0, PMAX + 1, 10):
    ax.axvline(t, color=GRID, lw=0.8, zorder=0.5)
for i in range(n_rows):
    if i % 2 == 0:
        ax.axhspan(i - 0.5, i + 0.5, color="#F8FAFC", zorder=0)

yticks, ylabels = [], []
for i, season in enumerate(HIST):
    clubs = season_table(season)
    n = len(clubs)
    yc = i
    pos = hswarm(clubs, yc)
    mean_pts = np.mean([c["Pts"] for c in clubs])
    yticks.append(yc)
    ylabels.append(sname(season))

    for k, c in enumerate(clubs):
        x, y = pos[k]
        colour = colour_for(k, n)
        ax.scatter(x, y, s=110, c=colour, alpha=0.18, linewidths=0, zorder=4)
        ax.scatter(x, y, s=42, c=colour, edgecolors=INK, linewidths=0.5, zorder=5)

    # champion: shield on the leader's dot
    a, b, pts_gap, gd_gap = top_two(season)
    lx, ly = pos[0]
    ax.scatter(lx, ly, marker=SHIELD, s=190, c=COL_CHAMP, edgecolors=INK, linewidths=0.8, zorder=7)

    # right-hand labels: average above the club name, then the gaps in green (+) or red (-)
    tx = PMAX + 3
    ax.text(tx, yc - 0.27, f"Average Points {mean_pts:.0f} pts", ha="left", va="center",
            fontsize=FS_LABEL - 0.5, color=MUTED,fontweight="bold")
    ax.text(tx, yc, clubs[0]["team"], ha="left", va="center",
            fontsize=FS_LABEL + 1, fontweight="normal", color=INK)
    ax.text(tx, yc + 0.27, f"Title Gap +{pts_gap} pts", ha="left", va="center",
            fontsize=FS_LABEL, fontweight="bold", color=sign_col(pts_gap))
    ax.text(tx + 24, yc + 0.27, f"GD {gd_gap:+d}", ha="left", va="center",
            fontsize=FS_LABEL, fontweight="bold", color=sign_col(gd_gap))

ax.set_yticks(yticks)
ax.set_yticklabels(ylabels, fontsize=FS_LABEL + 2, fontweight="bold", color=INK)
ax.set_xticks(range(0, PMAX + 1, 10))
ax.set_xticklabels([str(t) for t in range(0, PMAX + 1, 10)], fontsize=FS_LABEL, color=MUTED)
ax.set_xlabel("Points", fontsize=FS_LABEL + 2, color=MUTED)
ax.tick_params(axis="y", length=0)
for side in ("top", "right", "left"):
    ax.spines[side].set_visible(False)

# 2026/27 table (Pos, Club, Pts), top two highlighted
ax_tb = fig.add_subplot(gs[3, 1])
ax_tb.axis("off")
ax_tb.set_title(f"{sname(LIVE)} table:Ongoing Season", loc="left", fontsize=FS_HEAD,
                fontweight="bold", color="black", pad=12)
cols = ["Pos", "Club", "Pts"]
cell_text = [[int(r.Pos), r.team, int(r.Pts)] for r in cur.itertuples()]
tbl = ax_tb.table(cellText=cell_text, colLabels=cols, cellLoc="center",
                  colWidths=[0.14, 0.66, 0.20], bbox=[0, 0, 1, 1])
tbl.auto_set_font_size(False)
tbl.set_fontsize(FS_LABEL + 1)
style_table(tbl, 3, top_rows=2, bottom_rows=0, bold_cols=(2,))

# caption block, directly under the plot: reading note, then source and credit (all black)
ax_n = fig.add_subplot(gs[4, 0])
ax_n.axis("off")
ax_n.text(
    1.57, 1.16,
    "DATA: engsoccerdata  •  VIZ: HARI KRISHNA",
    fontsize=10,
    color="#222222",
    va="top",
    ha="right",
    fontfamily="DejaVu Sans",
    fontweight="bold"
)

fig.savefig(OUT_PNG, dpi=400, facecolor=BG)  # same drawing as the PDF, at print resolution
plt.show()  # opens a window when a GUI backend is active

