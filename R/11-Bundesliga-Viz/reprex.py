"""Bundesliga 2026 publication infographic: circular dot plot of points (2023-2026)
and the current 2026 table, built from the standings CSV.

Usage:
    python reprex.py OUT_DIR "" standings.csv

Standings CSV columns: team, GP, W, D, L, gf, ga, gd, Pts, Pos, Season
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

SEASONS = ["2022", "2023", "2024", "2025","2026"]   # clockwise from the top-right quarter
LIVE = "2026"                                 # the season in progress: table and cards use this
SEASON_MATCHDAYS = 34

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

plt.rcParams.update({"font.family": "DejaVu Sans"})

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
df = df[df["Season"].isin(SEASONS)]
absent = [s for s in SEASONS if s not in set(df["Season"])]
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
AX_BOX = [0.07, 0.10, 0.44, 0.78]


def ring_value(points):
    """Snap a points total to its ring: the nearest multiple of 10 (exact 5s go to the even ten)."""
    return round(points / 10) * 10


def season_table(season):
    rows = df[df["Season"] == season].sort_values("Pos")
    return rows.to_dict("records")  # index 0 = 1st place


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
    ax.text(x + 0.03, 0.72, value, fontsize=20, fontweight="bold",
            color=ACCENT if accent else INK, va="center")
    ax.text(x + 0.03, 0.44, label, fontsize=10, fontweight="bold", color=INK, va="center")
    ax.text(x + 0.03, 0.2, detail, fontsize=8.5, color=MUTED, va="center")


# ---------------------------------------------------------------- figure
fig = plt.figure(figsize=(14, 18), facecolor=BG)
gs = GridSpec(6, 2, figure=fig,
              height_ratios=[1.3, 0.5, 1.5, 7.4, 1.6, 1.5],
              width_ratios=[1.6, 1.0],
              hspace=0.3, wspace=0.08,
              left=0.06, right=0.94, top=0.975, bottom=0.04)

# C1 — title
ax_t = fig.add_subplot(gs[0, :])
ax_t.set_xlim(0, 1)
ax_t.set_ylim(0, 1)
ax_t.axis("off")
ax_t.text(0, 0.80, f"BUNDESLIGA 2026/27  ·  MATCHDAY {MATCHDAYS} (TO DATE)", fontsize=12,
          color=ACCENT, fontweight="bold")
ax_t.text(0, 0.40, f"Points & the Table, {LIVE}/27 to Date", fontsize=30,
          fontweight="bold", color=INK, va="center")
ax_t.text(0, 0.06, f"Points by club, {SEASONS[0]}–{SEASONS[-1]}, and the {LIVE} table after {MATCHDAYS} matchdays",
          fontsize=13, color=MUTED, va="center")

# Season strip
ax_se = fig.add_subplot(gs[1, :])
ax_se.set_xlim(0, 1)
ax_se.set_ylim(0, 1)
ax_se.axis("off")
ax_se.text(0, 0.5, f"SEASON {LIVE}/27", fontsize=12, fontweight="bold", color=INK, va="center")
ax_se.text(0.2, 0.5, f"Matchday {MATCHDAYS} of {SEASON_MATCHDAYS}", fontsize=11,
           color=MUTED, va="center")
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36, 0.28, fc=GRID, ec="none"))
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36 * min(MATCHDAYS, SEASON_MATCHDAYS) / SEASON_MATCHDAYS,
                          0.28, fc=ACCENT, ec="none"))
ax_se.text(0.88, 0.5, f"{min(MATCHDAYS, SEASON_MATCHDAYS) / SEASON_MATCHDAYS:.0%} played",
           fontsize=11, color=MUTED, va="center")

# C2 — insight cards from the 2026 standings
top = cur.iloc[0]
most = cur.sort_values(["gf", "gd"], ascending=False).iloc[0]
best_def = cur.sort_values(["ga", "gd"], ascending=[True, False]).iloc[0]
best_gd = cur.sort_values("gd", ascending=False).iloc[0]
ax_i = fig.add_subplot(gs[2, :])
ax_i.set_xlim(0, 4)
ax_i.set_ylim(0, 1)
ax_i.axis("off")
w = 0.94
card(ax_i, 0.03, w, f"{int(top.Pts)}", "Points — league leader",
     f"{top.team}: {int(top.W)}W {int(top.D)}D {int(top.L)}L", accent=True)
card(ax_i, 1.03, w, f"{int(most.gf)}", "Most goals scored",
     f"{most.team}: {most.gf / most.GP:.2f} per match")
card(ax_i, 2.03, w, f"{int(best_def.ga)}", "Fewest goals conceded",
     f"{best_def.team}: {best_def.ga / best_def.GP:.2f} per match")
card(ax_i, 3.03, w, f"{int(best_gd.gd):+d}", "Best goal difference",
     f"{best_gd.team}: {int(best_gd.gf)} scored, {int(best_gd.ga)} conceded")

# C3 — circular dot plot, four seasons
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
ax.set_title(f"C3 · Points by club, {SEASONS[0]}–{SEASONS[-1]}", loc="left", fontsize=13, fontweight="bold",
             color=INK, pad=30)

rings = list(range(10, PMAX + 1, 10))
for t in rings:
    circle = np.linspace(0, 2 * np.pi, 240)
    ax.plot(circle, np.full(240, t * K), color=RING, lw=0.9, zorder=0.5)
for t in rings:
    for spoke in (0, math.pi / 2, math.pi, 3 * math.pi / 2):
        ax.text(spoke, t * K, str(t), ha="center", va="center", fontsize=6.5, color=MUTED,
                zorder=7, bbox=dict(boxstyle="round,pad=0.08", fc=CARD, ec="none"))

for q, season in enumerate(SEASONS[0:4]):
  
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

    # leader name sits just outside the outer ring, so it never covers a dot
    ax.text(angles[0], PMAX * K + 0.3, clubs[0]["team"],
            ha="center", va="center", fontsize=8, fontweight="bold", color=COL_CHAMP, zorder=6)

    label = season + (" · to date" if season == LIVE else "")
    ax.text(q * QUARTER + QUARTER / 2, SEASON_R, label, ha="center", va="center",
            fontsize=12, fontweight="bold", color=INK, zorder=6)

# Club key (right of the circle): colours and what the average line means
ax_k = fig.add_subplot(gs[4, :])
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
]
leg = ax_k.legend(handles=key_handles, loc="upper left", ncol=5, frameon=False, fontsize=10,
                  title="How to read it", title_fontproperties={"weight": "bold", "size": 12})
for text in leg.get_texts():
    text.set_color(INK)
ax_k.text(0.0, 0.0, "Distance from the centre = points. Every season uses the same scale. "
          "Dots with similar totals are spread sideways.", fontsize=9.5, color=MUTED,
          va="bottom", transform=ax_k.transAxes)

# C4 — 2026 table
ax_tb = fig.add_subplot(gs[3, 1])
ax_tb.axis("off")
ax_tb.set_title("C4 · Bundesliga 2026 table", loc="left", fontsize=13, fontweight="bold",
                color=INK, pad=12)
cols = ["Pos", "Club", "Pts"]
cell_text = [[int(r.Pos), r.team, int(r.Pts)] for r in cur.itertuples()]
tbl = ax_tb.table(cellText=cell_text, colLabels=cols, cellLoc="center",
                  colWidths=[0.14, 0.66, 0.20],
                  bbox=[0, 0, 1, 1])
tbl.auto_set_font_size(False)
tbl.set_fontsize(11)
for (row, col), cell in tbl.get_celld().items():
    cell.set_edgecolor(GRID)
    cell.set_linewidth(0.6)
    txt = cell.get_text()
    if row == 0:
        cell.set_facecolor(INK)
        txt.set_color("white")
        txt.set_fontweight("bold")
        continue
    k = row - 1
    if k < 3:
        cell.set_facecolor(HIGHLIGHT_ROW)
        txt.set_fontweight("bold")
    elif k >= len(cur) - 3:
        cell.set_facecolor("#FFF1F3")
        txt.set_color(COL_REL)
    else:
        cell.set_facecolor(CARD if row % 2 else "#F8FAFC")
    if col in (1, 2):
        txt.set_fontweight("bold")

# C5 — summary strip for the 2026 season to date
ax_k2 = fig.add_subplot(gs[5, :])
ax_k2.set_xlim(0, 4)
ax_k2.set_ylim(0, 1)
ax_k2.axis("off")
matches = int(cur["GP"].sum() // 2)
goals = int(cur["gf"].sum())
draws = int(cur["D"].sum() // 2)
stats = [
    (f"{matches}", "Matches played", f"{MATCHDAYS} matchdays × {len(cur) // 2} fixtures"),
    (f"{goals}", "Total goals", "all clubs combined"),
    (f"{goals / matches:.2f}", "Goals per match", "season to date"),
    (f"{draws / matches * 100:.0f}%", "Draws", f"{draws} of {matches} matches"),
]
for i, (v, lab, det) in enumerate(stats):
    card(ax_k2, i + 0.03, 0.94, v, lab, det)

fig.text(0.06, 0.012, f"Source: {os.path.basename(DATA_CSV)}, seasons {SEASONS[0]}–{SEASONS[-1]}. "
         "Dots sit on the nearest 10-point ring; same scale in every quarter.",
         fontsize=8.5, style="italic", color=MUTED)

fig.savefig(OUT_PNG, dpi=300, facecolor=BG)  # same drawing as the PDF, at print resolution
fig.savefig(OUT_PDF, facecolor=BG)
print("saved", OUT_PNG, OUT_PDF)
plt.show()  # opens a window when a GUI backend is active
