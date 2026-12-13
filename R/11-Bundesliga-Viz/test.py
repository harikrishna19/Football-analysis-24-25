"""Bundesliga: circular beeswarm of club points, one quarter per season.

Each dot is a club's points total; its distance from the centre is the points,
on one scale shared by every season. Within a quarter, dots with similar totals
spread sideways so none overlap. Delete the `matplotlib.use("Agg")` line to open
the figure in a window.

Usage:
    python test.py OUT_DIR "" standings.csv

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
from matplotlib.lines import Line2D
from matplotlib.patches import FancyBboxPatch

# ---------------------------------------------------------------- settings
OUT_DIR = sys.argv[1] if len(sys.argv) > 1 else "."
DATA_CSV = sys.argv[3] if len(sys.argv) > 3 else "standings.csv"
# result = subprocess.run(
#     ["Rscript", "pull_data.R"],
#     capture_output=True, text=True, check=True
# )
# print(result.stdout)  # R's console output, if you want it
os.makedirs(OUT_DIR, exist_ok=True)
OUT_PNG = os.path.join(OUT_DIR, "bundesliga_infographic.png")
OUT_PDF = os.path.join(OUT_DIR, "bundesliga_infographic.pdf")

SEASONS = ["2022", "2023", "2024", "2025"]   # clockwise from the top-right quarter
LIVE_SEASON = "2026"                          # still in progress

# Light palette
BG = "#FAFAF7"
CARD = "#FFFFFF"
GRID = "#E2E8F0"
SPOKE = "#CBD5E1"
INK = "#0F172A"
MUTED = "#475569"
COL_CHAMP = "#D97706"
COL_CL = "#0F9D8A"
COL_MID = "#94A3B8"
COL_REL = "#E11D48"
ACCENT = "#4F46E5"   # season average and card accent

plt.rcParams.update({"font.family": "DejaVu Sans"})

# ---------------------------------------------------------------- data
if not os.path.exists(DATA_CSV):
    sys.exit(f"Data file not found: {DATA_CSV}")
df = pd.read_csv(DATA_CSV)
df.columns = df.columns.str.strip()
missing = [c for c in ["team", "Pts", "Pos", "Season"] if c not in df.columns]
if missing:
    sys.exit(f"Missing columns in {DATA_CSV}: {missing}")
df["team"] = df["team"].astype(str).str.strip()
df["Season"] = df["Season"].astype(str).str.strip()
df = df[df["Season"].isin(SEASONS)]

absent = [s for s in SEASONS if s not in set(df["Season"])]
if absent:
    sys.exit(f"Seasons missing from the data: {absent}")

PMAX = int(np.ceil((df["Pts"].max() + 5) / 10) * 10)   # outer ring, shared by all seasons
R_MAX = 7.0                                            # radius of PMAX points
K = 0.08                                               # radius per point, same for every season


def ring_value(points):
    """Snap a points total to its ring: the nearest multiple of 10 (exact 5s go to the even ten)."""
    return round(points / 10) * 10
SEASON_R = R_MAX + 1.4
YLIM = SEASON_R + 0.8
QUARTER = math.pi / 2
HALF_SPREAD = math.radians(24)   # how far a swarm may spread from its quarter's centre
MIN_DIST = 0.34                  # minimum gap between dot centres (data units)
AX_BOX = [0.07, 0.10, 0.44, 0.78]  # left, bottom, width, height of the circle (figure fraction)


def season_table(season):
    rows = df[df["Season"] == season].sort_values("Pos")
    return rows.to_dict("records")  # index 0 = 1st place


def swarm(clubs, q):
    """Place each dot in its quarter, nudging it sideways until it no longer overlaps."""
    centre = q * QUARTER + QUARTER / 2
    step = math.radians(0.6)
    placed = []     # (x, y) of dots already placed
    angles = {}
    # highest totals first, so leaders keep the centre of their quarter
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
        if chosen is None:  # too crowded: fall back to the centre of the quarter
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


# ---------------------------------------------------------------- figure
fig = plt.figure(figsize=(13, 8), facecolor=BG)

# left: the circular swarm
ax = fig.add_axes(AX_BOX, projection="polar")
ax.set_facecolor(CARD)
ax.set_theta_zero_location("N")
ax.set_theta_direction(-1)
ax.set_ylim(0, YLIM)
ax.set_xticks([])
ax.set_yticks([])
ax.grid(False)
ax.spines["polar"].set_color(SPOKE)

rings = list(range(10, PMAX + 1, 10))
for t in rings:
    circle = np.linspace(0, 2 * np.pi, 240)
    # drawn above the shaded quarters, so the grid shows in every quarter
    ax.plot(circle, np.full(240, t * K), color="#CBD5E1", lw=0.9, zorder=0.5)
# the same scale is printed on all four spokes, so every quarter can be read
for t in rings:
    for spoke in (0, math.pi / 2, math.pi, 3 * math.pi / 2):
        ax.text(spoke, t * K, str(t), ha="center", va="center", fontsize=7.5, color=MUTED,
                zorder=7, bbox=dict(boxstyle="round,pad=0.12", fc=CARD, ec="none"))

for q, season in enumerate(SEASONS):
    clubs = season_table(season)
    n = len(clubs)
    angles = swarm(clubs, q)

    if q % 2 == 0:  # soft shading on alternate quarters
        ax.bar(q * QUARTER + QUARTER / 2, PMAX * K + 0.5, width=QUARTER, bottom=0,
               color="#F1F5F9", linewidth=0, zorder=0)
    ax.plot([q * QUARTER, q * QUARTER], [0, PMAX * K + 0.5], color=SPOKE, lw=1.0,
            ls=(0, (3, 3)), zorder=1)

    # season average as a dashed arc across the quarter
    mean_pts = np.mean([c["Pts"] for c in clubs])
    arc = np.linspace(q * QUARTER, (q + 1) * QUARTER, 80)
    ax.plot(arc, np.full(80, mean_pts * K), color=ACCENT, lw=1.6, ls=(0, (4, 2)), zorder=3)

    for k, c in enumerate(clubs):
        theta = angles[k]
        r = ring_value(c["Pts"]) * K
        colour = colour_for(k, n)
        ax.scatter(theta, r, s=340, c=colour, alpha=0.18, linewidths=0, zorder=4)
        ax.scatter(theta, r, s=72, c=colour, edgecolors=CARD, linewidths=0.8, zorder=5)

    # name the leader just beyond its dot
    ax.text(angles[0], ring_value(clubs[0]["Pts"]) * K + 0.45, clubs[0]["team"], ha="center", va="center",
            fontsize=8.5, fontweight="bold", color=COL_CHAMP, zorder=6,
            bbox=dict(boxstyle="round,pad=0.15", fc=CARD, ec="none", alpha=0.9))

    # season label outside the circle, centred on its quarter
    label = season + (" · to date" if season == LIVE_SEASON else "")
    ax.text(q * QUARTER + QUARTER / 2, SEASON_R, label, ha="center", va="center",
            fontsize=13, fontweight="bold", color=INK, zorder=6)
# 
right: season summary cards
panel = fig.add_axes([0.53, 0.08, 0.45, 0.80])
panel.set_xlim(0, 1)
panel.set_ylim(0, 1)
panel.axis("off")

CARD_H = 0.205
for i, season in enumerate(SEASONS):
    clubs = season_table(season)
    n = len(clubs)
    mean_pts = np.mean([c["Pts"] for c in clubs])
    margin = clubs[0]["Pts"] - clubs[1]["Pts"]
    top = 0.97 - i * (CARD_H + 0.025)
    bottom = top - CARD_H

    panel.add_patch(FancyBboxPatch((0.0, bottom), 1.0, CARD_H,
                                   boxstyle="round,pad=0,rounding_size=0.02",
                                   fc=CARD, ec=GRID, lw=1.0))
    panel.add_patch(FancyBboxPatch((0.0, bottom), 0.012, CARD_H, boxstyle="square,pad=0",
                                   fc=ACCENT, ec="none"))

    title = season + (" · to date" if season == LIVE_SEASON else "")
    panel.text(0.04, top - 0.045, title, fontsize=14, fontweight="bold", color=INK, va="center")
    panel.text(0.96, top - 0.045, f"avg {mean_pts:.0f} pts", fontsize=10, color=MUTED,
               va="center", ha="right")

    lead = clubs[0]
    tie_text = "level on points" if margin == 0 else f"+{margin} pts"
    panel.text(0.04, top - 0.105, f"Leader: {lead['team']} ({lead['Pts']} pts), {tie_text}",
               fontsize=10.5, color=INK, va="center")

    bottom_three = clubs[n - 3:]
    bottom_text = ",  ".join(f"{c['team']} {c['Pts']}" for c in bottom_three)
    panel.text(0.04, top - 0.160, f"Bottom three: {bottom_text}", fontsize=9.5, color=COL_REL,
               va="center")

# ---------------------------------------------------------------- header, legend, footer
fig.text(0.04, 0.955, "Bundesliga 2023–2026: points by club", fontsize=20,
         fontweight="bold", color=INK, va="top")
fig.text(0.04, 0.915, "Each dot is a club's points total. Distance from the centre = points, "
         "on one scale for every season.",
         fontsize=10, color=MUTED, va="top")

handles = [
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_CHAMP, markeredgecolor="none",
           markersize=8, label="Leader"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_CL, markeredgecolor="none",
           markersize=8, label="Champions League (2nd–4th)"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_MID, markeredgecolor="none",
           markersize=8, label="Mid-table"),
    Line2D([], [], marker="o", ls="", markerfacecolor=COL_REL, markeredgecolor="none",
           markersize=8, label="Bottom three (16th–18th)"),
    Line2D([], [], color=ACCENT, lw=1.6, ls="--", label="Season average"),
]
leg = fig.legend(handles=handles, loc="lower center", bbox_to_anchor=(0.5, 0.035), ncol=5,
                 frameon=False, fontsize=8.5)
for text in leg.get_texts():
    text.set_color(INK)

fig.text(0.04, 0.01, f"Source: standings data. Each dot sits on the nearest 10-point ring "
         f"(10–{PMAX}), same scale in every quarter. Season {LIVE_SEASON} is still in progress.",
         fontsize=8, style="italic", color=MUTED)

fig.savefig(OUT_PNG, dpi=200, facecolor=BG)
fig.savefig(OUT_PDF, facecolor=BG)
print("saved", OUT_PNG, OUT_PDF)
plt.show()  # opens a window when a GUI backend is active
