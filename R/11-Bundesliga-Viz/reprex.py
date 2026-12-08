"""Bundesliga publication infographic v4 (layout draft; dummy data unless a CSV is given).

Usage:
    python bundesliga_infographic_v4.py                          # current folder, dummy data
    python bundesliga_infographic_v4.py OUT_DIR                  # save to OUT_DIR
    python bundesliga_infographic_v4.py OUT_DIR LOGO_DIR         # add club logos
    python bundesliga_infographic_v4.py OUT_DIR LOGO_DIR DATA.csv  # use real results

Real results CSV: one row per match with columns
    md,home,away,hg,ag
where md = matchday (1, 2, ...), home/away = club names exactly as in CLUBS,
hg/ag = home and away goals.

Logo files: one PNG per club in LOGO_DIR, named e.g. bayern.png, st_pauli.png.
Clubs without a logo get a coloured badge with initials.
"""
import os
import sys
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.gridspec import GridSpec
from matplotlib.image import imread
from matplotlib.offsetbox import AnnotationBbox, OffsetImage
from matplotlib.patches import FancyBboxPatch, Rectangle
from matplotlib.lines import Line2D

# ---------------------------------------------------------------- settings
SEED = 2026
SEASON = "2026/27"
SEASON_MATCHDAYS = 34
PUB_DATE = "18.12.2026"
SOURCE_NOTE = "DUMMY DATA: layout draft only. Replace with the official results source."

OUT_DIR = sys.argv[1] if len(sys.argv) > 1 else "."
LOGO_DIR = sys.argv[2] if len(sys.argv) > 2 else None
DATA_CSV = sys.argv[3] if len(sys.argv) > 3 else None
os.makedirs(OUT_DIR, exist_ok=True)
OUT_PNG = os.path.join(OUT_DIR, "bundesliga_infographic.png")
OUT_PDF = os.path.join(OUT_DIR, "bundesliga_infographic.pdf")

# Club colours: approximate primary colours. Check each against brand guidelines
# and edit here. Columns: name, fill, edge (outline), 3-letter badge label.
CLUBS = [
    ("Bayern",       "#DC052D", "#DC052D", "FCB"),
    ("Dortmund",     "#FDE100", "#1B1F24", "BVB"),
    ("Leverkusen",   "#1A1A1A", "#E32221", "B04"),
    ("Leipzig",      "#DD0741", "#DD0741", "RBL"),
    ("Stuttgart",    "#FFFFFF", "#E32219", "VfB"),
    ("Frankfurt",    "#E1000F", "#1B1F24", "SGE"),
    ("Freiburg",     "#5C5C5C", "#E32219", "SCF"),
    ("Wolfsburg",    "#65B32E", "#65B32E", "WOB"),
    ("Gladbach",     "#8C8C8C", "#1B1F24", "BMG"),
    ("Union Berlin", "#EB1923", "#1B1F24", "FCU"),
    ("Werder",       "#1D9053", "#1D9053", "SVW"),
    ("Hoffenheim",   "#1961B5", "#1B1F24", "TSG"),
    ("Mainz",        "#C3141E", "#1B1F24", "M05"),
    ("Augsburg",     "#BA3A26", "#1B1F24", "FCA"),
    ("Heidenheim",   "#0A2F6B", "#E30613", "FCH"),
    ("Bochum",       "#005CA9", "#1B1F24", "BOC"),
    ("St. Pauli",    "#6E4B2A", "#1B1F24", "FCSP"),
    ("Kiel",         "#005BAC", "#FFFFFF", "KSV"),
]
NAMES = [c[0] for c in CLUBS]
FILL = {i: c[1] for i, c in enumerate(CLUBS)}
EDGE = {i: c[2] for i, c in enumerate(CLUBS)}
SHORT = {i: c[3] for i, c in enumerate(CLUBS)}
N = len(NAMES)
HIGHLIGHT = {0, 1, 2}                 # Bayern, Dortmund, Leverkusen (per sketch)

ACCENT = "#C8102E"
INK = "#1B1F24"
MUTED = "#6B7280"
BAND = "#F3F4F6"
BG = "#FBFAF7"

plt.rcParams.update({"font.family": "DejaVu Sans"})


# ---------------------------------------------------------------- data
def dummy_matches():
    rng = np.random.default_rng(SEED)
    q = np.linspace(1.0, 0.0, N)      # dummy underlying strength, Bayern strongest
    attack = 1.0 + 0.9 * q + rng.normal(0, 0.08, N)
    concede = 1.5 - 0.6 * q + rng.normal(0, 0.08, N)
    matches = []
    for md in range(17):
        perm = rng.permutation(N)
        for h, a in zip(perm[0::2], perm[1::2]):
            lam_h = attack[h] * concede[a] / 1.2
            lam_a = attack[a] * concede[h] / 1.2
            matches.append((md + 1, h, a, rng.poisson(lam_h), rng.poisson(lam_a)))
    return pd.DataFrame(matches, columns=["md", "home", "away", "hg", "ag"])


def load_matches():
    if not DATA_CSV:
        return dummy_matches()
    df = pd.read_csv(DATA_CSV)
    index = {name: i for i, name in enumerate(NAMES)}
    unknown = (set(df["home"]) | set(df["away"])) - set(NAMES)
    if unknown:
        raise ValueError(f"Club names not in CLUBS: {sorted(unknown)}")
    df["home"] = df["home"].map(index)
    df["away"] = df["away"].map(index)
    return df[["md", "home", "away", "hg", "ag"]]


M = load_matches()
MATCHDAYS = int(M.md.max())

rows = []
for r in M.itertuples():
    rows.append(dict(md=r.md, team=r.home, opp=r.away, gf=r.hg, ga=r.ag))
    rows.append(dict(md=r.md, team=r.away, opp=r.home, gf=r.ag, ga=r.hg))
LM = pd.DataFrame(rows)               # one row per club per match
LM["res"] = np.where(LM.gf > LM.ga, "W", np.where(LM.gf == LM.ga, "D", "L"))
LM["pts"] = LM.res.map({"W": 3, "D": 1, "L": 0})

T = (LM.groupby("team").agg(
        P=("res", "size"),
        W=("res", lambda s: int((s == "W").sum())),
        D=("res", lambda s: int((s == "D").sum())),
        L=("res", lambda s: int((s == "L").sum())),
        GF=("gf", "sum"), GA=("ga", "sum"), Pts=("pts", "sum"))
     .reset_index())
T["GD"] = T.GF - T.GA
T["Team"] = T.team.map(lambda i: NAMES[i])
T = T.sort_values(["Pts", "GD", "GF"], ascending=False).reset_index(drop=True)
T.insert(0, "Pos", range(1, len(T) + 1))

# ---------------------------------------------------------------- derived stats
n_matches = len(M)
total_goals = int(M.hg.sum() + M.ag.sum())
goals_pm = total_goals / n_matches
home_win = (M.hg > M.ag).mean() * 100
draw_pct = (M.hg == M.ag).mean() * 100
clean_sheets = int((LM.ga == 0).sum())

top = T.iloc[0]
most = T.sort_values("GF", ascending=False).iloc[0]
best_def = T.sort_values("GA").iloc[0]
gf_tied = T[T.GF == most.GF].Team.tolist()
bm = (M.assign(m=(M.hg - M.ag).abs())
        .sort_values(["m", "md"], ascending=[False, True]).iloc[0])
if bm.hg >= bm.ag:
    bm_win, bm_lose, bm_score = NAMES[bm.home], NAMES[bm.away], f"{bm.hg}–{bm.ag}"
else:
    bm_win, bm_lose, bm_score = NAMES[bm.away], NAMES[bm.home], f"{bm.ag}–{bm.hg}"


# ---------------------------------------------------------------- helpers
def card(ax, x, w, value, label, detail, accent=False):
    ax.add_patch(FancyBboxPatch((x, 0.04), w, 0.92, boxstyle="square,pad=0",
                                fc="white", ec="#E3E6EB", lw=1))
    ax.add_patch(FancyBboxPatch((x, 0.04), 0.012, 0.92, boxstyle="square,pad=0",
                                fc=ACCENT, ec="none"))
    ax.text(x + 0.03, 0.66, value, fontsize=26, fontweight="bold",
            color=ACCENT if accent else INK, va="center")
    ax.text(x + 0.03, 0.36, label, fontsize=11.5, fontweight="bold", color=INK, va="center")
    ax.text(x + 0.03, 0.17, detail, fontsize=9.5, color=MUTED, va="center")


def ink_on(hex_colour):
    h = hex_colour.lstrip("#")
    r, g, b = int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16)
    return INK if (0.299 * r + 0.587 * g + 0.114 * b) > 160 else "white"


def logo_path(name):
    if not LOGO_DIR:
        return None
    slug = name.lower().replace(" ", "_").replace(".", "")
    for ext in (".png", ".jpg", ".jpeg"):
        p = os.path.join(LOGO_DIR, slug + ext)
        if os.path.exists(p):
            return p
    return None


# Radial scale: square-root, so the 0–2 goal range (most matches) gets more room.
R0 = 1.2          # radius of 0 goals
S = 2.0           # radial spacing factor


def rad(goals):
    return R0 + S * np.sqrt(goals)


# ---------------------------------------------------------------- figure
fig = plt.figure(figsize=(14, 22), facecolor=BG)
gs = GridSpec(6, 2, figure=fig,
              height_ratios=[0.9, 0.5, 0.8, 7.4, 5.6, 1.0],
              width_ratios=[1.4, 1.0],
              hspace=0.22, wspace=0.08,
              left=0.07, right=0.95, top=0.975, bottom=0.045)

# C1 — title & subtitle
ax_t = fig.add_subplot(gs[0, :])
ax_t.set_xlim(0, 1)
ax_t.set_ylim(0, 1)
ax_t.axis("off")
ax_t.text(0, 0.86, f"BUNDESLIGA {SEASON}  ·  MATCHDAYS 1–{MATCHDAYS}", fontsize=12,
          color=ACCENT, fontweight="bold")
ax_t.text(0, 0.46, "Goals, Points & Defence at the Halfway Mark", fontsize=34,
          fontweight="bold", color=INK, va="center")
ax_t.text(0, 0.12, f"Scoring output, defensive record and standings for all {N} clubs "
          f"after {MATCHDAYS} matchdays", fontsize=13.5, color=MUTED, va="center")
ax_t.plot([0, 1], [-0.12, -0.12], color=INK, lw=1.5, clip_on=False)

# Season strip
ax_se = fig.add_subplot(gs[1, :])
ax_se.set_xlim(0, 1)
ax_se.set_ylim(0, 1)
ax_se.axis("off")
ax_se.text(0, 0.5, f"SEASON {SEASON}", fontsize=12, fontweight="bold", color=INK, va="center")
ax_se.text(0.2, 0.5, f"Matchday {MATCHDAYS} of {SEASON_MATCHDAYS}", fontsize=11,
           color=MUTED, va="center")
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36, 0.28, fc="#E3E6EB", ec="none"))
ax_se.add_patch(Rectangle((0.5, 0.36), 0.36 * MATCHDAYS / SEASON_MATCHDAYS, 0.28,
                          fc=ACCENT, ec="none"))
ax_se.text(0.88, 0.5, f"{MATCHDAYS / SEASON_MATCHDAYS:.0%} played", fontsize=11,
           color=MUTED, va="center")

# C2 — insight cards
ax_i = fig.add_subplot(gs[2, :])
ax_i.set_xlim(0, 4)
ax_i.set_ylim(0, 1)
ax_i.axis("off")
w = 0.94
card(ax_i, 0.03, w, f"{top.Pts}", "Points — league leader",
     f"{top.Team}: {top.W}W {top.D}D {top.L}L", accent=True)
card(ax_i, 1.03, w, f"{most.GF}", "Most goals scored",
     f"{' & '.join(gf_tied)}: {most.GF / most.P:.2f} per match")
card(ax_i, 2.03, w, f"{best_def.GA}", "Fewest goals conceded",
     f"{best_def.Team}: {best_def.GA / best_def.P:.2f} per match")
card(ax_i, 3.03, w, bm_score, "Biggest margin, one match",
     f"{bm_win} beat {bm_lose} (MD {bm.md})")

# C3 — circular beeswarm
BADGE_R = 7.6
LABEL_R = 9.5
ax_b = fig.add_subplot(gs[3, 0], projection="polar")
ax_b.set_facecolor("white")
ax_b.set_theta_zero_location("N")
ax_b.set_theta_direction(-1)
ax_b.set_ylim(0, 10.3)
sector = 2 * np.pi / N

ax_b.set_xticks([i * sector for i in range(N)])
ax_b.set_xticklabels([])
ax_b.grid(color="#E3E6EB", linewidth=0.8)
ring_goals = [0, 1, 2, 4, 6]
ax_b.set_rgrids([rad(g) for g in ring_goals], labels=[str(g) for g in ring_goals],
                angle=90, fontsize=8.5, color=MUTED)
ax_b.spines["polar"].set_color("#C9CED6")

for i in range(N):
    centre = i * sector
    team_id = T.loc[i, "team"]
    vals = LM.loc[LM.team == team_id, "gf"].to_numpy()
    fill, edge = FILL[team_id], EDGE[team_id]
    for val, grp in pd.Series(vals).groupby(vals):
        k = len(grp)
        if k == 1:
            angs, rads = np.array([centre]), np.array([rad(val)])
        else:
            angs = centre + np.linspace(-0.42, 0.42, k) * sector
            rads = rad(val) + np.resize([0.0, 0.08, -0.08], k)
        ax_b.scatter(angs, rads, s=34, facecolor=fill, edgecolor=edge,
                     linewidth=1.0 if fill == "#FFFFFF" else 0.6, zorder=3)
    mean = vals.mean()
    arc = np.linspace(centre - 0.38 * sector, centre + 0.38 * sector, 24)
    ax_b.plot(arc, np.full(24, rad(mean)), color=INK, lw=2.4, zorder=4,
              solid_capstyle="butt")
    path = logo_path(NAMES[team_id])
    if path:
        ax_b.add_artist(AnnotationBbox(OffsetImage(imread(path), zoom=0.13),
                                       (centre, BADGE_R), frameon=False, zorder=5))
    else:
        ax_b.scatter([centre], [BADGE_R], s=640, facecolor=fill, edgecolor=INK,
                     linewidth=0.8, zorder=5)
        ax_b.text(centre, BADGE_R, SHORT[team_id], ha="center", va="center",
                  fontsize=7.5, fontweight="bold", color=ink_on(fill), zorder=6)
    ax_b.text(centre, LABEL_R, NAMES[team_id], ha="center", va="center",
              fontsize=9.5, color=ACCENT if team_id in HIGHLIGHT else INK,
              fontweight="bold" if team_id in HIGHLIGHT else "normal")

ax_b.set_title("C3 · Goals scored per match, by club", loc="left", fontsize=13,
               fontweight="bold", color=INK, pad=20)
ax_b.text(0.5, -0.04, "Distance from centre = goals scored. Dot = one match. Black arc = average.",
          transform=ax_b.transAxes, ha="center", fontsize=9, color=MUTED, va="top")

# Club key (right of circle)
ax_k = fig.add_subplot(gs[3, 1])
ax_k.set_xlim(0, 1)
ax_k.set_ylim(0, 1)
ax_k.axis("off")
ax_k.text(0.0, 0.985, "Club key · average goals per match", fontsize=12, fontweight="bold",
          color=INK, va="top")
for i in range(N):
    team_id = T.loc[i, "team"]
    y = 0.93 - i * 0.05
    fill, edge = FILL[team_id], EDGE[team_id]
    ax_k.scatter([0.03], [y], s=150, facecolor=fill, edgecolor=edge,
                 linewidth=1.0 if fill == "#FFFFFF" else 0.6)
    ax_k.text(0.08, y, f"{i + 1:>2}.  {NAMES[team_id]}", va="center", fontsize=10.5,
              color=ACCENT if team_id in HIGHLIGHT else INK,
              fontweight="bold" if team_id in HIGHLIGHT else "normal")
    vals = LM.loc[LM.team == team_id, "gf"]
    ax_k.text(0.95, y, f"{vals.mean():.2f}", va="center", ha="right", fontsize=10.5,
              color=MUTED)

# C4 — overall standings table
ax_tb = fig.add_subplot(gs[4, :])
ax_tb.axis("off")
ax_tb.set_title("C4 · Overall standings & stats", loc="left", fontsize=13,
                fontweight="bold", color=INK, pad=12)
cols = ["Pos", "Club", "P", "W", "D", "L", "GF", "GA", "GD", "Pts"]
cell_text = [[r.Pos, r.Team, r.P, r.W, r.D, r.L, r.GF, r.GA, f"{r.GD:+d}", r.Pts]
             for r in T.itertuples()]
tbl = ax_tb.table(cellText=cell_text, colLabels=cols, cellLoc="center",
                  colWidths=[0.05, 0.22, 0.06, 0.06, 0.06, 0.06, 0.08, 0.08, 0.08, 0.07],
                  bbox=[0, 0, 1, 1])
tbl.auto_set_font_size(False)
tbl.set_fontsize(10.5)
for (row, col), cell in tbl.get_celld().items():
    cell.set_edgecolor("#E3E6EB")
    cell.set_linewidth(0.6)
    txt = cell.get_text()
    if row == 0:
        cell.set_facecolor(INK)
        txt.set_color("white")
        txt.set_fontweight("bold")
        continue
    team_id = T.loc[row - 1, "team"]
    if team_id in HIGHLIGHT:
        cell.set_facecolor("#FBE4E8")
        txt.set_fontweight("bold")
    else:
        cell.set_facecolor("white" if row % 2 else "#F4F5F7")
    if col in (1, 9):
        txt.set_fontweight("bold")

# C5 — summary stats strip
ax_k2 = fig.add_subplot(gs[5, :])
ax_k2.set_xlim(0, 6)
ax_k2.set_ylim(0, 1)
ax_k2.axis("off")
stats = [
    (f"{n_matches}", "Matches played", f"{MATCHDAYS} matchdays × {N // 2} fixtures"),
    (f"{total_goals}", "Total goals", "all clubs combined"),
    (f"{goals_pm:.2f}", "Goals per match", "league average"),
    (f"{home_win:.0f}%", "Home wins", "share of all matches"),
    (f"{draw_pct:.0f}%", "Draws", "share of all matches"),
    (f"{clean_sheets}", "Clean sheets", f"team-matches at 0 GA"),
]
for i, (v, lab, det) in enumerate(stats):
    card(ax_k2, i + 0.03, 0.94, v, lab, det)

fig.text(0.07, 0.014, f"{SOURCE_NOTE}  ·  Publication date: {PUB_DATE}",
         fontsize=9, color=MUTED)

fig.savefig(OUT_PNG, dpi=200, facecolor=BG)
fig.savefig(OUT_PDF, facecolor=BG)
print("saved", OUT_PNG, OUT_PDF)



pd.
