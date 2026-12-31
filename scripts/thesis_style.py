"""Shared plot style for all thesis figures (import in every notebook).

Condition colors: blue = schema factor, orange = perceptual factor.
Congruent = lighter shade, incongruent = darker shade.
Palette checked for colour-vision deficiency (all pairs dE >= 20).
The lighter shades have < 3:1 contrast on white, so always label
conditions directly or with a legend; never rely on colour alone.
"""
import matplotlib as mpl

COLORS = {
    "SC": "#5A9BE0",  # schema congruent      (light blue)
    "SI": "#1B4F9C",  # schema incongruent    (dark blue)
    "PC": "#EE8F3B",  # perceptual congruent  (light orange)
    "PI": "#A9480C",  # perceptual incongruent (dark orange)
}

# Difference waves / contrasts use the incongruent shade of the factor
DIFF_COLORS = {
    "SI-SC": COLORS["SI"],
    "PI-PC": COLORS["PI"],
}

NEUTRAL = "#666666"   # controls, chance lines, non-condition data
GRID = "#E0E0E0"

# For topographies / ERS matrices use a diverging map with a neutral midpoint
DIVERGING_CMAP = "RdBu_r"


def set_style():
    mpl.rcParams.update({
        "font.family": "Arial",
        "font.size": 9,
        "axes.titlesize": 10,
        "axes.labelsize": 9,
        "xtick.labelsize": 8,
        "ytick.labelsize": 8,
        "legend.fontsize": 8,
        "legend.frameon": False,
        "axes.spines.top": False,
        "axes.spines.right": False,
        "axes.edgecolor": "#333333",
        "axes.grid": False,
        "lines.linewidth": 1.5,
        "figure.dpi": 150,
        "savefig.dpi": 300,
        "savefig.bbox": "tight",
    })
