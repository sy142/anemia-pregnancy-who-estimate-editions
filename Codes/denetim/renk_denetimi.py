import csv
import itertools
import sys
from pathlib import Path

import numpy as np
from colorspacious import cspace_convert, deltaE

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import figur_stili as st

GORME = {"normal": None, "deuteranopia": "deuteranomaly", "protanopia": "protanomaly", "tritanopia": "tritanomaly"}


def benzet(rgb, tur):
    if tur is None:
        return rgb
    s = cspace_convert(rgb, {"name": "sRGB1+CVD", "cvd_type": tur, "severity": 100}, "sRGB1")
    return np.clip(s, 0, 1)


def rgb(h):
    return np.array([int(h[i:i + 2], 16) / 255 for i in (1, 3, 5)])


ciftler = list(itertools.combinations(("mixed", "ed2025", "ed2021"), 2)) + [("mixed", "sakin"), ("poorest", "richest")]
satirlar = []
for a, b in ciftler:
    s = {"color_1": a, "color_2": b, "code_1": st.RENK[a], "code_2": st.RENK[b]}
    for ad, tur in GORME.items():
        s[ad] = "%.1f" % deltaE(benzet(rgb(st.RENK[a]), tur), benzet(rgb(st.RENK[b]), tur), input_space="sRGB1", uniform_space="CAM02-UCS")
    la, lb = (cspace_convert(rgb(st.RENK[k]), "sRGB1", "CIELab")[0] for k in (a, b))
    s["lightness_difference"] = "%.1f" % abs(la - lb)
    satirlar.append(s)

with open(st.DENETIM / "palet_uzakliklari.csv", "w", newline="", encoding="utf-8") as f:
    y = csv.DictWriter(f, fieldnames=list(satirlar[0]), lineterminator="\n")
    y.writeheader()
    y.writerows(satirlar)
