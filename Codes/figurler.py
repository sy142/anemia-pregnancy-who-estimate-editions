import json
import re
import sys
import time

import numpy as np
import pandas as pd
from matplotlib.lines import Line2D
from matplotlib.patches import FancyArrowPatch, PathPatch, Rectangle
from matplotlib.path import Path as Yol

sys.dont_write_bytecode = True

import figur_stili as st
from figur_stili import BICIM, CIFT, KOK, MM, PUNTO, RENK, VERI, et, eksen_sayisi, kaydet, panel, plt, sayi

KISA = st.ETIKET["ulke_kisa"]
SAYILAR = json.loads((KOK / "Results" / "sayilar.json").read_text(encoding="utf-8"))


def oku(ad):
    return pd.read_csv(VERI / (ad + ".csv"))


def seri(ax, x, y, tur, renk=None, her=None, zorder=3):
    b = BICIM[tur]
    ax.plot(x, y, ls=b["ls"], lw=b["lw"], color=renk or RENK[tur], marker=b["marker"], ms=b["ms"], mew=0.7, mec="white",
            markevery=her, zorder=zorder, clip_on=False)


def izgara(ax, eksen="y"):
    ax.grid(True, axis=eksen, color=RENK["izgara"], lw=0.6)


def figur1():
    d = oku("figure1_world")
    b = oku("figure1_start_years")
    fig = plt.figure(figsize=(CIFT, 80 * MM))
    ax = fig.add_axes([0.062, 0.135, 0.438, 0.775])
    bx = fig.add_axes([0.590, 0.135, 0.398, 0.775])

    for yil, tur in ((2021, "ed2021"), (2025, "ed2025")):
        z = d[d.edition == yil].sort_values("year")
        ax.fill_between(z.year, z.low, z.high, color=RENK[tur], alpha=0.16, lw=0, zorder=1)
        seri(ax, z.year.to_numpy(), z.value.to_numpy(), tur)
    al = lambda e, y: float(d[(d.edition == e) & (d.year == y)].value.iloc[0])
    e19, y19, y23 = al(2021, 2019), al(2025, 2019), al(2025, 2023)
    for bas, tur in ((e19, "mixed"), (y19, "ed2025")):
        ax.add_patch(FancyArrowPatch((2019, bas), (2023, y23), arrowstyle="-|>,head_length=4.5,head_width=2.2", mutation_scale=1,
                                     lw=2.0, color=RENK[tur], shrinkA=3, shrinkB=3.5, zorder=5,
                                     connectionstyle="arc3,rad=%s" % ("-0.18" if tur == "mixed" else "0.28")))
    ax.annotate(sayi(y23 - e19, 1, True), xy=(2024.1, 37.0), ha="left", va="bottom", fontsize=PUNTO["sayi"], fontweight="semibold", color=RENK["mixed"])
    ax.annotate(et("F1", "a_mixed"), xy=(2024.1, 38.0), ha="left", va="bottom", fontsize=PUNTO["isaret"], color=RENK["yazi"], linespacing=1.1)
    ax.annotate(sayi(y23 - y19, 1, True), xy=(2024.1, 34.1), ha="left", va="top", fontsize=PUNTO["sayi"], fontweight="semibold", color=RENK["ed2025"])
    ax.annotate(et("F1", "a_same"), xy=(2024.1, 33.1), ha="left", va="top", fontsize=PUNTO["isaret"], color=RENK["yazi"], linespacing=1.1)
    for x, y, ha, dx, dy in ((2019, e19, "center", 0, 7), (2019, y19, "center", 0, -13), (2023, y23, "left", 5, -2.5)):
        ax.annotate(sayi(y, 1), xy=(x, y), xytext=(dx, dy), textcoords="offset points", ha=ha, va="baseline", fontsize=PUNTO["etiket"], fontweight="semibold", zorder=6)
    ax.text(2011.2, 39.12, et("ortak", "ed2021"), ha="left", va="bottom", fontsize=PUNTO["etiket"], fontweight="semibold")
    ax.text(2000.4, 36.2, et("ortak", "ed2025"), ha="left", va="top", fontsize=PUNTO["etiket"], fontweight="semibold")
    ax.set_xlim(1999.3, 2030.9)
    ax.set_ylim(30, 45)
    ax.set_xticks([2000, 2005, 2010, 2015, 2019, 2023])
    ax.set_yticks([30, 35, 40, 45])
    ax.set_xlabel(et("F1", "a_x"))
    ax.set_ylabel(et("F1", "a_y"))
    izgara(ax)
    panel(ax, "a")

    for hesap, tur in (("mixed", "mixed"), ("within2025", "ed2025"), ("within2021", "ed2021")):
        z = b[(b.calculation == hesap) & b["mean"].notna()].sort_values("year")
        bx.fill_between(z.year, z.low, z.high, color=RENK[tur], alpha=0.16, lw=0, zorder=1)
        seri(bx, z.year.to_numpy(), z["mean"].to_numpy(), tur)
    bx.text(2009.5, 4.35, et("ortak", "mixed"), ha="center", va="bottom", fontsize=PUNTO["etiket"], fontweight="semibold")
    bx.text(2007.6, 1.62, et("ortak", "same"), ha="left", va="bottom", fontsize=PUNTO["etiket"], fontweight="semibold")
    bx.text(2000.2, 0.78, et("ortak", "within2021"), ha="left", va="top", fontsize=PUNTO["etiket"], fontweight="semibold")
    bx.set_xlim(1999.3, 2019.7)
    bx.set_ylim(0, 5)
    bx.set_xticks([2000, 2005, 2010, 2015, 2019])
    bx.set_yticks(range(6))
    bx.set_xlabel(et("F1", "b_x"))
    bx.set_ylabel(et("F1", "b_y"))
    izgara(bx)
    panel(bx, "b")
    return fig


def serit(ax, x0, x1, a0, a1, b0, b1, renk, alfa, z):
    xm = (x0 + x1) / 2
    yol = Yol([(x0, a0), (xm, a0), (xm, b0), (x1, b0), (x1, b1), (xm, b1), (xm, a1), (x0, a1), (x0, a0)],
              [Yol.MOVETO, Yol.CURVE4, Yol.CURVE4, Yol.CURVE4, Yol.LINETO, Yol.CURVE4, Yol.CURVE4, Yol.CURVE4, Yol.CLOSEPOLY])
    ax.add_patch(PathPatch(yol, facecolor=renk, alpha=alfa, lw=0, zorder=z))


def figur2():
    d = oku("figure2_countries")
    f = oku("figure2_flows")
    fig = plt.figure(figsize=(CIFT, 97 * MM))
    ax = fig.add_axes([0.066, 0.112, 0.418, 0.822])
    bx = fig.add_axes([0.566, 0.112, 0.422, 0.822])

    X, Y = (-4.4, 4.4), (-23, 19)
    ax.add_patch(Rectangle((X[0], 0), -X[0], Y[1], facecolor=RENK["mixed_acik"], lw=0, zorder=0))
    ax.add_patch(Rectangle((0, Y[0]), X[1], -Y[0], facecolor=RENK["mixed_acik"], lw=0, zorder=0))
    ax.axhline(0, color=RENK["cerceve"], lw=0.8, zorder=2)
    ax.axvline(0, color=RENK["cerceve"], lw=0.8, zorder=2)
    ax.plot(X, X, color=RENK["ikincil"], lw=0.9, ls=(0, (4, 2)), zorder=2)
    ters = d.same_change * d.mixed_change < 0
    sifir = d.same_change * d.mixed_change == 0
    ayni = ~ters & ~sifir
    ax.scatter(d.same_change[ayni], d.mixed_change[ayni], s=13, marker="o", color=RENK["sakin"], ec="white", lw=0.4, zorder=3)
    ax.scatter(d.same_change[sifir], d.mixed_change[sifir], s=11, marker="o", color="white", ec=RENK["ikincil"], lw=0.8, zorder=3)
    ax.scatter(d.same_change[ters], d.mixed_change[ters], s=17, marker="D", color=RENK["mixed"], ec="white", lw=0.4, zorder=4)
    n = {
        "ul": int(((d.same_change < 0) & (d.mixed_change > 0)).sum()), "ur": int(((d.same_change > 0) & (d.mixed_change > 0)).sum()),
        "ll": int(((d.same_change < 0) & (d.mixed_change < 0)).sum()), "lr": int(((d.same_change > 0) & (d.mixed_change < 0)).sum()),
    }
    yer = {"ul": (0.025, 0.975, "left", "top"), "ur": (0.975, 0.975, "right", "top"), "ll": (0.025, 0.025, "left", "bottom"), "lr": (0.975, 0.025, "right", "bottom")}
    for k, (x, y, ha, va) in yer.items():
        renk = RENK["mixed"] if k in ("ul", "lr") else RENK["yazi"]
        ust = va == "top"
        ax.text(x, y if ust else y + 0.075, sayi(n[k]), transform=ax.transAxes, ha=ha, va=va, fontsize=14, fontweight="semibold", color=renk, zorder=6)
        ax.text(x, y - 0.066 if ust else y, et("F2", "q_" + k), transform=ax.transAxes, ha=ha, va=va, fontsize=PUNTO["isaret"], linespacing=1.1, zorder=6)
    adlar = {"YEM": (5, -1, "left"), "PNG": (6, -2, "left"), "IDN": (0, 5, "center"), "EGY": (-5, -3, "right"), "PHL": (0, -9, "center"),
             "LKA": (-5, -3, "right"), "ARG": (-5, 2, "right"), "MMR": (6, -3, "left")}
    for iso, (dx, dy, ha) in adlar.items():
        z = d[d.iso3 == iso].iloc[0]
        ad = ", ".join(KISA[i] for i in ("IDN", "LAO")) if iso == "IDN" else KISA.get(iso, z.country)
        ax.annotate(ad, xy=(z.same_change, z.mixed_change), xytext=(dx, dy), textcoords="offset points", ha=ha, fontsize=PUNTO["isaret"], zorder=6,
                    bbox=dict(facecolor="white", lw=0, pad=0.6) if iso == "PHL" else None)
    ax.set_xlim(*X)
    ax.set_ylim(*Y)
    ax.set_xticks(range(-4, 5, 2))
    ax.set_yticks(range(-20, 16, 5))
    ax.xaxis.set_major_formatter(eksen_sayisi())
    ax.yaxis.set_major_formatter(eksen_sayisi())
    ax.set_xlabel(et("F2", "a_x"))
    ax.set_ylabel(et("F2", "a_y"))
    panel(ax, "a")

    ARA, EN, PAS, ACIK = 7, 0.95, 4.7, 2.6
    TON = {"mixed": {-1: RENK["mixed"], 0: "white", 1: RENK["mixed_orta"]}, "same": {-1: RENK["ed2025"], 0: "white", 1: RENK["ed2025_orta"]}}
    sinirlar = [0, 0.5, 1]
    for i, l in enumerate(sinirlar):
        z = f[f.limit == l]
        m = {(int(r.mixed), int(r.same)): int(r.n) for r in z.itertuples()}
        x0, x1 = i * PAS, i * PAS + ACIK
        sol = {a: sum(m[(a, c)] for c in (-1, 0, 1)) for a in (-1, 0, 1)}
        sag = {c: sum(m[(a, c)] for a in (-1, 0, 1)) for c in (-1, 0, 1)}
        taban_sol, taban_sag, t = {}, {}, 0
        for a in (1, 0, -1):
            taban_sol[a] = t
            t += sol[a] + ARA
        t = 0
        for a in (1, 0, -1):
            taban_sag[a] = t
            t += sag[a] + ARA
        for x, taban, nn, hesap in ((x0, taban_sol, sol, "mixed"), (x1, taban_sag, sag, "same")):
            for a in (-1, 0, 1):
                ax2 = Rectangle((x, taban[a]), EN, nn[a], facecolor=TON[hesap][a], edgecolor=RENK["mixed" if hesap == "mixed" else "ed2025"], lw=0.7, zorder=4)
                bx.add_patch(ax2)
                orta = taban[a] + nn[a] / 2
                if nn[a] >= 14:
                    bx.text(x + EN / 2, orta, sayi(nn[a]), ha="center", va="center", fontsize=PUNTO["isaret"], fontweight="semibold", color="white" if a == -1 else RENK["yazi"], zorder=6)
                else:
                    dis = x - 0.12 if hesap == "mixed" else x + EN + 0.12
                    bx.text(dis, orta, sayi(nn[a]), ha="right" if hesap == "mixed" else "left", va="center", fontsize=PUNTO["isaret"], fontweight="semibold", zorder=6)
        s_sol, s_sag = dict(taban_sol), dict(taban_sag)
        for a in (1, 0, -1):
            for c in (1, 0, -1):
                k = m[(a, c)]
                if k:
                    zit = a * c == -1
                    serit(bx, x0 + EN, x1, s_sol[a], s_sol[a] + k, s_sag[c], s_sag[c] + k, RENK["mixed"] if zit else RENK["ara"], 0.55, 3 if zit else 2)
                s_sol[a] += k
                s_sag[c] += k
        bx.text((x0 + x1 + EN) / 2, -5, et("F2", "b_opposite") % sayi(m[(-1, 1)] + m[(1, -1)]), ha="center", va="top", fontsize=PUNTO["isaret"], fontweight="semibold", color=RENK["mixed"], linespacing=1.1)
        bx.text((x0 + x1 + EN) / 2, 193 + 2 * ARA + 41, et("F2", "limit%s" % (str(l) if l % 1 else str(int(l)))), ha="center", va="bottom", fontsize=PUNTO["etiket"], fontweight="semibold", linespacing=1.05)
        bx.text(x0 + EN / 2, 193 + 2 * ARA + 3, et("F2", "b_mixed"), ha="center", va="bottom", fontsize=PUNTO["isaret"], linespacing=1.0)
        bx.text(x1 + EN / 2, 193 + 2 * ARA + 3, et("F2", "b_same"), ha="center", va="bottom", fontsize=PUNTO["isaret"], linespacing=1.0)
        if i == 0:
            for a, k in ((-1, "decline"), (0, "no_change"), (1, "increase")):
                bx.text(x0 - 0.62, taban_sol[a] + sol[a] / 2, et("ortak", k), ha="right", va="center", rotation=90, fontsize=PUNTO["etiket"], fontweight="semibold")
        if i:
            bx.axvline(i * PAS - (PAS - ACIK - EN) / 2, color=RENK["izgara"], lw=0.8, zorder=1)
    bx.set_xlim(-1.75, 13.45)
    bx.set_ylim(-35, 281)
    bx.set_xticks([])
    bx.set_yticks([])
    panel(bx, "b")
    return fig


def ari(x, cap):
    sira = np.argsort(np.abs(x - np.median(x)))
    yy = np.zeros(len(x))
    kon = []
    for i in sira:
        aday = [0.0]
        for (a, b) in kon:
            dx = abs(x[i] - a)
            if dx < cap:
                h = np.sqrt(cap ** 2 - dx ** 2)
                aday += [b + h, b - h]
        aday.sort(key=abs)
        for y in aday:
            if all((x[i] - a) ** 2 + (y - b) ** 2 >= cap ** 2 * 0.999 for a, b in kon):
                yy[i] = y
                break
        kon.append((x[i], yy[i]))
    return yy


def figur3():
    d = oku("figure3_countries")
    w = oku("figure3_world").iloc[0]
    c = oku("figure3_counts")
    fig = plt.figure(figsize=(CIFT, 84 * MM))
    ax = fig.add_axes([0.126, 0.130, 0.504, 0.790])
    bx = fig.add_axes([0.708, 0.130, 0.280, 0.790])

    X, Y = (-60, 105), (-1.02, 1.12)
    ax.add_patch(Rectangle((X[0], Y[0]), -X[0], Y[1] - Y[0], facecolor=RENK["izgara"], alpha=0.55, lw=0, zorder=0))
    ax.axvline(0, color=RENK["cerceve"], lw=0.8, zorder=1)
    ax.axvline(-50, color=RENK["yazi"], lw=1.2, ls=(0, (4, 2)), zorder=1)
    ax.axhline(0.05, color=RENK["izgara"], lw=0.8, zorder=1)
    kutu = ax.get_position()
    oran = (Y[1] - Y[0]) / (X[1] - X[0]) * (kutu.width * CIFT) / (kutu.height * 84 * MM)
    for sutun, tur, y0, dunya in (("relative_mixed", "mixed", 0.56, w.relative_mixed), ("relative_same", "ed2025", -0.46, w.relative_same)):
        x = d[sutun].to_numpy()
        yy = ari(x, 2.05) * oran
        azal = x < 0
        ax.scatter(x[~azal], y0 + yy[~azal], s=9.5, marker="o", facecolor=RENK[tur + ("_orta" if tur != "ed2021" else "")], ec=RENK[tur], lw=0.35, zorder=3)
        ax.scatter(x[azal], y0 + yy[azal], s=9.5, marker="o", color=RENK[tur], ec=RENK[tur], lw=0.35, zorder=3)
        ax.vlines(dunya, y0 - 0.30, y0 + 0.40, color=RENK["yazi"], lw=0.9, zorder=2)
        ax.scatter([dunya], [y0 + 0.40], s=30, marker="D", color=RENK["yazi"], ec="white", lw=0.5, zorder=5)
        ax.text(dunya + 3, y0 + 0.40, et("F3", "world") + " " + sayi(dunya, 1, True) + "%", ha="left", va="center", fontsize=PUNTO["isaret"], fontweight="semibold", zorder=6)
        ax.text(-47, y0 + 0.28, sayi(int(azal.sum())), ha="left", va="bottom", fontsize=14, fontweight="semibold", color=RENK[tur])
        ax.text(-47, y0 + 0.085, et("F3", "less"), ha="left", va="bottom", fontsize=PUNTO["isaret"], linespacing=1.1)
    ax.text(-51.5, 1.07, et("F3", "target").replace("\n", " "), rotation=90, ha="right", va="top", fontsize=PUNTO["isaret"])
    ax.set_xlim(*X)
    ax.set_ylim(*Y)
    ax.set_yticks([0.56, -0.46], [et("F3", "a_mixed"), et("F3", "a_same")])
    ax.tick_params(axis="y", length=0)
    ax.set_xticks([-50, -25, 0, 25, 50, 75, 100])
    ax.xaxis.set_major_formatter(eksen_sayisi())
    ax.set_xlabel(et("F3", "a_x"))
    panel(ax, "a")

    al = lambda o, h: int(c[(c.measure == o) & (c.calculation == h)].n.iloc[0])
    xt, xl = [], []
    for i, o in enumerate(("decline", "decline10")):
        iki = al(o, "both")
        for j, (h, tur) in enumerate((("mixed", "mixed"), ("same", "ed2025"))):
            x, t = i * 2.5 + j, al(o, h)
            bx.bar(x, iki, 0.82, color=RENK[tur], zorder=3)
            bx.bar(x, t - iki, 0.82, bottom=iki, facecolor=RENK[tur + "_acik"], edgecolor=RENK[tur], hatch="/////", lw=0.8, zorder=3)
            bx.bar(x, t, 0.82, facecolor="none", edgecolor=RENK[tur], lw=0.8, zorder=4)
            bx.text(x, t + 1.2, sayi(t), ha="center", va="bottom", fontsize=PUNTO["sayi"], fontweight="semibold")
            xt.append(x)
            xl.append(et("F3", "b_mixed" if h == "mixed" else "b_same"))
        bx.text(i * 2.5 + 0.5, 84.5, et("F3", "b_" + o), ha="center", va="center", fontsize=PUNTO["etiket"], fontweight="semibold", linespacing=1.05)
    bx.axvline(1.75, color=RENK["izgara"], lw=0.8)
    bx.set_xticks(xt, xl)
    bx.tick_params(axis="x", length=0)
    bx.set_xlim(-0.75, 4.25)
    bx.set_ylim(0, 92)
    bx.set_yticks(range(0, 81, 20))
    bx.set_ylabel(et("F3", "b_y"))
    izgara(bx)
    tut = [Rectangle((0, 0), 1, 1, facecolor=RENK["ikincil"], ec=RENK["ikincil"]), Rectangle((0, 0), 1, 1, facecolor="white", ec=RENK["ikincil"], hatch="/////")]
    bx.legend(tut, [et("F3", "b_both"), et("F3", "b_only")], loc="upper left", bbox_to_anchor=(0.51, 0.86), fontsize=PUNTO["isaret"], handlelength=1.2, handleheight=1.0, labelspacing=0.5, borderpad=0.1, handletextpad=0.5)
    panel(bx, "b")
    return fig


def figur4():
    d = oku("figure4_supplements").sort_values("national90").reset_index(drop=True)
    fig = plt.figure(figsize=(CIFT, 205 * MM))
    ax = fig.add_axes([0.256, 0.050, 0.356, 0.905])
    bx = fig.add_axes([0.632, 0.050, 0.356, 0.905])
    y = np.arange(len(d))
    for a, g, harf in ((ax, "90", "a"), (bx, "180", "b")):
        a.hlines(y, d["poorest" + g], d["richest" + g], color=RENK["ara"], lw=2.2, zorder=2)
        a.scatter(d["poorest" + g], y + 0.17, s=17, marker="s", color=RENK["poorest"], ec="white", lw=0.4, zorder=4, label=et("F4", "poorest"))
        a.scatter(d["richest" + g], y - 0.17, s=19, marker="o", color=RENK["richest"], ec="white", lw=0.4, zorder=4, label=et("F4", "richest"))
        a.scatter(d["national" + g], y, s=34, marker="|", color=RENK["yazi"], lw=1.2, zorder=5, label=et("F4", "national"))
        a.set_ylim(-0.8, len(d) - 0.2)
        a.set_xlim(-2, 102)
        a.set_xlabel(et("F4", "d" + g))
        a.set_yticks(y)
        a.grid(True, axis="x", color=RENK["izgara"], lw=0.6)
        panel(a, harf)
    ax.set_xticks(range(0, 101, 20))
    bx.set_xticks(range(0, 101, 20))
    ax.set_yticklabels([(KISA.get(r.iso3, r.country) + " (" + str(r.survey) + ")").replace("'", "\u2019") for r in d.itertuples()])
    bx.set_yticklabels([])
    bx.tick_params(axis="y", length=0)
    ax.legend(loc="lower right", handletextpad=0.3, labelspacing=0.5, borderpad=0.6, frameon=True, facecolor="white", edgecolor=RENK["izgara"], framealpha=1)
    return fig


def ulke_serileri():
    d = pd.read_csv(KOK / "Results" / "denetim" / "uc_ulkeler_seri.csv")
    ulkeler = list(dict.fromkeys(d.iso3))
    fig, eks = plt.subplots(4, 4, figsize=(CIFT, 190 * MM), sharex=True, sharey=True)
    fig.subplots_adjust(0.07, 0.06, 0.99, 0.97, 0.06, 0.16)
    for a, iso in zip(eks.flat, ulkeler):
        z = d[d.iso3 == iso].sort_values("year")
        a.fill_between(z.year, z.lo21, z.hi21, color=RENK["ed2021"], alpha=0.16, lw=0)
        a.fill_between(z.year, z.lo25, z.hi25, color=RENK["ed2025"], alpha=0.14, lw=0)
        a.plot(z.year, z.est21, color=RENK["ed2021"], ls=BICIM["ed2021"]["ls"], lw=1.4)
        a.plot(z.year, z.est25, color=RENK["ed2025"], lw=1.4)
        a.axhline(40, color=RENK["ikincil"], lw=0.7, ls=(0, (1, 1.5)))
        a.set_title(KISA.get(iso, z.country.iloc[0]), fontsize=PUNTO["etiket"], pad=3)
        a.set_xticks([2000, 2010, 2019])
        izgara(a)
    for a in list(eks.flat)[len(ulkeler):]:
        a.set_visible(False)
    fig.supylabel(et("ulkeler", "y"), fontsize=PUNTO["eksen"], x=0.005)
    eks[0, 0].legend(handles=[Line2D([], [], color=RENK["ed2021"], ls=BICIM["ed2021"]["ls"], label=et("ortak", "ed2021")), Line2D([], [], color=RENK["ed2025"], label=et("ortak", "ed2025"))], loc="lower left", fontsize=PUNTO["isaret"])
    return fig


def altyazilar():
    d2 = oku("figure2_countries")
    ozel = {"%n_boot": SAYILAR["DATA.resamples.n"]["rounded"], "%n_sifir": sayi(int((d2.same_change * d2.mixed_change == 0).sum()))}

    def koy(m):
        k = m.group(1)
        if k in ozel:
            return ozel[k]
        if k.startswith("+"):
            v = SAYILAR[k[1:]]
            return sayi(v["value"], v["digits"], True)
        return SAYILAR[k]["rounded"]

    parca = ["# Figure captions", ""]
    for z in st.ETIKET["altyazi"].values():
        b, m = (re.sub(r"\{([^{}]+)\}", koy, st.yazim(z[a])) for a in ("baslik", "metin"))
        parca += ["**%s.** %s. %s" % (z["no"], b, m), ""]
    (KOK / "Results" / "figur_altyazilari.md").write_text("\n".join(parca), encoding="utf-8")


URETIM = {"Figure_1": figur1, "Figure_2": figur2, "Figure_3": figur3, "Figure_4": figur4}


def main(secim):
    st.kur()
    for ad, islev in URETIM.items():
        if secim and ad not in secim:
            continue
        t = time.time()
        fig = islev()
        kucuk = st.en_kucuk_yazi(fig)
        if kucuk < 7:
            raise RuntimeError("%s: en kucuk yazi %.1f pt" % (ad, kucuk))
        kaydet(fig, ad)
        print("%-10s %.1f sn, en küçük yazı %.1f pt" % (ad, time.time() - t, kucuk))
    if not secim:
        kaydet(ulke_serileri(), "uc_ulkeler_seri", klasor=st.DENETIM, dpi=200, bicimler=("png",))
        altyazilar()


if __name__ == "__main__":
    main(sys.argv[1:])
