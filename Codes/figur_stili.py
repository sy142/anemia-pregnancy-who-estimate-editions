import json
import os
import re
import warnings
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from PIL import Image

KOK = Path(__file__).resolve().parent.parent
VERI = KOK / "R_Data ve Python Data" / "figur_verileri"
FIGURLER = KOK / "Figures"
DENETIM = KOK / "Results" / "denetim"
ETIKET = json.loads((KOK / "Codes" / "etiketler.json").read_text(encoding="utf-8"))
PROFIL = os.environ.get("YAZIM_PROFILI", ETIKET["profil"])
KURAL = ETIKET["profiller"][PROFIL]

MM = 1 / 25.4
CIFT = 174 * MM

YAZI_TIPLERI = {
    "fira": {
        "aile": "Fira Sans",
        "klasor": "FiraSans",
        "dosyalar": ["FiraSans-Regular.ttf", "FiraSans-SemiBold.ttf"],
    },
}

PALETLER = {
    "kor": {
        "mixed": "#CC3A08", "mixed_orta": "#F0A585", "mixed_acik": "#FCE8DF",
        "ed2025": "#4733B8", "ed2025_orta": "#AFA5E8", "ed2025_acik": "#ECE9FA",
        "ed2021": "#14A697", "ed2021_acik": "#D5F0ED",
        "sakin": "#8C80D6", "poorest": "#D99100", "richest": "#A3246E",
        "yazi": "#1C1B2E", "ikincil": "#55536B", "cerceve": "#3A384F", "izgara": "#E7E6EF", "ara": "#D9D7E3",
    },
}

SECILEN = ("fira", "kor")
RENK = dict(PALETLER[SECILEN[1]])

PUNTO = {"eksen": 7.5, "isaret": 7, "etiket": 7.5, "panel": 9.5, "sayi": 9}

BICIM = {
    "mixed": {"ls": "-", "lw": 1.8, "marker": "D", "ms": 3.6},
    "ed2025": {"ls": "-", "lw": 1.4, "marker": "o", "ms": 3.6},
    "ed2021": {"ls": (0, (4, 1.6)), "lw": 1.4, "marker": "s", "ms": 3.4},
}


def kur(yazi_tipi=SECILEN[0], palet=SECILEN[1]):
    t = YAZI_TIPLERI[yazi_tipi]
    yollar = [KOK / "Codes" / "fonts" / t["klasor"] / d for d in t["dosyalar"]]
    font_manager.fontManager.ttflist = [f for f in font_manager.fontManager.ttflist if f.name != t["aile"]]
    for y in yollar:
        if not y.exists():
            raise FileNotFoundError(y)
        font_manager.fontManager.addfont(str(y))
    for agirlik in ("regular", "semibold"):
        bulunan = font_manager.findfont(font_manager.FontProperties(family=t["aile"], weight=agirlik), fallback_to_default=False)
        if Path(bulunan).resolve().parent != yollar[0].resolve().parent:
            raise RuntimeError("beklenmeyen yazi tipi: " + bulunan)
    harita = font_manager.get_font(str(yollar[0])).get_charmap()
    for kod in (0x2212, 0x2013, 0x2265):
        if kod not in harita:
            raise RuntimeError("eksik karakter: %04X" % kod)
    warnings.filterwarnings("error", message=".*[Gg]lyph.*missing.*")
    warnings.filterwarnings("error", message=".*findfont.*")
    RENK.clear()
    RENK.update(PALETLER[palet])
    plt.rcdefaults()
    plt.rcParams.update({
        "font.family": [t["aile"]], "font.size": PUNTO["etiket"], "font.weight": "regular",
        "axes.unicode_minus": True, "axes.edgecolor": RENK["cerceve"], "axes.linewidth": 0.7,
        "axes.labelcolor": RENK["yazi"], "axes.labelsize": PUNTO["eksen"], "axes.labelpad": 4,
        "axes.spines.top": True, "axes.spines.right": True, "axes.axisbelow": True,
        "text.color": RENK["yazi"], "xtick.color": RENK["cerceve"], "ytick.color": RENK["cerceve"],
        "xtick.labelcolor": RENK["yazi"], "ytick.labelcolor": RENK["yazi"],
        "xtick.labelsize": PUNTO["isaret"], "ytick.labelsize": PUNTO["isaret"],
        "xtick.major.size": 2.6, "ytick.major.size": 2.6, "xtick.major.width": 0.7, "ytick.major.width": 0.7,
        "xtick.major.pad": 2.5, "ytick.major.pad": 2.5,
        "legend.frameon": False, "legend.fontsize": PUNTO["etiket"],
        "figure.facecolor": "white", "axes.facecolor": "white", "savefig.facecolor": "white",
        "pdf.fonttype": 42, "ps.fonttype": 42, "lines.solid_capstyle": "round", "lines.dash_capstyle": "butt",
        "axes.prop_cycle": plt.cycler(color=[RENK["mixed"], RENK["ed2025"], RENK["ed2021"]]),
    })
    return t


def yazim(x):
    for a, b in KURAL["yazim"].items():
        x = x.replace(a, b)
    return x


def et(*yol):
    d = ETIKET["figurler"]
    for a in yol:
        d = d[a]
    return yazim(d)


def sayi(x, basamak=0, arti=False):
    x = float(x)
    m = "%.*f" % (basamak, abs(x) + 1e-9)
    tam, _, kesir = m.partition(".")
    if len(tam) >= 5:
        tam = re.sub(r"(?<=\d)(?=(\d{3})+$)", KURAL["binlik"], tam)
    m = tam + ("." + kesir if kesir else "")
    if not re.search("[1-9]", m):
        return m
    return ("\u2212" if x < 0 else "+" if arti else "") + m


def eksen_sayisi(basamak=0, arti=False):
    return matplotlib.ticker.FuncFormatter(lambda v, _: sayi(v, basamak, arti))


def panel(ax, harf, dx=-0.0, dy=4):
    ax.annotate("(%s)" % harf, xy=(0, 1), xycoords="axes fraction", xytext=(dx, dy), textcoords="offset points",
                ha="left", va="bottom", fontsize=PUNTO["panel"], fontweight="semibold", color=RENK["yazi"])


def kaydet(fig, ad, klasor=None, dpi=600, bicimler=("png", "pdf", "tiff")):
    klasor = Path(klasor or FIGURLER)
    klasor.mkdir(parents=True, exist_ok=True)
    if "png" in bicimler:
        fig.savefig(klasor / (ad + ".png"), dpi=dpi, metadata={"Software": None})
    if "pdf" in bicimler:
        fig.savefig(klasor / (ad + ".pdf"), metadata={"Creator": None, "Producer": None, "CreationDate": None})
    if "tiff" in bicimler:
        with Image.open(klasor / (ad + ".png")) as g:
            g.convert("RGB").save(klasor / (ad + ".tiff"), compression="tiff_lzw", dpi=(dpi, dpi))
    plt.close(fig)


def en_kucuk_yazi(fig):
    boylar = [t.get_fontsize() for t in fig.findobj(matplotlib.text.Text) if t.get_text().strip() and t.get_visible()]
    return min(boylar)
