import json
import re
import subprocess
from pathlib import Path

import pandas as pd

KOK = Path(__file__).resolve().parents[2]
HAM = KOK / "R_Data ve Python Data" / "ham_kopya"
STATU = {"NONPREGNANT": "PREGNANCYSTATUS_NONPREGNANT", "PREGNANT": "PREGNANCYSTATUS_PREGNANT", "TOTAL": "PREGNANCYSTATUS_TOTAL"}
AD_2015 = {
    "Democratic People’s Republic of Korea": "PRK", "Democratic Republic of the Congo": "COD",
    "Sudan (former)": "former_Sudan", "Swaziland": "SWZ", "The former Yugoslav Republic of Macedonia": "MKD",
    "Turkey": "TUR", "Czech Republic": "CZE", "Nicaragua": "NIC",
}


def parmak_izi(d, birim):
    d = d.sort_values([birim, "yil", "statu"])
    return {k: tuple(v[["yil", "statu", "n", "l", "u"]].round(1).astype(str).agg("|".join, axis=1)) for k, v in d.groupby(birim)}


def sade(s):
    s = re.sub(r"\((the|The)\)", "", s)
    return re.sub(r"[^a-z]", "", s.lower().replace("é", "e").replace("ô", "o").replace("ç", "c").replace("ã", "a").replace("í", "i").replace("ü", "u"))


a = pd.DataFrame(json.loads((HAM / "WHO21_a.json").read_text(encoding="utf-8"))["value"])
a = a[a.SpatialDimType == "COUNTRY"].rename(columns={"SpatialDim": "iso3", "TimeDim": "yil", "Dim2": "statu", "NumericValue": "n", "Low": "l", "High": "u"})
a = a[a.statu != "PREGNANCYSTATUS_TOTAL"]
u = pd.read_csv(HAM / "WHO25.csv", dtype={"DIM_GEO_CODE_M49": str})
u = u[u.DIM_GEO_CODE_TYPE.isin(["COUNTRY", "NATIONAL LIBERATION MOVEMENT"]) & (u.DIM_PREGNANCYSTATUS != "TOTAL")].copy()
u["statu"] = u.DIM_PREGNANCYSTATUS.map(STATU)
u = u.rename(columns={"DIM_GEO_CODE_M49": "m49", "DIM_TIME": "yil", "RATE_PER_100_N": "n", "RATE_PER_100_NL": "l", "RATE_PER_100_NU": "u"})
ia, iu = parmak_izi(a, "iso3"), parmak_izi(u, "m49")
ters = {}
for k, v in ia.items():
    ters.setdefault(v, []).append(k)
satirlar = []
adlar = u.drop_duplicates("m49").set_index("m49").GEO_NAME_SHORT
for m, v in iu.items():
    aday = ters.get(v, [])
    assert len(aday) == 1, (m, adlar[m], aday)
    satirlar.append((m.zfill(3), aday[0], adlar[m]))
t = pd.DataFrame(satirlar, columns=["m49", "iso3", "who_name"]).sort_values("iso3")
assert t.iso3.is_unique and t.m49.is_unique and len(t) == 194

w = pd.read_csv(HAM / "UN_WPP.csv").drop_duplicates("Code").dropna(subset=["Code"]).set_index("Code").Entity
t["wpp_name"] = t.iso3.map(w)
print("WPP adıyla sade eşleşmeyenler (gözle okunur):")
print(t[t.apply(lambda r: sade(r.who_name) != sade(str(r.wpp_name)), axis=1)].to_string())

metin = subprocess.run(["pdftotext", "-layout", "-f", "35", "-l", "40", str(HAM / "WHO15.pdf"), "-"], capture_output=True, text=True, check=True).stdout
(HAM / "WHO15_A33.txt").write_text(metin, encoding="utf-8")
SAYI = r"(\d+)\s+(\d+) to (\d+)\s+(\d+)\s+(\d+) to (\d+)\s+([\d.]+)\s+([\d.]+) to ([\d.]+)\s+(Severe|Moderate|Mild)\s*$"
kalip = re.compile(r"^\s*(\S.*?)\s{2,}" + SAYI)
adsiz = re.compile(r"^\s+" + SAYI)
hepsi = metin.splitlines()
adlar15 = []
for i, s in enumerate(hepsi):
    if kalip.match(s):
        ad = kalip.match(s).group(1)
    elif adsiz.match(s):
        ad = hepsi[i - 1].strip() + " " + hepsi[i + 1].strip()
    else:
        continue
    adlar15.append(re.sub(r"\s*\(the\)", "", ad).strip())
assert len(adlar15) == len(set(adlar15)) == 185 == len(re.findall(r"\b(?:Severe|Moderate|Mild)\b", metin))
bul = {sade(r.who_name): r.iso3 for r in t.itertuples()} | {sade(str(r.wpp_name)): r.iso3 for r in t.itertuples()}
kod15 = []
for ad in adlar15:
    temiz = re.sub(r"(?<=\))b$", "", ad)
    kod15.append(AD_2015.get(temiz) or bul.get(sade(temiz)))
d15 = pd.DataFrame({"name_2015": adlar15, "iso3": kod15})
assert d15.iso3.notna().all() and d15.iso3.is_unique, d15[d15.iso3.isna()]
d15.to_csv(KOK / "Codes" / "ulke_adlari_2015.csv", index=False)
t.to_csv(KOK / "Codes" / "ulke_kodlari.csv", index=False)
print(len(d15), "2015 adı;", len(t), "ülke kodu; 2015 listesinde olup 2025 baskısında olmayan:", sorted(set(d15.iso3) - set(t.iso3)))
print("2015 adı ile bugünkü adı sadeleştirildiğinde farklı olanlar:")
m = d15.merge(t, on="iso3")
print(m[m.apply(lambda r: sade(r.name_2015) != sade(r.who_name), axis=1)][["name_2015", "iso3", "who_name"]].to_string())
