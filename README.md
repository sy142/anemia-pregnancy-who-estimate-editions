# Editions of the WHO estimates and change in anemia in pregnancy: code, result tables, and supplementary material

Version 1.1.0 (2026-12-27)

Authors:

- Sena Sayan, Prof. Dr. Cemil Taşcıoğlu City Hospital, ORCID [0000-0001-6758-1127](https://orcid.org/0000-0001-6758-1127)
- Salim Yılmaz, Acibadem Mehmet Ali Aydinlar University, ORCID [0000-0003-2405-5084](https://orcid.org/0000-0003-2405-5084)
- Ahmet Murat Günal, Haliç University, ORCID [0000-0001-9109-1080](https://orcid.org/0000-0001-9109-1080)

The World Health Organization (WHO) published estimates of anemia in pregnancy in a 2021 edition and in a 2025 edition, and the values for the same country and year differ between them. The analysis covers 193 countries. It compares the four-year change in prevalence when the baseline comes from the 2021 edition and the endpoint from the 2025 edition with the change when both values come from the 2025 edition.

## What this repository contains

```
README.md, DATA_SOURCES.md, LICENSE, CITATION.cff, .zenodo.json
Supplementary_Material.pdf        definitions, equations, and Tables S1–S19 in one document
docs/Analysis_Plan.md             hypotheses, primary model, roles of the analyses, dated list of changes
Codes/
  analiz.R                        single entry point of the analysis
  R/
    ortak.R                       packages, paths, number format, paired model
    veri.R                        check of the source files, two editions in one table, country pairs
    esas_model.R                  primary model and its checks
    baski_gecisi.R                change of edition from 2019 to 2023: size, direction, 40% class
    onceki_gecis.R                previous change of edition, 2011 to 2015
    kuresel_hedef.R               2012 baseline and the 2030 target, all women
    veri_durumu_demir.R           survey records, use of iron-containing supplements
    girdi_karsilastirma.R         survey lists of the 2021 and 2025 editions, matched and compared
    duyarlilik.R                  sensitivity analyses
    panel_tanilari.R              panel tests and intervals with other variances
    kapi.R                        comparison of the results with expected values
    tablo_araclari.R, tablolar.R  tables
    figur_verileri.R, kayit.R     data for the figures, storage of the results
  figurler.py, figur_stili.py     figures and their style
  etiketler.json                  labels, titles, notes, and captions
  kapi_beklenen.csv               expected values of 244 results
  ham_veri_sha256.csv             address, date of access, and SHA-256 value of each source file
  girdi_eslesme_kararlari.csv     survey records matched after reading, with the reason
  ulke_kodlari.csv, ulke_adlari_2015.csv   country codes and names
  araclar/                        blank template for the tables, script that built the country codes
  denetim/                        simulations for the tests in Table 2, check of the figure colors
  fonts/                          typefaces with their licenses
R_Data ve Python Data/
  turetilmis/                     derived country tables
  figur_verileri/                 data behind each figure panel
Results/
  Tables/                         Tables 1–5 (.csv)
  Supplementary/                  Tables S1–S19 (.csv)
  tablolar_tumu.xlsx              all tables with titles and notes, one sheet each
  sayilar.json                    every reported number: value, rounded value, unit, note
  figur_altyazilari.md            figure captions
  denetim/                        checks and the comparison of the survey lists
  sessionInfo.txt, paket_atiflari.txt   software versions and package citations
Figures/                          Figures 1–4 (.png at 600 dpi, .pdf)
```

Folder and file names are partly in Turkish because the scripts read them by name. Keep them unchanged.

| Table | Content |
|---|---|
| Table 1 | Revision of the 2019 value and change from 2019 to 2023, by WHO region |
| Table 2 | Panel tests of the absolute four-year changes |
| Table 3 | Primary model: mean absolute four-year change with values from two editions or from one edition |
| Table 4 | Twelve countries on different sides of the 40% threshold in the two editions |
| Table 5 | Revision and change by survey records in the input lists of the two editions |
| Table S1 | Data sources and number of countries in each analysis |
| Table S2 | Definitions of the measures |
| Table S3 | Mean absolute change by start year and by edition |
| Table S4 | Difference between the two calculations by size of the revision |
| Table S5 | Revision for 2019 and change from 2019 to 2023 |
| Table S6 | Direction of the change from 2019 to 2023, by size of change |
| Table S7 | Direction of the revision and of the change, by WHO region |
| Table S8 | Direction of the change by start year |
| Table S9 | Countries that change class at the 40% and 20% thresholds |
| Table S10 | Values of both editions, revision, change, and 40% class in 193 countries |
| Table S11 | Previous change of edition, 2011 to 2015 |
| Table S12 | Change from the 2012 baseline to 2023, women aged 15–49 years |
| Table S13 | Prevalence, target level, and relative change from 2012 to 2023 in 189 countries |
| Table S14 | Revision and change by survey records and by WHO region |
| Table S15 | Revision and change by difference between the survey lists of the two editions |
| Table S16 | Use of iron-containing supplements by wealth quintile in 46 countries |
| Table S17 | Sensitivity analyses |
| Table S18 | Software and packages |
| Table S19 | Reporting items of GATHER and STROBE |

| Figure | Content |
|---|---|
| Figure 1 | Prevalence in the world by edition, and mean absolute four-year change by start year |
| Figure 2 | Change from 2019 to 2023 in the two calculations, by country |
| Figure 3 | Change from 2012 to 2023 among women aged 15–49 years, by edition of the 2012 value |
| Figure 4 | Use of iron-containing supplements in the poorest and richest wealth quintiles |

## Data access

All source files are public, and none of them contains data on individuals. They come from WHO, the World Bank, the United Nations, and The DHS Program. They are not redistributed here. `DATA_SOURCES.md` describes each file, and `Codes/ham_veri_sha256.csv` gives its address, the date of access (26 December 2026), and its SHA-256 value.

A provider can replace a file at the same address. The derived tables in `R_Data ve Python Data/turetilmis/` keep the published values of both editions as they were on that date.

## How to run

Run all commands from the root folder.

The figures are drawn from the files in this repository:

```
python Codes/figurler.py
```

The full analysis needs the source files. Place them in `R_Data ve Python Data/ham_kopya/` under the names given in `Codes/ham_veri_sha256.csv`, then run:

```
Rscript --vanilla Codes/analiz.R
python Codes/figurler.py
```

`analiz.R` stops if a source file has another SHA-256 value or if one of 244 results differs from its expected value. It takes 15 seconds to 2 minutes, depending on the computer. The random seed is 20261226. `Codes/denetim/panel_benzetimi.R` is not part of the main run.

The stored results were produced on macOS with R 4.6.1 (data.table, fixest, plm, jsonlite, readxl, digest, stringi, officer, flextable, and writexl) and Python 3.13.16. The versions are in `Results/sessionInfo.txt`, `Codes/requirements.txt`, and Table S18. A run from a clean copy on Linux with R 4.6.2 gave the same rounded value for all 2018 stored numbers.

## License

The code, tables, and figures are released under the MIT License (`LICENSE`), and the supplementary material under the Creative Commons Attribution 4.0 International License. Values taken from the source files remain subject to the terms of their providers, which `DATA_SOURCES.md` names. WHO has not endorsed this analysis. The typefaces in `Codes/fonts` are under the SIL Open Font License 1.1.

## How to cite

Sayan S, Yılmaz S, Günal AM. Editions of the WHO estimates and change in anemia in pregnancy: code, result tables, and supplementary material. Version 1.1.0. Zenodo; 2026. https://doi.org/10.5281/zenodo.25694700
