# Data sources and derived tables

All source files were downloaded on 26 December 2026. `Codes/ham_veri_sha256.csv` gives the full address and the SHA-256 value of each file. To repeat the analysis, place the files in `R_Data ve Python Data/ham_kopya/` and keep the names and subfolders below.

## Source files

| File | Content | Provider |
|---|---|---|
| `WHO21_p.json`, `WHO21_n.json` | 2021 edition: prevalence of anemia in pregnant and in non-pregnant women aged 15–49 years, 2000–2019 | WHO, Global Health Observatory |
| `WHO25.csv` | 2025 edition: prevalence of anemia in pregnant, non-pregnant, and all women aged 15–49 years, 2000–2023 | WHO, data.who.int |
| `WHO21_a.json` | 2025 edition, second file with the same values. Its name does not match its content. It supplies four values for all women that are absent from `WHO25.csv` | WHO, Global Health Observatory |
| `WHO21_input.xlsx` | List of hemoglobin surveys used for the 2021 edition, from the copy in the Internet Archive | WHO |
| `WHO25_input.xlsx` | List of hemoglobin surveys used for the 2025 edition | WHO |
| `WHO15.pdf` | The global prevalence of anaemia in 2011. Geneva: World Health Organization; 2015 | WHO |
| `WHO15_A33.txt` | Text of Table A3.3 (pages 35–40 of the file `WHO15.pdf`), extracted with `pdftotext -layout -f 35 -l 40` | Derived from `WHO15.pdf` |
| `WDI_202412_allwomen.json` | 2021 edition for all women aged 15–49 years, 2012 and 2019, from the archived version of December 2024 | World Bank, World Development Indicators |
| `UN_WPP.csv` | Live births by country and year, World Population Prospects 2024 | United Nations, through Our World in Data |
| `DHS/iron.json`, `DHS/surveys.json`, `DHS/countries.json` | Days of use of iron-containing supplements during the latest pregnancy, national percentages, and lists of surveys and countries | The DHS Program, ICF |
| `DHS/Refah/B99_1.json` to `M18_4.json` | Percentages for 90–179 days and for at least 180 days of use, by background characteristic | The DHS Program, ICF |
| `DHS/IDK/IDK_1.json` to `IDK_4.json` | Percentage of women who did not know the number of days, by background characteristic | The DHS Program, ICF |

The data remain subject to the terms of the providers. Please acknowledge them when you use the values:

- WHO data: https://www.who.int/about/policies/publishing/data-policy/terms-and-conditions and https://data.who.int
- World Development Indicators: https://datacatalog.worldbank.org
- World Population Prospects 2024: https://population.un.org/wpp
- The DHS Program: https://dhsprogram.com

## Derived tables

The tables are in `R_Data ve Python Data/turetilmis/`. Values marked "tenths" are stored as integers in tenths of a percentage point, so 442 means 44.2%.

### `iki_baski.csv`: both editions by country, year, and group

| Column | Meaning |
|---|---|
| `iso3`, `country`, `region` | ISO 3166 code, country name, WHO region in the 2021 edition |
| `year` | Calendar year, 2000–2023 |
| `status` | `p` pregnant women, `n` non-pregnant women, `a` all women aged 15–49 years |
| `n`, `n_lo`, `n_hi` | Value and limits of the 95% uncertainty interval in the 2025 edition, tenths |
| `o`, `o_lo`, `o_hi` | The same in the 2021 edition, tenths. Empty after 2019 and for all women |
| `births2011`, `births2019` | Live births |
| `primary` | `FALSE` for the occupied Palestinian territory, including east Jerusalem, which enters one sensitivity analysis |

### `ciftler.csv`: one row per country, group, and start year

| Column | Meaning |
|---|---|
| `year` | Start year, 2000–2019 |
| `O`, `N` | Value of the start year in the 2021 edition and in the 2025 edition, tenths |
| `P`, `L` | Value four years later in the 2021 edition (up to start year 2015) and in the 2025 edition, tenths |
| `R` | Revision, `N` − `O` |
| `T` | Same-edition change, `L` − `N` |
| `G` | Mixed-edition change, `L` − `O` |
| `mix`, `new`, `old` | Absolute change with mixed editions, within the 2025 edition, and within the 2021 edition |
| `dif` | Within-pair difference, `mix` − `new` |

The other columns have the same meaning as in `iki_baski.csv`.

### `rapor2015_2011.csv`: values for 2011 in the 2015 report

`name_2015` is the country name in the report. `est`, `lo`, and `hi` are the prevalence and its interval in whole percentages, and `class` is the class given in the report.

### `arastirma_kayitlari.csv`: survey records in the 2025 list

| Column | Meaning |
|---|---|
| `R`, `T` | Revision for 2019 and same-edition change from 2019 to 2023, tenths |
| `son`, `son_kadin` | Year in which data collection of the latest record ended: national records for pregnant women, records for any women |
| `h301` | HemoCue 301 listed in a record |
| `kan` | Blood sample in the records |
| `yalniz_alt` | Subnational records only |
| `kayit_grubu`, `kadin_grubu`, `kan_grubu` | Groups of Table S14 |

### `demir_kullanimi.csv`: use of iron-containing supplements

| Column | Meaning |
|---|---|
| `SurveyId`, `SurveyYearLabel`, `FieldworkEnd`, `yil`, `bitis` | Survey, year label, end of fieldwork |
| `evren` | Women interviewed: all women or ever-married women |
| `u90`, `u180`, `uidk` | National percentage with at least 90 days, with at least 180 days, and with an unknown number of days |
| `q90_1` to `q90_5`, `q180_1` to `q180_5`, `qidk_1` to `qidk_5` | The same percentages by wealth quintile, from the poorest (1) to the richest (5) |
| `taban`, `taban_1` to `taban_5` | Unweighted number of women, national and by wealth quintile |
| `fark90`, `fark180` | Richest minus poorest quintile, percentage points |
| `alt90`, `alt180`, `ust90`, `ust180` | The same difference with unknown answers counted as use in the poorest (`alt`) or in the richest quintile (`ust`) |
| `alti`, `uygun` | The six answer categories add up to 100%, and the survey is eligible |

## Files in `Results/denetim/`

| File | Content |
|---|---|
| `kapi_tablosu.csv` | 244 expected values, results, and differences |
| `girdi_kayit_eslesmesi.csv` | Every survey record of the two lists and how it was matched |
| `girdi_ulke_gruplari.csv` | Group of each country in Table S15 |
| `girdi_sinif_degisen_12_ulke.csv` | Records of the 12 countries in Table 3 |
| `girdi_bir_yil_farkli.csv` | Records matched although their years differ by one |
| `bosluk_butun_kadinlar.csv` | Four values for all women read from the second file of the 2025 edition |
| `arsiv_seri_aykiri.csv`, `arsiv_seri_eksik.csv` | Archived series for all women: values outside the range of the two groups (none) and countries without a value |
| `onceki_gecis_yon_2011_dogumlari.csv` | Direction of the change from 2011 to 2015 in the two calculations, with live births |
| `rapor2015_yirmi_satir.csv` | Twenty rows of Table A3.3 drawn for a check against the report |
| `uc_ulkeler_desen.csv`, `uc_ulkeler_seri.csv`, `uc_ulkeler_seri.png` | Both series of the ten countries with the largest revisions and of the countries in Table 3 |
| `palet_uzakliklari.csv` | Distances between the figure colors under color vision deficiency and in grayscale |
