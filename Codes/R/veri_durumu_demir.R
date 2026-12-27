girdi <- as.data.table(suppressMessages(readxl::read_excel(file.path(HAM, "WHO25_input.xlsx"), sheet = "data")))
stopifnot(nrow(girdi) == 695, all(c("iso3", "endyear", "adminlevel", "pregnancy", "Equipment_used") %in% names(girdi)))
gebe_ulusal <- girdi[pregnancy == "Pregnant women" & adminlevel == "National", .(son = max(as.integer(endyear))), by = iso3]
hemo <- girdi[, .(h301 = any(grepl("301", Equipment_used))), by = iso3]
KAN <- c("Capillary puncture" = "capillary", "Venipuncture" = "venous", "Not specified" = "unspecified")
stopifnot(all(girdi$Type_bloodsource %in% names(KAN)))
kadin <- girdi[, .(son_kadin = max(as.integer(endyear)), kan = paste(sort(unique(KAN[Type_bloodsource])), collapse = "+"), yalniz_alt = all(adminlevel == "Subnational")), by = iso3]
e1 <- merge(c19[, .(iso3, country, region, R, T)], gebe_ulusal, by = "iso3", all.x = TRUE)
e1 <- merge(merge(e1, hemo, by = "iso3", all.x = TRUE), kadin, by = "iso3", all.x = TRUE)
e1[is.na(h301), h301 := FALSE]
donem <- function(y) ifelse(is.na(y), "none", ifelse(y <= 2019, "to2019", "from2020"))
e1[, `:=`(kayit_grubu = donem(son), kadin_grubu = donem(son_kadin), kan_grubu = ifelse(is.na(kan) | kan %in% c("capillary", "venous"), kan, "mixed"))]
e1_ozet <- function(d, bolme, grup) d[, .(bolme = bolme, grup = grup, n = .N, r1 = ceyrek(abs(R))[1] / 10, r2 = ceyrek(abs(R))[2] / 10, r3 = ceyrek(abs(R))[3] / 10,
  t1 = ceyrek(abs(T))[1] / 10, t2 = ceyrek(abs(T))[2] / 10, t3 = ceyrek(abs(T))[3] / 10,
  isaretli = median(R) / 10, asagi = sum(R < 0), yukari = sum(R > 0), buyuk = sum(abs(R) > abs(T)))]
E1 <- rbind(rbindlist(lapply(c("none", "to2019", "from2020"), function(g) e1_ozet(e1[kayit_grubu == g], "record", g))),
            rbindlist(lapply(c("none", "to2019", "from2020"), function(g) e1_ozet(e1[kadin_grubu == g], "any_record", g))),
            rbindlist(lapply(c(FALSE, TRUE), function(g) e1_ozet(e1[h301 == g], "device", if (g) "h301" else "no301"))),
            rbindlist(lapply(c("capillary", "venous", "mixed"), function(g) e1_ozet(e1[kan_grubu == g], "blood", g))),
            rbindlist(lapply(BOLGELER, function(g) e1_ozet(e1[region == g], "region", g))))
stopifnot(E1[bolme != "blood", sum(n), by = bolme][, all(V1 == 193)], E1[bolme == "blood", sum(n)] == e1[, sum(!is.na(son_kadin))])
for (i in seq_len(nrow(E1))) {
  on <- paste0("E1.", E1$bolme[i], ".", E1$grup[i])
  kaydet(paste0(on, ".n"), E1$n[i], 0, "countries")
  kaydet(paste0(on, ".abs_revision.median"), E1$r2[i], 1, PP)
  kaydet_ga(paste0(on, ".abs_revision.quartiles"), E1$r1[i], E1$r3[i], 1, PP)
  kaydet(paste0(on, ".abs_same_change.median"), E1$t2[i], 1, PP)
  kaydet_ga(paste0(on, ".abs_same_change.quartiles"), E1$t1[i], E1$t3[i], 1, PP)
  kaydet(paste0(on, ".signed_revision.median"), E1$isaretli[i], 1, PP)
  kaydet(paste0(on, ".revision_down.n"), E1$asagi[i], 0, "countries")
  kaydet(paste0(on, ".revision_up.n"), E1$yukari[i], 0, "countries")
  kaydet(paste0(on, ".revision_larger.n"), E1$buyuk[i], 0, "countries")
}
kaydet("DATA.source.input_list.countries", uniqueN(girdi$iso3), 0, "countries and areas")
kaydet("E1.blood.unspecified_in_a_record.n", e1[, sum(grepl("unspecified", kan))], 0, "countries")
kaydet("E1.any_record.only_subnational.n", e1[, sum(yalniz_alt %in% TRUE)], 0, "countries")
kayitsiz <- merge(e1[is.na(son_kadin)], e1[!is.na(son_kadin), .(bolge_medyan = median(R)), by = region], by = "region")
stopifnot(nrow(kayitsiz) == e1[, sum(is.na(son_kadin))])
kaydet("E1.no_record.region_spearman", cor(kayitsiz$R, kayitsiz$bolge_medyan, method = "spearman"), 2, "correlation",
       "Revision of countries without a record and median revision of the countries with a record in the same region")
SON_KAYIT <- e1[, .(iso3, son_kadin)]
setkey(SON_KAYIT, iso3)
for (k in SINIF12$iso3) kaydet(paste0("E1.latest_record.", k), if (is.na(SON_KAYIT[k, son_kadin])) "None" else SON_KAYIT[k, son_kadin], 0, "year")
kaydet("E1.class_changed.without_record.n", SON_KAYIT[SINIF12$iso3, sum(is.na(son_kadin))], 0, "countries")
fwrite(e1, file.path(TUR, "arastirma_kayitlari.csv"))

dhs_oku <- function(yol) as.data.table(fromJSON(file.path(HAM, "DHS", yol), simplifyVector = TRUE)$Data)
KATEGORI <- paste0("RH_ICSP_W_", c("TNI", "L60", "B69", "B99", "M18", "IDK"))
ulkeler_dhs <- dhs_oku("countries.json")[, .(DHS_CountryCode, iso3 = ISO3_CountryCode)]
anket <- dhs_oku("surveys.json")[SurveyType == "DHS" & SurveyStatus == "Completed",
  .(SurveyId, DHS_CountryCode, CountryName, SurveyYearLabel, FieldworkEnd, evren = UniverseOfWomen)]
anket <- merge(anket, ulkeler_dhs, by = "DHS_CountryCode")
anket[, bitis := as.integer(substr(FieldworkEnd, 1, 4))]
stopifnot(!anyDuplicated(anket$SurveyId))
demir <- dhs_oku("iron.json")[CharacteristicId == 1000 & IsTotal == 1 & IsPreferred == 1 & ByVariableId == 14002 & SurveyType == "DHS" & IndicatorId %in% KATEGORI]
stopifnot(!anyDuplicated(demir[, .(SurveyId, IndicatorId)]), demir[, uniqueN(DenominatorUnweighted), by = SurveyId][, all(V1 == 1)])
ulusal <- dcast(demir, SurveyId ~ IndicatorId, value.var = "Value")
ulusal <- merge(ulusal, demir[, .(taban = as.numeric(DenominatorUnweighted[1])), by = SurveyId], by = "SurveyId")
ulusal[, toplam := rowSums(as.matrix(.SD)), .SDcols = KATEGORI]
ulusal[, `:=`(u90 = round(RH_ICSP_W_B99 + RH_ICSP_W_M18, 1), u180 = RH_ICSP_W_M18, uidk = RH_ICSP_W_IDK, alti = !is.na(toplam) & abs(toplam - 100) <= 0.35 + 1e-9)]

sayfalar <- function(kls, on) rbindlist(lapply(1:4, function(k) dhs_oku(file.path(kls, sprintf("%s_%d.json", on, k)))), fill = TRUE)
refah <- rbind(sayfalar("Refah", "B99"), sayfalar("Refah", "M18"), sayfalar("IDK", "IDK"), fill = TRUE)
stopifnot(!anyDuplicated(refah$DataId))
refah <- refah[SurveyType == "DHS" & IsPreferred == 1 & ByVariableId == 14002 & CharacteristicId %in% 6001:6005]
stopifnot(refah[CharacteristicId == 6001, all(CharacteristicLabel == "Lowest")], refah[CharacteristicId == 6005, all(CharacteristicLabel == "Highest")])
rg <- dcast(refah, SurveyId + CharacteristicId ~ IndicatorId, value.var = "Value")
rg <- merge(rg, refah[, .(taban = as.numeric(DenominatorUnweighted[1])), by = .(SurveyId, CharacteristicId)], by = c("SurveyId", "CharacteristicId"))
rg[, `:=`(q90 = round(RH_ICSP_W_B99 + RH_ICSP_W_M18, 1), q180 = RH_ICSP_W_M18, qidk = RH_ICSP_W_IDK, dilim = CharacteristicId - 6000L)]
gen <- dcast(rg, SurveyId ~ dilim, value.var = c("q90", "q180", "qidk", "taban"))
f1_hepsi <- merge(merge(anket, ulusal[, .(SurveyId, u90, u180, uidk, taban, alti)], by = "SurveyId"), gen, by = "SurveyId", all.x = TRUE)
f1_hepsi <- f1_hepsi[alti == TRUE & bitis >= 2000 & bitis <= 2023]
setorder(f1_hepsi, iso3, FieldworkEnd, SurveyId)
f1_hepsi[, uygun := !is.na(q90_1) & !is.na(q90_5) & !is.na(q180_1) & !is.na(q180_5) & taban_1 >= 50 & taban_5 >= 50]
f1 <- f1_hepsi[, .SD[.N], by = iso3][bitis >= 2015 & uygun == TRUE]
f1[, `:=`(fark90 = round(q90_5 - q90_1, 1), fark180 = round(q180_5 - q180_1, 1))]
f1[, `:=`(alt90 = round(q90_5 - (q90_1 + qidk_1), 1), ust90 = round(q90_5 + qidk_5 - q90_1, 1),
          alt180 = round(q180_5 - (q180_1 + qidk_1), 1), ust180 = round(q180_5 + qidk_5 - q180_1, 1))]
f1 <- merge(f1, kod[, .(iso3, country = who_name)], by = "iso3")
f1[, yil := gsub("-", "\u2013", SurveyYearLabel, fixed = TRUE)]
setkey(f1, iso3)
stopifnot(!anyNA(f1[, .(fark90, fark180, alt90, ust90)]), all(f1$iso3 %in% c19$iso3))
kaydet("F1.countries", nrow(f1), 0, "countries")
f1_son <- f1_hepsi[iso3 %in% c19$iso3, .(bitis = max(bitis)), by = iso3]
kaydet("F1.flow.no_survey.n", nrow(c19) - nrow(f1_son), 0, "countries", "No survey that ended by 2023 with the number of days of use")
kaydet("F1.flow.older_survey.n", f1_son[, sum(bitis < 2015)], 0, "countries", "Latest survey ended before 2015")
stopifnot(nrow(f1_son) - f1_son[, sum(bitis < 2015)] == nrow(f1))
for (k in intersect(SINIF12$iso3, f1$iso3)) {
  z <- f1[iso3 == k]
  kaydet(paste0("F1.country.", k, ".use90.national"), z$u90, 1, "%")
  kaydet(paste0("F1.country.", k, ".use90.poorest"), z$q90_1, 1, "%")
  kaydet(paste0("F1.country.", k, ".use90.richest"), z$q90_5, 1, "%")
  kaydet(paste0("F1.country.", k, ".survey"), z$yil, 0, "survey year")
}
for (g in c("90", "180")) {
  v <- f1[[paste0("fark", g)]]
  kaydet(sprintf("F1.gap%s.positive.n", g), sum(v > 0), 0, "countries", "Richest minus poorest wealth quintile")
  kaydet(sprintf("F1.gap%s.zero.n", g), sum(v == 0), 0, "countries")
  kaydet(sprintf("F1.gap%s.negative.n", g), sum(v < 0), 0, "countries")
  kaydet(sprintf("F1.gap%s.median", g), median(v), if (g == "90") 2 else 1, PP)
  kaydet_ga(sprintf("F1.gap%s.quartiles", g), ceyrek(v)[1], ceyrek(v)[3], 1, PP)
  kaydet(sprintf("F1.gap%s.unknown_low.positive.n", g), sum(f1[[paste0("alt", g)]] > 0), 0, "countries", "All unknown answers in the poorest quintile counted as users")
  kaydet(sprintf("F1.gap%s.unknown_high.positive.n", g), sum(f1[[paste0("ust", g)]] > 0), 0, "countries", "All unknown answers in the richest quintile counted as users")
  kaydet(sprintf("F1.use%s.national.median", g), median(f1[[paste0("u", g)]]), 1, "%")
  kaydet(sprintf("F1.use%s.poorest.median", g), median(f1[[paste0("q", g, "_1")]]), 1, "%")
  for (q in 2:4) kaydet(sprintf("F1.use%s.%s.median", g, c("second", "middle", "fourth")[q - 1]), median(f1[[paste0("q", g, "_", q)]]), 1, "%")
  kaydet(sprintf("F1.use%s.richest.median", g), median(f1[[paste0("q", g, "_5")]]), 1, "%")
}
tum <- f1[evren == "All Women"]
kaydet("F1.all_women.countries", nrow(tum), 0, "countries", "Surveys that interviewed all women aged 15\u201349 years")
kaydet("F1.all_women.gap90.positive.n", tum[, sum(fark90 > 0)], 0, "countries")
kaydet("F1.all_women.gap90.median", tum[, median(fark90)], 1, PP)
kaydet("F1.class_changed.with_survey.n", sum(SINIF12$iso3 %in% f1$iso3), 0, "countries")
fwrite(f1, file.path(TUR, "demir_kullanimi.csv"))
