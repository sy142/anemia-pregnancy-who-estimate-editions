NUFUS <- c("all women" = "all", "non-pregnant" = "np", "pregnant" = "p", "Women" = "all", "Non-pregnant women (NPW)" = "np",
           "Non-pregnant, non-lactating women (NPNLW)" = "np", "Pregnant women" = "p")
g21 <- as.data.table(suppressMessages(readxl::read_excel(file.path(HAM, "WHO21_input.xlsx"), sheet = "data", guess_max = 5000)))
stopifnot(nrow(g21) == 1067, all(g21$sex %in% c("0", "2")), nrow(girdi) == 695)
g21[, satir := .I + 1L]
g25 <- copy(girdi)[, satir := .I + 1L]
kaydet("E2.list2021.rows", nrow(g21), 0, "rows")
kaydet("E2.list2021.child_rows", g21[, sum(sex == "0")], 0, "rows", "Children, not used")
g21 <- g21[sex == "2"]
setnames(g25, "Samplesize", "samplesize")
girdi_duzelt <- function(d, l) d[, .(iso3, y1 = as.integer(beginyear), y2 = as.integer(endyear), pop = unname(NUFUS[pregnancy]), lev = adminlevel,
                                     n = suppressWarnings(as.numeric(samplesize)), mean = as.numeric(mean), below110 = as.numeric(below110), bireysel = as.integer(is_microdata), ref = Reference1, satir, liste = l)]
k21 <- girdi_duzelt(g21, 2021L)
k25 <- girdi_duzelt(g25, 2025L)
stopifnot(!anyNA(k21[, .(iso3, y1, y2, pop, lev)]), !anyNA(k25[, .(iso3, y1, y2, pop, lev)]), all(c(k21$lev, k25$lev) %in% c("National", "Subnational")))
for (d in list(k21, k25)) {
  on <- paste0("E2.list", d$liste[1])
  kaydet(paste0(on, ".women_rows"), nrow(d), 0, "rows")
  kaydet(paste0(on, ".countries"), uniqueN(d$iso3), 0, "countries and areas")
  kaydet(paste0(on, ".sources"), uniqueN(d[, .(iso3, y1, y2, ref)]), 0, "sources", "Different combinations of country, years, and first reference")
  kaydet_ga(paste0(on, ".years"), min(d$y1), max(d$y2), 0, "year")
}
SINIF_KAYIT <- rbind(g21[iso3 %in% SINIF12$iso3, .(iso3, input_list = "2021 edition", beginyear, endyear, adminlevel, pregnancy, samplesize = as.character(samplesize), mean, below110, individual_level = is_microdata, device = "", blood = "", row = satir)],
                     g25[iso3 %in% SINIF12$iso3, .(iso3, input_list = "2025 edition", beginyear, endyear, adminlevel, pregnancy, samplesize = as.character(samplesize), mean, below110, individual_level = is_microdata, device = Equipment_used, blood = Type_bloodsource, row = satir)])
k21 <- k21[iso3 %in% c19$iso3]
k25 <- k25[iso3 %in% c19$iso3]

ANAHTAR <- c("iso3", "y1", "y2", "pop", "lev")
aday <- merge(k21[, !c("liste", "ref")], k25[, !c("liste", "ref")], by = ANAHTAR, suffixes = c("21", "25"), allow.cartesian = TRUE)
aday[, uzaklik := fifelse(!is.na(n21) & !is.na(n25) & n21 == n25, 0, 2) + fifelse(!is.na(mean21) & !is.na(mean25), pmin(abs(mean21 - mean25), 50) / 100, 0.6)]
setorderv(aday, c(ANAHTAR, "uzaklik", "satir21", "satir25"))
eslesen <- aday[0]
while (nrow(aday)) {
  eslesen <- rbind(eslesen, aday[, .SD[1], by = ANAHTAR], use.names = TRUE)
  aday <- aday[!satir21 %in% eslesen$satir21 & !satir25 %in% eslesen$satir25]
}
bir_yil <- merge(k21[!satir %in% eslesen$satir21, !c("liste", "ref")], k25[!satir %in% eslesen$satir25, !c("liste", "ref")], by = c("iso3", "pop", "lev", "n"), suffixes = c("21", "25"))
bir_yil <- bir_yil[!is.na(n) & abs(y121 - y125) <= 1 & abs(y221 - y225) <= 1]
stopifnot(!anyDuplicated(bir_yil$satir21), !anyDuplicated(bir_yil$satir25))
kaydet("E2.match.key.rows", nrow(eslesen), 0, "matched rows", "Same country, years, population, and level")
kaydet("E2.match.one_year.rows", nrow(bir_yil), 0, "matched rows", "Years differ by one and the sample size is equal")

KARAR <- fread("Codes/girdi_eslesme_kararlari.csv", colClasses = "character", encoding = "UTF-8")
no <- function(x) lapply(strsplit(x, ";", fixed = TRUE), as.integer)
KARAR[, `:=`(r21 = no(rows_2021), r25 = no(rows_2025))]
stopifnot(all(KARAR$decision %in% c("same", "partial", "unclear", "key_match_wrong", "only_2021", "only_2025")),
          all(unlist(Map(function(u, a, b) all(k21[satir %in% a, iso3] == u) & all(k25[satir %in% b, iso3] == u) & k21[satir %in% a, .N] == length(a) & k25[satir %in% b, .N] == length(b),
                         KARAR$iso3, KARAR$r21, KARAR$r25))))
elle <- function(d) KARAR[decision == d, if (.N) rbindlist(Map(function(a, b) CJ(satir21 = a, satir25 = b), r21, r25))]
yanlis <- elle("key_match_wrong")
otomatik <- rbind(eslesen[, .(satir21, satir25, how = "key")], bir_yil[, .(satir21, satir25, how = "one_year")])
belirsiz <- elle("unclear")
stopifnot(nrow(yanlis[otomatik, on = .(satir21, satir25), nomatch = NULL]) == nrow(yanlis), nrow(belirsiz[otomatik, on = .(satir21, satir25), nomatch = NULL]) == nrow(belirsiz),
          KARAR[decision == "only_2021", all(lengths(r21) > 0 & lengths(r25) == 0)], KARAR[decision == "only_2025", all(lengths(r25) > 0 & lengths(r21) == 0)])
bag <- rbind(otomatik[!yanlis, on = .(satir21, satir25)], elle("same")[!otomatik, on = .(satir21, satir25)][, how := "read"])
acik21 <- k21[!satir %in% bag$satir21]
acik25 <- k25[!satir %in% bag$satir25]
komsu <- function(k, o) k[, .(var = o[iso3 == .BY$iso3 & y1 <= .BY$y2 + 1L & y2 >= .BY$y1 - 1L, .N] > 0), by = .(iso3, y1, y2, satir)][var == TRUE, satir]
stopifnot(all(komsu(acik21, k25) %in% unlist(KARAR$r21)), all(komsu(acik25, k21) %in% unlist(KARAR$r25)),
          !any(unlist(KARAR[decision %in% c("only_2021", "partial"), r21]) %in% bag$satir21), !any(unlist(KARAR[decision %in% c("only_2025", "partial"), r25]) %in% bag$satir25))
kaydet("E2.match.read.countries", uniqueN(KARAR$iso3), 0, "countries", "Countries with a record that was matched or left unmatched after reading the references")
kaydet("E2.match.key_rejected.rows", nrow(yanlis), 0, "matched rows", "Matches by key rejected after reading the references or comparing the sample sizes")
kaydet("E2.match.unclear.rows", KARAR[decision == "unclear", .N], 0, "matched rows", "Match by key kept")

ayni_n <- data.table(k21[match(bag$satir21, satir), .(n21 = n, mean21 = mean)], k25[match(bag$satir25, satir), .(n25 = n, mean25 = mean)])
ayni_n <- ayni_n[!is.na(n21) & !is.na(n25) & n21 == n25 & !is.na(mean21) & !is.na(mean25)]
kaydet("E2.match.mean_compared.rows", nrow(ayni_n), 0, "matched rows", "Equal sample size and a mean hemoglobin concentration in both lists")
kaydet("E2.match.mean_equal.rows", ayni_n[, sum(abs(mean21 - mean25) < 0.1 - 1e-9)], 0, "matched rows", "Difference of less than 0.1 g/L")

kumele <- function(bag) {
  d <- c(paste0("a", k21$satir), paste0("b", k25$satir))
  z <- setNames(seq_along(d), d)
  ea <- paste0("a", bag$satir21)
  eb <- paste0("b", bag$satir25)
  repeat {
    m <- data.table(d = c(ea, eb), m = rep(pmin(z[ea], z[eb]), 2))[, .(m = min(m)), by = d]
    if (all(z[m$d] == m$m)) return(z)
    z[m$d] <- m$m
  }
}
ulke_grubu <- function(bag, nufus = c("all", "np", "p"), yalniz_ulusal = FALSE) {
  z <- kumele(bag)
  h <- rbind(k21, k25)[pop %in% nufus]
  h[, kume := z[paste0(fifelse(liste == 2021L, "a", "b"), satir)]]
  if (yalniz_ulusal) h <- h[lev == "National"]
  k <- h[, .(ulusal = any(lev == "National"), var21 = any(liste == 2021L), var25 = any(liste == 2025L)), by = .(iso3, kume)][ulusal == TRUE]
  k <- k[, .(ekli = any(!var21), cikan = any(!var25)), by = iso3]
  g <- setNames(k[, fcase(ekli & cikan, "both", ekli, "added", cikan, "removed", default = "same")], k$iso3)
  fcoalesce(unname(g[c19$iso3]), "none")
}
e2 <- c19[, .(iso3, country, region, R, T)]
e2[, `:=`(women = ulke_grubu(bag), pregnant = ulke_grubu(bag, "p"), women_key_only = ulke_grubu(otomatik[, .(satir21, satir25)], yalniz_ulusal = TRUE),
          women_unclear_apart = ulke_grubu(bag[!belirsiz, on = .(satir21, satir25)]))]
E2_GRUP <- c("none", "same", "added", "removed", "both")
E2 <- rbindlist(lapply(c("women", "pregnant", "women_key_only", "women_unclear_apart"), function(b) rbindlist(lapply(E2_GRUP, function(g) e1_ozet(e2[get(b) == g], b, g)))))
stopifnot(E2[, sum(n), by = bolme][, all(V1 == 193)], E2[, sum(buyuk), by = bolme][, all(V1 == SAYILAR$B1.H1.larger.n$value)])
for (i in seq_len(nrow(E2))) {
  on <- paste0("E2.", E2$bolme[i], ".", E2$grup[i])
  kaydet(paste0(on, ".n"), E2$n[i], 0, "countries")
  kaydet(paste0(on, ".abs_revision.median"), E2$r2[i], 1, PP)
  kaydet_ga(paste0(on, ".abs_revision.quartiles"), E2$r1[i], E2$r3[i], 1, PP)
  kaydet(paste0(on, ".abs_same_change.median"), E2$t2[i], 1, PP)
  kaydet_ga(paste0(on, ".abs_same_change.quartiles"), E2$t1[i], E2$t3[i], 1, PP)
  kaydet(paste0(on, ".signed_revision.median"), E2$isaretli[i], 1, PP)
  kaydet(paste0(on, ".revision_down.n"), E2$asagi[i], 0, "countries")
  kaydet(paste0(on, ".revision_up.n"), E2$yukari[i], 0, "countries")
  kaydet(paste0(on, ".revision_larger.n"), E2$buyuk[i], 0, "countries")
}
kayitli21 <- unique(k21$iso3)
kayitli25 <- unique(k25$iso3)
kaydet("E2.no_record_2025.with_record_2021.n", e2[, sum(iso3 %in% kayitli21 & !iso3 %in% kayitli25)], 0, "countries", "Any record for women, national or subnational")
kaydet("E2.no_record_2021.with_record_2025.n", e2[, sum(iso3 %in% kayitli25 & !iso3 %in% kayitli21)], 0, "countries", "Any record for women, national or subnational")
kaydet("E2.no_record_in_either.n", e2[, sum(!iso3 %in% c(kayitli21, kayitli25))], 0, "countries", "Any record for women, national or subnational")
sinif_grup <- e2[iso3 %in% SINIF12$iso3]
for (g in E2_GRUP) kaydet(paste0("E2.class_changed.", g, ".n"), sinif_grup[, sum(women == g)], 0, "countries")
kaydet("E2.class_changed.any_removed.n", sinif_grup[, sum(women %in% c("removed", "both"))], 0, "countries", "Countries with at least one national record for women that is only in the 2021 list")
for (k in SINIF12$iso3) kaydet(paste0("E2.class_changed.", k), sinif_grup[iso3 == k, women], 0, "group", "National records for women")

bicim <- data.table(k21[match(bag$satir21, satir), .(iso3, lev21 = lev, b21 = bireysel)], k25[match(bag$satir25, satir), .(lev25 = lev, b25 = bireysel)])
stopifnot(!anyNA(bicim[, .(b21, b25)]))
kaydet("E2.match.pairs", nrow(bicim), 0, "pairs of rows")
kaydet("E2.match.individual_to_summary.pairs", bicim[, sum(b21 == 1 & b25 == 0)], 0, "pairs of rows", "Individual-level data in the 2021 edition and summary statistics in the 2025 edition")
bicim_degisen <- bicim[(lev21 == "National" | lev25 == "National") & b21 == 1 & b25 == 0, unique(iso3)]
ayni_ulke <- e2[women == "same"]
for (b in c(TRUE, FALSE)) {
  on <- paste0("E2.women.same.", if (b) "with" else "without", "_individual_to_summary")
  z <- ayni_ulke[(iso3 %in% bicim_degisen) == b]
  kaydet(paste0(on, ".n"), nrow(z), 0, "countries", "At least one national survey with individual-level data in the 2021 edition and summary statistics in the 2025 edition")
  kaydet(paste0(on, ".revision_larger.n"), z[, sum(abs(R) > abs(T))], 0, "countries")
}
for (g in c("same", "removed")) kaydet(paste0("E2.women.", g, ".south_east_asia_or_western_pacific.n"), e2[women == g, sum(region %in% c("SEAR", "WPR"))], 0, "countries")
cikan <- k21[lev == "National" & !satir %in% bag$satir21]
kalan <- k21[lev == "National" & satir %in% bag$satir21]
kaydet("E2.removed.national_rows.n", nrow(cikan), 0, "rows")
kaydet("E2.removed.national_rows.without_mean.n", cikan[, sum(is.na(mean))], 0, "rows")
kaydet("E2.matched.national_rows.n", nrow(kalan), 0, "rows", "Rows of the 2021 list")
kaydet("E2.matched.national_rows.without_mean.n", kalan[, sum(is.na(mean))], 0, "rows", "Rows of the 2021 list")
cikan_gebe <- cikan[iso3 %in% SINIF12$iso3 & pop == "p" & !is.na(below110)][order(iso3, y1, y2)]
for (i in seq_len(nrow(cikan_gebe))) {
  on <- cikan_gebe[i, paste0("E2.removed_survey.", iso3, ".", if (y1 == y2) y1 else paste0(y1, "_", y2), ".pregnant")]
  kaydet(paste0(on, ".prevalence"), 100 * cikan_gebe$below110[i], 1, "%", "Hemoglobin below 110 g/L, value in the 2021 list")
  kaydet(paste0(on, ".samplesize"), cikan_gebe$n[i], 0, "women")
}

hepsi <- rbind(k21, k25)
hepsi[, eslesme := fifelse(liste == 2021L, bag$how[match(satir, bag$satir21)], bag$how[match(satir, bag$satir25)])]
hepsi[is.na(eslesme), eslesme := "none"]
hepsi[, kume := kumele(bag)[paste0(fifelse(liste == 2021L, "a", "b"), satir)]]
hepsi[, karsilik := vapply(seq_len(.N), function(i) paste(sort(if (liste[i] == 2021L) bag[satir21 == satir[i], satir25] else bag[satir25 == satir[i], satir21]), collapse = ";"), "")]
setorder(hepsi, iso3, y1, y2, liste, pop, satir)
fwrite(hepsi[, .(iso3, input_list = liste, row = satir, begin = y1, end = y2, level = lev, population = pop, samplesize = n, mean, match = eslesme, rows_in_other_list = karsilik)],
       file.path(DEN, "girdi_kayit_eslesmesi.csv"))
fwrite(bir_yil[, .(iso3, population = pop, level = lev, samplesize = n, row_2021 = satir21, begin_2021 = y121, end_2021 = y221, mean_2021 = mean21, row_2025 = satir25, begin_2025 = y125, end_2025 = y225, mean_2025 = mean25)],
       file.path(DEN, "girdi_bir_yil_farkli.csv"))
fwrite(e2[, .(iso3, country, region, revision = R / 10, same_edition_change = T / 10, women, pregnant, women_key_only, women_unclear_apart)], file.path(DEN, "girdi_ulke_gruplari.csv"))
SINIF_KAYIT[, match := hepsi$eslesme[match(paste(substr(input_list, 1, 4), row), paste(hepsi$liste, hepsi$satir))]]
SINIF_KAYIT <- merge(SINIF12[, .(iso3)], SINIF_KAYIT, by = "iso3", all.x = TRUE)
SINIF_KAYIT <- merge(c19[, .(iso3, country)], SINIF_KAYIT, by = "iso3")
SINIF_KAYIT[is.na(input_list), input_list := "no record in either list"]
setorder(SINIF_KAYIT, country, beginyear, endyear, input_list, pregnancy)
fwrite(SINIF_KAYIT, file.path(DEN, "girdi_sinif_degisen_12_ulke.csv"))
