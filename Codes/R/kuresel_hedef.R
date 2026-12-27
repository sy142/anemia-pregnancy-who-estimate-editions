wdi_ham <- fromJSON(file.path(HAM, "WDI_202412_allwomen.json"), simplifyVector = FALSE)
stopifnot(wdi_ham$pages == 1, length(wdi_ham$source$data) == wdi_ham$total)
wdi <- rbindlist(lapply(wdi_ham$source$data, function(z) {
  v <- setNames(vapply(z$variable, function(k) k$id, ""), vapply(z$variable, function(k) k$concept, ""))
  data.table(iso3 = v[["Country"]], version = v[["Version"]], series = v[["Series"]], year = as.integer(sub("YR", "", v[["Time"]])),
             value = if (is.null(z$value)) NA_real_ else as.numeric(z$value))
}))
stopifnot(all(wdi$version == "202412"), all(wdi$series == "SH.ANM.ALLW.ZS"), !anyDuplicated(wdi[, .(iso3, year)]))
wu <- wdi[iso3 %in% kod$iso3 & iso3 != "PSE"]
stopifnot(wu[!is.na(value), all(abs(value * 10 - round(value * 10)) < 1e-6)])

denet <- merge(dcast(wu, iso3 ~ paste0("w", year), value.var = "value"),
               dcast(iki[primary == TRUE & status != "a" & year %in% c(2012L, 2019L)], iso3 + country ~ paste0(status, year), value.var = "o"), by = "iso3", all.y = TRUE)
stopifnot(nrow(denet) == 193)
denet_uzun <- rbindlist(lapply(c(2012, 2019), function(y) denet[, .(iso3, country, year = y, all_women = onda(get(paste0("w", y))),
  pregnant = get(paste0("p", y)), nonpregnant = get(paste0("n", y)))]))
denet_uzun[, `:=`(alt = pmin(pregnant, nonpregnant), ust = pmax(pregnant, nonpregnant))]
aykiri <- denet_uzun[!is.na(all_women) & (all_women < alt - 1L | all_women > ust + 1L)]
eksik <- denet_uzun[year == 2012 & is.na(all_women)]
fwrite(aykiri[, .(iso3, country, year, all_women = all_women / 10, pregnant = pregnant / 10, nonpregnant = nonpregnant / 10)], file.path(DEN, "arsiv_seri_aykiri.csv"))
fwrite(eksik[, .(iso3, country)], file.path(DEN, "arsiv_seri_eksik.csv"))
kaydet("D1.archive.outside_pregnant_nonpregnant_range.n", nrow(aykiri), 0, "country-years", "Tolerance 0.1 points, years 2012 and 2019")
kaydet("D1.archive.missing_2012.n", nrow(eksik), 0, "countries")
stopifnot(nrow(aykiri) == 0)

d1 <- merge(wu[year == 2012 & !is.na(value), .(iso3, O = onda(value))],
            dcast(iki[primary == TRUE & status == "a" & year %in% c(2012L, 2023L)], iso3 + country + region ~ paste0("y", year), value.var = "n"), by = "iso3")
setnames(d1, c("y2012", "y2023"), c("N", "L"))
stopifnot(!anyNA(d1[, .(O, N, L)]))
hedef_hesap <- function(d) d[, `:=`(R = N - O, hedef21 = O / 2, hedef25 = N / 2, hedef_kayma = (N - O) / 2, goreli_mix = (L - O) / O * 100, goreli_same = (L - N) / N * 100,
  azal_mix = L < O, azal_same = L < N, on_mix = 10L * (O - L) >= O, on_same = 10L * (N - L) >= N, yari_mix = 2L * L <= O, yari_same = 2L * L <= N)]
hedef_hesap(d1)
setkey(d1, iso3)
kaydet("D1.countries", nrow(d1), 0, "countries")
kaydet("D1.mixed_decline.n", d1[, sum(azal_mix)], 0, "countries")
kaydet("D1.same_decline.n", d1[, sum(azal_same)], 0, "countries")
kaydet("D1.both_decline.n", d1[, sum(azal_mix & azal_same)], 0, "countries")
kaydet("D1.mixed_decline_not_in_same.n", d1[, sum(azal_mix & !azal_same)], 0, "countries")
kaydet("D1.same_decline_not_in_mixed.n", d1[, sum(!azal_mix & azal_same)], 0, "countries")
kaydet("D1.mixed_decline_10pct.n", d1[, sum(on_mix)], 0, "countries", "Relative decline of 10% or more")
kaydet("D1.same_decline_10pct.n", d1[, sum(on_same)], 0, "countries", "Relative decline of 10% or more")
kaydet("D1.both_decline_10pct.n", d1[, sum(on_mix & on_same)], 0, "countries", "Relative decline of 10% or more")
kaydet("D1.mixed_target_met.n", d1[, sum(yari_mix)], 0, "countries", "Relative decline of 50% or more")
kaydet("D1.same_target_met.n", d1[, sum(yari_same)], 0, "countries", "Relative decline of 50% or more")
kaydet("D1.both_target_met.n", d1[, sum(yari_mix & yari_same)], 0, "countries", "Relative decline of 50% or more")
kaydet("D1.revision_2012.abs_median", d1[, median(abs(R))] / 10, 1, PP)
kaydet_ga("D1.revision_2012.abs_quartiles", quantile(abs(d1$R), 0.25, names = FALSE) / 10, quantile(abs(d1$R), 0.75, names = FALSE) / 10, 1, PP)
kaydet("D1.revision_2012.up.n", d1[, sum(R > 0)], 0, "countries")
kaydet("D1.revision_2012.down.n", d1[, sum(R < 0)], 0, "countries")
kaydet("D1.target_shift.abs_median", d1[, median(abs(hedef_kayma))] / 10, 2, PP)
kaydet("D1.target_shift.at_least_1_point.n", d1[, sum(abs(hedef_kayma) >= 10)], 0, "countries")
kaydet("D1.relative_change.mixed.median", d1[, median(goreli_mix)], 1, "%")
kaydet("D1.relative_change.same.median", d1[, median(goreli_same)], 1, "%")

dw <- data.table(iso3 = "WLD", O = onda(wdi[iso3 == "WLD" & year == 2012, value]), N = dunya[.("2025", "a", 2012L), v], L = dunya[.("2025", "a", 2023L), v])
hedef_hesap(dw)
kaydet("D1.world.2012.2021ed", dw$O / 10, 1, "%")
kaydet("D1.world.2012.2025ed", dw$N / 10, 1, "%")
kaydet("D1.world.2023.2025ed", dw$L / 10, 1, "%")
kaydet("D1.world.revision_2012", dw$R / 10, 1, PP)
kaydet("D1.world.target_2021", dw$hedef21 / 10, 2, "%")
kaydet("D1.world.target_2025", dw$hedef25 / 10, 2, "%")
kaydet("D1.world.target_shift", dw$hedef_kayma / 10, 2, PP)
kaydet("D1.world.relative_change.mixed", dw$goreli_mix, 1, "%")
kaydet("D1.world.relative_change.same", dw$goreli_same, 1, "%")

np <- merge(iki[primary == TRUE & status == "n" & year == 2012, .(iso3, O = o, N = n)], iki[status == "n" & year == 2023, .(iso3, L = n)], by = "iso3")
kaydet("D1.nonpregnant.countries", nrow(np), 0, "countries", "Non-pregnant women, 2012 to 2023")
kaydet("D1.nonpregnant.mixed_decline.n", np[, sum(L < O)], 0, "countries", "Non-pregnant women, 2012 to 2023")
kaydet("D1.nonpregnant.same_decline.n", np[, sum(L < N)], 0, "countries", "Non-pregnant women, 2012 to 2023")
for (y in c(2012, 2019)) kaydet(sprintf("D1.archive.India.%d", y), wdi[iso3 == "IND" & year == y, value], 1, "%")
kaydet("D1.archive.Turkiye.values.n", wdi[iso3 == "TUR", sum(!is.na(value))], 0, "values", "Years 2012 and 2019")
