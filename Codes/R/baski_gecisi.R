PP <- "percentage points"
Z975 <- 1.959964
set_yon <- function(x, sinir) {
  if (sinir == 0) return(sign(x))
  if (sinir == 5) return((x > 5) - (x < -5))
  (x >= sinir) - (x <= -sinir)
}

B1 <- rbindlist(list(
  c19[, .(measure = "mixed", mean = mean(mix), q1 = ceyrek(mix)[1], q2 = ceyrek(mix)[2], q3 = ceyrek(mix)[3], max = max(mix))],
  c19[, .(measure = "within2025", mean = mean(new), q1 = ceyrek(new)[1], q2 = ceyrek(new)[2], q3 = ceyrek(new)[3], max = max(new))],
  c19[, .(measure = "difference", mean = mean(dif), q1 = ceyrek(dif)[1], q2 = ceyrek(dif)[2], q3 = ceyrek(dif)[3], max = max(dif))],
  c19[, .(measure = "abs_revision", mean = mean(abs(R)), q1 = ceyrek(abs(R))[1], q2 = ceyrek(abs(R))[2], q3 = ceyrek(abs(R))[3], max = max(abs(R)))]))
for (k in c("mean", "q1", "q2", "q3", "max")) set(B1, j = k, value = B1[[k]] / 10)
B1_model <- with(c19, cift_model(mix / 10, new / 10, iso3, region))
kaydet_model("B1", B1_model)
for (i in seq_len(nrow(B1))) {
  kaydet(paste0("B1.", B1$measure[i], ".median"), B1$q2[i], 1, PP)
  kaydet_ga(paste0("B1.", B1$measure[i], ".quartiles"), B1$q1[i], B1$q3[i], 1, PP)
  kaydet(paste0("B1.", B1$measure[i], ".mean"), B1$mean[i], 2, PP)
  kaydet(paste0("B1.", B1$measure[i], ".max"), B1$max[i], 1, PP)
}

h1 <- c19[, .(iso3, region, births2019, buyuk = abs(R) > abs(T), esit = abs(R) == abs(T))]
kaydet("B1.H1.larger.n", h1[, sum(buyuk)], 0, "countries")
kaydet("B1.H1.equal.n", h1[, sum(esit)], 0, "countries")
kaydet("B1.H1.smaller.n", h1[, sum(!buyuk & !esit)], 0, "countries")
kaydet("B1.H1.share", 100 * h1[, mean(buyuk)], 1, "%", "Equal values stay in the denominator")
kaydet("B1.H1.equal.share", 100 * h1[, mean(esit)], 1, "%")
kaydet("B1.H1.smaller.share", 100 * h1[, mean(!buyuk & !esit)], 1, "%")
kaydet("B1.H1.share_birth_weighted", 100 * h1[, sum(births2019 * buyuk) / sum(births2019)], 1, "%")
kaydet("B1.H1.p_exact_binomial", h1[, binom.test(sum(buyuk), .N, 0.5)$p.value], 3, "p value", "Two-sided")
kaydet("B1.H1.p_region_sign_patterns", h1[, isaret_p(buyuk - 0.5, region)], 3, "p value")
set.seed(TOHUM)
h1_b <- rowSums(sapply(BOLGELER, function(r) {
  v <- as.integer(h1[region == r, buyuk])
  rowSums(matrix(v[sample.int(length(v), length(v) * B_ULKE, replace = TRUE)], B_ULKE))
})) / nrow(h1)
h1_ga <- quantile(h1_b, c(0.025, 0.975), type = 7, names = FALSE) * 100
kaydet_ga("B1.H1.share.region_stratified_resampling", h1_ga[1], h1_ga[2], 1, "%", "Sensitivity, 10,000 resamples of countries within regions")

SINIR <- c(0, 5, 10, 20)
capraz_yon <- function(d, sinir, dogum) {
  x <- data.table(m = set_yon(d$G, sinir), s = set_yon(d$T, sinir), b = d[[dogum]])
  z <- CJ(m = c(-1, 0, 1), s = c(-1, 0, 1))
  z <- merge(z, x[, .(n = .N, births = sum(b)), by = .(m, s)], by = c("m", "s"), all.x = TRUE)
  z[is.na(n), `:=`(n = 0L, births = 0)]
  z[, limit := sinir / 10]
  z[]
}
B2 <- rbindlist(lapply(SINIR, function(s) capraz_yon(c19, s, "births2019")))
stopifnot(B2[, sum(n), by = limit][, all(V1 == 193)], B2[, sum(births), by = limit][, all(V1 == c19[, sum(births2019)])])
b2 <- function(l, mm, ss, k = "n") B2[limit == l & m %in% mm & s %in% ss, sum(get(k))]
for (l in c(0, 0.5, 1, 2)) {
  on <- if (l == 0) "B2" else paste0("B2.limit_", sub(".", "_", l, fixed = TRUE))
  for (y in list(c("decline", -1), c("no_change", 0), c("increase", 1))) {
    v <- as.numeric(y[2])
    kaydet(paste0(on, ".mixed_", y[1], ".n"), b2(l, v, -1:1), 0, "countries")
    kaydet(paste0(on, ".same_", y[1], ".n"), b2(l, -1:1, v), 0, "countries")
    kaydet(paste0(on, ".both_", y[1], ".n"), b2(l, v, v), 0, "countries")
  }
  kaydet(paste0(on, ".mixed_decline_same_increase.n"), b2(l, -1, 1), 0, "countries")
  kaydet(paste0(on, ".mixed_decline_same_no_change.n"), b2(l, -1, 0), 0, "countries")
  kaydet(paste0(on, ".mixed_increase_same_decline.n"), b2(l, 1, -1), 0, "countries")
  kaydet(paste0(on, ".mixed_increase_same_no_change.n"), b2(l, 1, 0), 0, "countries")
  kaydet(paste0(on, ".opposite.n"), b2(l, -1, 1) + b2(l, 1, -1), 0, "countries")
  YON <- list(decline = -1, no_change = 0, increase = 1, total = -1:1)
  for (mm in names(YON)) for (ss in names(YON)) {
    hucre <- paste0(on, ".table.mixed_", mm, ".same_", ss)
    kaydet(paste0(hucre, ".n"), b2(l, YON[[mm]], YON[[ss]]), 0, "countries")
    kaydet(paste0(hucre, ".births_million"), b2(l, YON[[mm]], YON[[ss]], "births") / 1e6, 1, "million live births, 2019")
  }
}
kaydet("B2.opposite.at_least_0_5.n", c19[, sum(G * T < 0 & pmin(abs(G), abs(T)) >= 5)], 0, "countries")
kaydet("B2.mixed_decline_not_in_same.n", b2(0, -1, 0:1), 0, "countries")
kaydet("B2.mixed_increase_not_in_same.n", b2(0, 1, -1:0), 0, "countries")
kaydet("B2.mixed_decline_not_in_same.births", b2(0, -1, 0:1, "births"), 0, "live births, 2019")
kaydet("B2.mixed_decline_not_in_same.births_pct", 100 * b2(0, -1, 0:1, "births") / c19[, sum(births2019)], 1, "% of live births, 2019")
kaydet("B2.opposite.births", b2(0, -1, 1, "births") + b2(0, 1, -1, "births"), 0, "live births, 2019")
kaydet("B2.opposite.births_pct", 100 * (b2(0, -1, 1, "births") + b2(0, 1, -1, "births")) / c19[, sum(births2019)], 1, "% of live births, 2019")

yon_ozet <- function(d) d[, .(
  countries = .N, mixed_down = sum(G < 0), mixed_zero = sum(G == 0), mixed_up = sum(G > 0),
  same_down = sum(T < 0), same_zero = sum(T == 0), same_up = sum(T > 0),
  down_up = sum(G < 0 & T > 0), down_zero = sum(G < 0 & T == 0), up_down = sum(G > 0 & T < 0), up_zero = sum(G > 0 & T == 0),
  opposite = sum(G * T < 0), rev_down = sum(R < 0), rev_zero = sum(R == 0), rev_up = sum(R > 0),
  absrev_median = median(abs(R)) / 10)]
B2_bolge <- rbindlist(c(lapply(BOLGELER, function(r) cbind(region = r, yon_ozet(c19[region == r]))),
                        list(cbind(region = "ALL", yon_ozet(c19)))))
B2_yil <- rbindlist(lapply(2000:2019, function(y) cbind(year = y, yon_ozet(cp[year == y]))))
for (r in BOLGELER) {
  z <- B2_bolge[region == r]
  kaydet(paste0("B2.region.", r, ".countries"), z$countries, 0, "countries")
  kaydet(paste0("B2.region.", r, ".revision_down.n"), z$rev_down, 0, "countries")
  kaydet(paste0("B2.region.", r, ".revision_up.n"), z$rev_up, 0, "countries")
  kaydet(paste0("B2.region.", r, ".opposite.n"), z$opposite, 0, "countries")
  kaydet(paste0("B2.region.", r, ".mixed_decline.n"), z$mixed_down, 0, "countries")
  kaydet(paste0("B2.region.", r, ".mixed_increase.n"), z$mixed_up, 0, "countries")
  kaydet(paste0("B2.region.", r, ".same_decline.n"), z$same_down, 0, "countries")
  kaydet(paste0("B2.region.", r, ".same_increase.n"), z$same_up, 0, "countries")
  kaydet(paste0("B2.region.", r, ".abs_revision.median"), z$absrev_median, 1, PP)
  kaydet(paste0("B2.region.", r, ".revision_none.n"), z$rev_zero, 0, "countries")
  kaydet(paste0("B2.region.", r, ".mixed_no_change.n"), z$mixed_zero, 0, "countries")
  kaydet(paste0("B2.region.", r, ".same_no_change.n"), z$same_zero, 0, "countries")
  kaydet(paste0("B2.region.", r, ".decline_not_in_same.n"), z$down_up + z$down_zero, 0, "countries")
  kaydet(paste0("B2.region.", r, ".increase_not_in_same.n"), z$up_down + z$up_zero, 0, "countries")
}
for (y in 2000:2019) {
  z <- B2_yil[year == y]
  kaydet(sprintf("B2.year.%d.increase_not_in_same.n", y), z$up_down + z$up_zero, 0, "countries")
  kaydet(sprintf("B2.year.%d.decline_not_in_same.n", y), z$down_up + z$down_zero, 0, "countries")
  kaydet(sprintf("B2.year.%d.opposite.n", y), z$opposite, 0, "countries")
  for (k in c("mixed", "same")) for (w in list(c("decline", "down"), c("no_change", "zero"), c("increase", "up")))
    kaydet(sprintf("B2.year.%d.%s_%s.n", y, k, w[1]), z[[paste(k, w[2], sep = "_")]], 0, "countries")
}
for (w in list(c("down", "rev_down"), c("none", "rev_zero"), c("up", "rev_up")))
  kaydet(paste0("B2.revision_", w[1], ".n"), B2_bolge[region == "ALL"][[w[2]]], 0, "countries")

uclar <- merge(iki[status == "p" & year == 2019, .(iso3, o_lo, o_hi, n_lo, n_hi)],
               iki[status == "p" & year == 2023, .(iso3, l_lo = n_lo, l_hi = n_hi)], by = "iso3")
c19 <- merge(c19, uclar, by = "iso3")
setkey(c19, iso3)
kaydet("B2.value2023_inside_ui2019.n", c19[, sum(L >= n_lo & L <= n_hi)], 0, "countries", "2023 value within the 95% uncertainty interval of the 2019 value, both from the 2025 edition")
kaydet("B2.opposite.value2023_inside_ui2019.n", c19[G * T < 0, sum(L >= n_lo & L <= n_hi)], 0, "countries", "2023 value within the 95% uncertainty interval of the 2019 value, both from the 2025 edition")
for (e in c(40, 20)) {
  kaydet(sprintf("B3.at_or_above%d.2021ed.2019.n", e), c19[, sum(O >= 10 * e)], 0, "countries")
  kaydet(sprintf("B3.at_or_above%d.2025ed.2019.n", e), c19[, sum(N >= 10 * e)], 0, "countries")
}

olasilik <- function(m, lo, hi, esik) {
  lg <- function(v) qlogis(v / 1000)
  s <- ifelse(esik <= m, lg(m) - lg(lo), lg(hi) - lg(m)) / Z975
  pnorm((lg(esik) - lg(m)) / s, lower.tail = FALSE)
}
c19[, `:=`(p21 = olasilik(O, o_lo, o_hi, 400), p25 = olasilik(N, n_lo, n_hi, 400), p23 = olasilik(L, l_lo, l_hi, 400))]
stopifnot(c19[, all(is.finite(p21) & is.finite(p25) & is.finite(p23))], c19[O >= 400, all(p21 >= 0.5)], c19[O < 400, all(p21 < 0.5)])
for (k in c19[(O >= 400) != (N >= 400), iso3]) {
  z <- c19[k]
  kaydet(paste0("B3.probability.", k, ".2021ed"), z$p21, 2, "approximate probability of 40% or more in 2019")
  kaydet(paste0("B3.probability.", k, ".2025ed"), z$p25, 2, "approximate probability of 40% or more in 2019")
  kaydet(paste0("B3.country.", k, ".2021ed.2019"), z$O / 10, 1, "%")
  kaydet_ga(paste0("B3.country.", k, ".2021ed.2019.ui"), z$o_lo / 10, z$o_hi / 10, 1, "%", "95% uncertainty interval")
  kaydet(paste0("B3.country.", k, ".2025ed.2019"), z$N / 10, 1, "%")
  kaydet_ga(paste0("B3.country.", k, ".2025ed.2019.ui"), z$n_lo / 10, z$n_hi / 10, 1, "%", "95% uncertainty interval")
  kaydet(paste0("B3.country.", k, ".2025ed.2023"), z$L / 10, 1, "%")
  kaydet_ga(paste0("B3.country.", k, ".2025ed.2023.ui"), z$l_lo / 10, z$l_hi / 10, 1, "%", "95% uncertainty interval")
}
c19[, atlama := (p21 >= 0.8 & p25 <= 0.2) | (p21 <= 0.2 & p25 >= 0.8)]
kaydet("B3.probability_0_8_to_0_2.n", c19[, sum(atlama)], 0, "countries")

gecis <- function(d, esik) {
  u <- (d$N >= esik) - (d$O >= esik)
  v <- (d$L >= esik) - (d$N >= esik)
  a <- sum(u != 0 & v == 0)
  b <- sum(u == 0 & v != 0)
  list(rev = sum(u != 0), rev_down = sum(u < 0), rev_up = sum(u > 0), time = sum(v != 0), time_down = sum(v < 0), time_up = sum(v > 0),
       only_rev = a, only_time = b, both = sum(u != 0 & v != 0), neither = sum(u == 0 & v == 0),
       p_mcnemar = if (a + b > 0) binom.test(a, a + b, 0.5)$p.value else NA_real_,
       p_isaret = isaret_p(abs(u) - abs(v), d$region))
}
B3 <- list(e40 = gecis(c19, 400), e20 = gecis(c19, 200))
for (e in c("40", "20")) {
  z <- B3[[paste0("e", e)]]
  kaydet(paste0("B3.revision_cross", e, ".n"), z$rev, 0, "countries")
  kaydet(paste0("B3.revision_cross", e, ".down.n"), z$rev_down, 0, "countries")
  kaydet(paste0("B3.revision_cross", e, ".up.n"), z$rev_up, 0, "countries")
  kaydet(paste0("B3.time_cross", e, ".n"), z$time, 0, "countries")
  kaydet(paste0("B3.time_cross", e, ".down.n"), z$time_down, 0, "countries")
  kaydet(paste0("B3.time_cross", e, ".up.n"), z$time_up, 0, "countries")
  kaydet(paste0("B3.only_revision_cross", e, ".n"), z$only_rev, 0, "countries")
  kaydet(paste0("B3.only_time_cross", e, ".n"), z$only_time, 0, "countries")
  kaydet(paste0("B3.both_cross", e, ".n"), z$both, 0, "countries")
  kaydet(paste0("B3.neither_cross", e, ".n"), z$neither, 0, "countries")
}

h3 <- merge(cift_hepsi[primary == TRUE & status == "p", .(iso3, region, year, rp = abs(R))],
            cift_hepsi[primary == TRUE & status == "n", .(iso3, year, rn = abs(R))], by = c("iso3", "year"))
stopifnot(nrow(h3) == 3860)
H3 <- with(h3, cift_model(rp / 10, rn / 10, iso3, region))
kaydet_model("S8.H3", H3)
holm_ulke <- p.adjust(c(B3$e40$p_mcnemar, H3$p_ulke), "holm")
holm_bolge <- p.adjust(c(B3$e40$p_isaret, H3$p_isaret), "holm")
kaydet("B3.H2.p_mcnemar_exact", B3$e40$p_mcnemar, 3, "p value", "Two-sided")
kaydet("B3.H2.p_region_sign_patterns", B3$e40$p_isaret, 3, "p value")
kaydet("B3.H2.p_mcnemar_exact.holm", holm_ulke[1], 3, "p value", "Holm adjustment across H2 and H3")
kaydet("B3.H2.p_region_sign_patterns.holm", holm_bolge[1], 3, "p value", "Holm adjustment across H2 and H3")
kaydet("S8.H3.p_country.holm", holm_ulke[2], 3, "p value", "Holm adjustment across H2 and H3")
kaydet("S8.H3.p_region_sign_patterns.holm", holm_bolge[2], 3, "p value", "Holm adjustment across H2 and H3")

kaydet("B3.ui_not_overlapping_2019.n", c19[, sum(o_hi < n_lo | n_hi < o_lo)], 0, "countries")
kaydet("B3.new_value_outside_old_ui.n", c19[, sum(N < o_lo | N > o_hi)], 0, "countries")
SINIF12 <- c19[(O >= 400) != (N >= 400)]
SINIF12[, yon := ifelse(N < O, "down", "up")]
setorder(SINIF12, yon, -O)
kaydet("B3.revision_cross40.both_ui_include_40.n", SINIF12[, sum(o_lo < 400 & o_hi >= 400 & n_lo < 400 & n_hi >= 400)], 0, "countries")
kaydet("B3.revision_cross20.both_ui_include_20.n", c19[(O >= 200) != (N >= 200), sum(o_lo < 200 & o_hi >= 200 & n_lo < 200 & n_hi >= 200)], 0, "countries")
kaydet("B3.revision_cross40.births", SINIF12[, sum(births2019)], 0, "live births, 2019")
kaydet("B3.revision_cross40.births_pct", 100 * SINIF12[, sum(births2019)] / c19[, sum(births2019)], 1, "% of live births, 2019")

UC10 <- c19[order(-abs(R), iso3)][1:10]
for (i in seq_len(10)) {
  kaydet(sprintf("B1.largest_revision.%02d.country", i), UC10$country[i], 0, "country")
  kaydet(sprintf("B1.largest_revision.%02d.value", i), UC10$R[i] / 10, 1, PP)
}
tr <- c19["TUR"]
kaydet("B1.Turkiye.2021ed.2019", tr$O / 10, 1, "%")
kaydet_ga("B1.Turkiye.2021ed.2019.ui", tr$o_lo / 10, tr$o_hi / 10, 1, "%", "95% uncertainty interval")
kaydet("B1.Turkiye.2025ed.2019", tr$N / 10, 1, "%")
kaydet_ga("B1.Turkiye.2025ed.2019.ui", tr$n_lo / 10, tr$n_hi / 10, 1, "%", "95% uncertainty interval")
kaydet("B1.Turkiye.2025ed.2023", tr$L / 10, 1, "%")
kaydet_ga("B1.Turkiye.2025ed.2023.ui", tr$l_lo / 10, tr$l_hi / 10, 1, "%", "95% uncertainty interval")
kaydet("B1.Turkiye.revision", tr$R / 10, 1, PP)
kaydet("B1.Turkiye.mixed_change", tr$G / 10, 1, PP)
kaydet("B1.Turkiye.same_change", tr$T / 10, 1, PP)

uc_liste <- union(SINIF12$iso3, UC10$iso3)
seri <- iki[status == "p" & iso3 %in% uc_liste, .(iso3, country, year, est21 = o / 10, lo21 = o_lo / 10, hi21 = o_hi / 10,
                                                  est25 = n / 10, lo25 = n_lo / 10, hi25 = n_hi / 10)]
fwrite(seri, file.path(DEN, "uc_ulkeler_seri.csv"))
UC_DESEN <- iki[status == "p" & iso3 %in% uc_liste & year <= 2019, {
  r <- (n - o) / 10
  .(rev2000 = r[year == 2000], rev2010 = r[year == 2010], rev2019 = r[year == 2019], rev_min = min(r), rev_max = max(r),
    ayni_isaret_yil = sum(sign(r) == sign(r[year == 2019])), ortalama = mean(r))
}, by = .(iso3, country)]
UC_DESEN[, `:=`(sinif_degisti = iso3 %in% SINIF12$iso3, ilk10 = iso3 %in% UC10$iso3)]
fwrite(UC_DESEN, file.path(DEN, "uc_ulkeler_desen.csv"))
