izgara <- as.matrix(expand.grid(o = c(-0.5, 0, 0.5), n = c(-0.5, 0, 0.5), l = c(-0.5, 0, 0.5)))
s1 <- sapply(seq_len(nrow(izgara)), function(k) c19[, abs((N + izgara[k, "n"]) - (O + izgara[k, "o"])) - abs((L + izgara[k, "l"]) - (N + izgara[k, "n"]))])
kaydet_ga("S1.H1.rounding", sum(apply(s1, 1, min) > 1e-9), sum(apply(s1, 1, max) > 1e-9), 0, "countries", "Each published value varies by up to 0.05 points, the shared value moves once")

kaydet("S3.beta.min", min(bolge_cik$beta), 2, PP)
kaydet("S3.beta.max", max(bolge_cik$beta), 2, PP)
kaydet("S3.beta.min.region", bolge_cik[which.min(beta), region], 0, "region left out")
kaydet("S3.beta.max.region", bolge_cik[which.max(beta), region], 0, "region left out")

S4 <- rbindlist(lapply(0:3, function(f) {
  m <- with(cp[(year - 2000L) %% 4L == f], cift_model(mix / 10, new / 10, iso3, region))
  data.table(first = 2000L + f, beta = m$b)
}))
for (i in seq_len(nrow(S4))) kaydet(sprintf("S4.beta.first_start_%d", S4$first[i]), S4$beta[i], 2, PP)
kaydet("S4.beta.min", min(S4$beta), 2, PP)
kaydet("S4.beta.max", max(S4$beta), 2, PP)

S5 <- with(cp, cift_model(mix / 10, new / 10, iso3, region, w = births2019))
kaydet("S5.beta_birth_weighted", S5$b, 2, PP)
kaydet("S5.mean_mixed_birth_weighted", S5$m1, 2, PP)
kaydet("S5.mean_same_birth_weighted", S5$m0, 2, PP)
kaydet_ga("S5.beta_birth_weighted.ci_country", S5$ga_ulke[1], S5$ga_ulke[2], 2, PP)
kaydet_ga("S5.beta_birth_weighted.ci_region", S5$ga_bolge[1], S5$ga_bolge[2], 2, PP)
kaydet("S5.start2019.beta_birth_weighted", c19[, sum(births2019 * dif) / sum(births2019)] / 10, 2, PP)

n25 <- dcast(iki[status == "p" & primary == TRUE], iso3 ~ year, value.var = "n")
o21 <- dcast(iki[status == "p" & primary == TRUE & year <= 2019], iso3 ~ year, value.var = "o")
stopifnot(identical(n25$iso3, c19$iso3), identical(o21$iso3, c19$iso3))
S6 <- rbindlist(lapply(c(1, 4, 8, 12), function(h) {
  t <- abs(n25[["2019"]] - n25[[as.character(2019 - h)]])
  r <- abs(c19$R)
  data.table(sure = h, larger = sum(r > t), equal = sum(r == t), smaller = sum(r < t))
}))
for (i in seq_len(nrow(S6))) {
  kaydet(sprintf("S6.H1.years_%d.n", S6$sure[i]), S6$larger[i], 0, "countries", "2019 revision against the change up to 2019 within the 2025 edition")
  kaydet(sprintf("S6.H1.years_%d.equal.n", S6$sure[i]), S6$equal[i], 0, "countries")
  kaydet(sprintf("S6.H1.years_%d.smaller.n", S6$sure[i]), S6$smaller[i], 0, "countries")
}

egim <- abs((n25[["2019"]] - n25[["2015"]]) - (o21[["2019"]] - o21[["2015"]]))
kaydet("S7.revision_of_change_larger.n", sum(egim > abs(c19$T)), 0, "countries", "Absolute revision of the 2015\u20132019 change against the absolute 2019\u20132023 change")
kaydet("S7.revision_of_change_equal.n", sum(egim == abs(c19$T)), 0, "countries")
kaydet("S7.revision_of_change_smaller.n", sum(egim < abs(c19$T)), 0, "countries")
kaydet("S7.shift.share_of_squares", 100 * cp[, .(k = .N * mean(R)^2), by = iso3][, sum(k)] / cp[, sum(R^2)], 1, "%", "Share of the sum of squares of all revisions that comes from the mean revision of each country")
kaydet("S7.revision_of_change.abs_median", median(egim) / 10, 1, PP)

psep <- cift_hepsi[status == "p"]
S9 <- psep[, .(beta = mean(dif) / 10, countries = uniqueN(iso3))]
kaydet("S9.H1.larger.n", psep[year == 2019, sum(abs(R) > abs(T))], 0, "countries")
kaydet("S9.countries", S9$countries, 0, "countries")
kaydet("S9.beta", S9$beta, 2, PP)

eslesme_en_cok <- function(r, t) {
  r <- sort(r)
  t <- sort(t)
  j <- 1L
  for (x in r) if (x > t[j]) j <- j + 1L
  j - 1L
}
eslesme_en_az <- function(r, t) {
  r <- sort(r)
  t <- sort(t)
  j <- 1L
  for (x in t) if (x >= r[j]) j <- j + 1L
  length(r) - (j - 1L)
}
en_cok <- eslesme_en_cok(c(abs(c19$R)), c(abs(c19$T), Inf))
en_az <- eslesme_en_az(c(abs(c19$R), Inf), c(abs(c19$T))) - 1L
kaydet("S10.H1.pairing.min", en_az, 0, "countries", "Lowest count over all one-to-one pairings of revisions and changes between countries")
kaydet("S10.H1.pairing.max", en_cok, 0, "countries", "Highest count over all one-to-one pairings of revisions and changes between countries")
kaydet("S10.H1.pairing.mean", sum(outer(abs(c19$R), abs(c19$T), ">")) / nrow(c19), 1, "countries", "Expected count under random pairing")

on_ulke <- ulke_top[order(-absR, iso3)][seq_len(ceiling(0.05 * nrow(ulke_top))), iso3]
S11 <- with(cp[!iso3 %in% on_ulke], cift_model(mix / 10, new / 10, iso3, region))
kaydet("S11.excluded.n", length(on_ulke), 0, "countries", "Largest mean absolute revision over 2000\u20132019")
kaydet("S11.excluded", paste(kod[match(on_ulke, iso3), who_name], collapse = "; "), 0, "countries")
kaydet_model("S11", S11)
