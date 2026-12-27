A0 <- with(cp, cift_model(mix / 10, new / 10, iso3, region))
kaydet_model("A0", A0)
kaydet("A0.ratio", A0$m1 / A0$m0, 2, "ratio of means")
kaydet("A0.mde_country", A0$mde_ulke, 2, "percentage points", "80% power, two-sided 5% level, t distribution with 192 degrees of freedom")
kaydet("A0.mde_region", A0$mde_bolge, 2, "percentage points", "80% power, two-sided 5% level, t distribution with 5 degrees of freedom")

ULKE <- sort(unique(cp$iso3))
set.seed(TOHUM)
AGIRLIK <- matrix(0L, B_ULKE, length(ULKE))
for (b in seq_len(B_ULKE)) AGIRLIK[b, ] <- tabulate(sample.int(length(ULKE), replace = TRUE), length(ULKE))
stopifnot(all(rowSums(AGIRLIK) == length(ULKE)))

ulke_top <- cp[, .(mix = mean(mix) / 10, new = mean(new) / 10, dif = mean(dif) / 10, absR = mean(abs(R)) / 10, region = region[1]), keyby = iso3]
stopifnot(identical(ulke_top$iso3, ULKE))
oran_b <- as.numeric(AGIRLIK %*% ulke_top$mix) / as.numeric(AGIRLIK %*% ulke_top$new)
oran_ga <- quantile(oran_b, c(0.025, 0.975), type = 7, names = FALSE)
kaydet_ga("A0.ratio.ci_country_bootstrap", oran_ga[1], oran_ga[2], 2, "ratio of means")
bolge_cik <- rbindlist(lapply(BOLGELER, function(r) {
  x <- cp[region != r]
  data.table(region = r, beta = x[, mean(dif)] / 10, ratio = x[, sum(mix) / sum(new)])
}))
kaydet("A0.ratio.leave_one_region_out.min", min(bolge_cik$ratio), 2, "ratio of means")
kaydet("A0.ratio.leave_one_region_out.max", max(bolge_cik$ratio), 2, "ratio of means")
kaydet("A0.countries_mixed_smaller.n", ulke_top[, sum(mix < new)], 0, "countries")
kaydet("A0.countries_mixed_larger.n", ulke_top[, sum(mix > new)], 0, "countries")

ortak <- cp[!is.na(P)]
A1_mix <- with(ortak, cift_model(mix / 10, new / 10, iso3, region))
A1_old <- with(ortak, cift_model(old / 10, new / 10, iso3, region))
kaydet_model("A1.mixed_vs_2025", A1_mix)
kaydet_model("A1.within2021_vs_2025", A1_old)
with(cp, kaydet_cr2("A0", (mix - new) / 10, region))
with(ortak, kaydet_cr2("A1.mixed_vs_2025", (mix - new) / 10, region))
with(ortak, kaydet_cr2("A1.within2021_vs_2025", (old - new) / 10, region))

ulke_yil <- function(sutun) {
  m <- as.matrix(dcast(cp, iso3 ~ year, value.var = sutun)[, -1])
  stopifnot(nrow(m) == length(ULKE))
  m / 10
}
yil_ozet <- function(sutun) {
  m <- ulke_yil(sutun)
  var <- colSums(is.na(m)) == 0
  r <- data.table(year = as.integer(colnames(m)), mean = colMeans(m), lo = NA_real_, hi = NA_real_)
  bt <- AGIRLIK %*% m[, var] / length(ULKE)
  q <- apply(bt, 2, quantile, c(0.025, 0.975), type = 7, names = FALSE)
  r[var, `:=`(lo = q[1, ], hi = q[2, ])]
  r
}
A2 <- rbind(cbind(calc = "mixed", yil_ozet("mix")), cbind(calc = "within2025", yil_ozet("new")),
            cbind(calc = "within2021", yil_ozet("old")), cbind(calc = "difference", yil_ozet("dif")))
stopifnot(A2[calc == "within2021" & year <= 2015, !anyNA(mean)], A2[calc == "within2021" & year > 2015, all(is.na(mean))])
A2_model <- rbindlist(lapply(2000:2019, function(y) {
  z <- cp[year == y]
  m <- with(z, cift_model(mix / 10, new / 10, iso3, region))
  data.table(year = y, lo_r = m$ga_bolge[1], hi_r = m$ga_bolge[2], up = m$art, down = m$aza, equal = m$esit)
}))
for (y in 2000:2019) {
  for (k in c("mixed", "within2025", "within2021", "difference")) {
    z <- A2[calc == k & year == y]
    if (is.na(z$mean)) next
    kaydet(sprintf("A2.%d.%s", y, k), z$mean, 2, "percentage points")
    kaydet_ga(sprintf("A2.%d.%s.ci_country_bootstrap", y, k), z$lo, z$hi, 2, "percentage points")
  }
  z <- A2_model[year == y]
  kaydet_ga(sprintf("A2.%d.difference.ci_region", y), z$lo_r, z$hi_r, 2, "percentage points")
  kaydet(sprintf("A2.%d.larger.n", y), z$up, 0, "countries")
  kaydet(sprintf("A2.%d.equal.n", y), z$equal, 0, "countries")
  kaydet(sprintf("A2.%d.smaller.n", y), z$down, 0, "countries")
}
kaydet("A2.difference.min", A2[calc == "difference", min(mean)], 2, "percentage points")
kaydet("A2.difference.min.year", A2[calc == "difference", year[which.min(mean)]], 0, "start year")
kaydet("A2.difference.max", A2[calc == "difference", max(mean)], 2, "percentage points")
kaydet("A2.difference.max.year", A2[calc == "difference", year[which.max(mean)]], 0, "start year")

cp[, zorunlu := abs(R) > 2 * abs(T)]
stopifnot(cp[zorunlu == TRUE, all(dif > 0)])
cp[, `:=`(pay_boyut = pmax(abs(R) - abs(T), 0L), pay_yon = sign(R) * sign(T) * pmin(abs(R), abs(T)))]
stopifnot(cp[, all(pay_boyut + pay_yon == dif)])
kaydet("A0.arithmetic.size_part", cp[, mean(pay_boyut)] / 10, 2, "percentage points", "Part of the mean difference that depends only on the sizes of the revision and the same-edition change")
kaydet("A0.arithmetic.direction_part", cp[, mean(pay_yon)] / 10, 2, "percentage points", "Part of the mean difference that depends on whether revision and same-edition change have the same direction")
kaydet("A0.arithmetic.reversed_revisions.mean", cp[, mean(abs(T - R) - abs(T))] / 10, 2, "percentage points", "Mean difference when the sign of every revision is reversed")
kaydet("A0.arithmetic.guaranteed.share_of_difference", 100 * cp[zorunlu == TRUE, sum(dif)] / cp[, sum(dif)], 1, "%")
ARIT <- rbind(cp[, .(kosul = if (zorunlu[1]) "met" else "not", pairs = .N, share = .N / nrow(cp), mean = mean(dif) / 10,
                     median = median(dif) / 10, up = sum(dif > 0), down = sum(dif < 0), equal = sum(dif == 0)), by = zorunlu][order(-zorunlu), -1],
              cp[, .(kosul = "all", pairs = .N, share = 1, mean = mean(dif) / 10, median = median(dif) / 10,
                     up = sum(dif > 0), down = sum(dif < 0), equal = sum(dif == 0))])
kaydet("A0.arithmetic.guaranteed.n", ARIT[kosul == "met", pairs], 0, "pairs", "Absolute revision more than twice the absolute same-edition change")
kaydet("A0.arithmetic.guaranteed.pct", 100 * ARIT[kosul == "met", share], 1, "%")
kaydet("A0.arithmetic.guaranteed.mean", ARIT[kosul == "met", mean], 2, "percentage points")
kaydet("A0.arithmetic.other.n", ARIT[kosul == "not", pairs], 0, "pairs")
kaydet("A0.arithmetic.other.mean", ARIT[kosul == "not", mean], 2, "percentage points")
kaydet("A0.arithmetic.other.median", ARIT[kosul == "not", median], 1, "percentage points")
kaydet("A0.arithmetic.other.pct", 100 * ARIT[kosul == "not", share], 1, "%")
kaydet("A0.arithmetic.guaranteed.median", ARIT[kosul == "met", median], 1, "percentage points")
for (k in list(c("guaranteed", "met"), c("other", "not"))) {
  z <- ARIT[kosul == k[2]]
  kaydet(paste0("A0.arithmetic.", k[1], ".larger.n"), z$up, 0, "pairs")
  kaydet(paste0("A0.arithmetic.", k[1], ".equal.n"), z$equal, 0, "pairs")
  kaydet(paste0("A0.arithmetic.", k[1], ".smaller.n"), z$down, 0, "pairs")
}
