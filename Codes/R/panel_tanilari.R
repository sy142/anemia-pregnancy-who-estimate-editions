P_SERI <- c(mixed = "mix", same = "new", difference = "dif")
P_T <- uniqueN(cp$year)
stopifnot(P_T == 20, cp[, .N, by = iso3][, all(N == P_T)], cp[, all(year == 2000:2019), by = iso3][, all(V1)])
genis <- lapply(P_SERI, function(s) t(ulke_yil(s)))
stopifnot(all(vapply(genis, function(m) nrow(m) == P_T && ncol(m) == 193 && all(apply(m, 2, sd) > 0), NA)))
panel <- plm::pdata.frame(as.data.frame(cp[, .(iso3, year, mix = mix / 10, new = new / 10, dif = dif / 10)]), index = c("iso3", "year"))

PA <- rbindlist(lapply(names(P_SERI), function(k) {
  x <- panel[[P_SERI[[k]]]]
  r <- cor(genis[[k]])
  r <- r[lower.tri(r)]
  paket <- plm::pcdtest(x, test = "cd")
  z <- data.table(series = k, N = ncol(genis[[k]]), T = P_T, cd = sqrt(P_T / length(r)) * sum(r), cd_package = paket$statistic[[1]], p = paket$p.value[[1]],
                  rho = mean(r), abs_rho = mean(abs(r)))
  stopifnot(abs(z$rho - plm::pcdtest(x, test = "rho")$statistic) < 1e-10, abs(z$abs_rho - plm::pcdtest(x, test = "absrho")$statistic) < 1e-10)
  z
}))
stopifnot(PA[, all(p < 0.05)])

CIPS_SINIR <- list(intercept = c(-6.19, 2.61), trend = c(-6.42, 1.70))
CIPS_TABLO <- list(
  intercept = array(-c(2.19, 2.16, 2.18, 2.14, 2.07, 2.04, 2.07, 2.04, 2.00, 1.98, 2.00, 1.99), c(2, 2, 3)),
  trend = array(-c(2.74, 2.70, 2.70, 2.65, 2.59, 2.57, 2.57, 2.55, 2.51, 2.50, 2.51, 2.49), c(2, 2, 3)))
cips_kritik <- function(tur, n, t) {
  a <- (n - 100) / 100
  b <- (t - 15) / 5
  stopifnot(a >= 0, a <= 1, b >= 0, b <= 1)
  apply(CIPS_TABLO[[tur]], 3, function(m) sum(outer(c(1 - a, a), c(1 - b, b)) * m))
}
cips <- function(m, tur, gecikme) {
  fark <- diff(m)
  s <- (gecikme + 2):nrow(m)
  ort <- rowMeans(m)
  ofark <- diff(ort)
  orta <- cbind(1, if (tur == "trend") s, ort[s - 1], ofark[s - 1], if (gecikme > 0) sapply(seq_len(gecikme), function(j) ofark[s - 1 - j]))
  t_deger <- vapply(seq_len(ncol(m)), function(i) {
    x <- cbind(m[s - 1, i], orta, if (gecikme > 0) sapply(seq_len(gecikme), function(j) fark[s - 1 - j, i]))
    k <- lm.fit(x, fark[s - 1, i])
    stopifnot(k$rank == ncol(x))
    k$coefficients[[1]] / sqrt(sum(k$residuals^2) / k$df.residual * chol2inv(qr.R(k$qr))[1, 1])
  }, 0)
  w <- CIPS_SINIR[[tur]]
  list(istatistik = mean(pmin(pmax(t_deger, w[1]), w[2])), T = length(s), kirpilan = sum(t_deger < w[1] | t_deger > w[2]))
}
PB <- rbindlist(lapply(names(P_SERI), function(k) rbindlist(lapply(c("intercept", "trend"), function(tur) rbindlist(lapply(0:2, function(g) {
  z <- cips(genis[[k]], tur, g)
  kr <- cips_kritik(tur, ncol(genis[[k]]), z$T)
  if (g > 0) {
    paket <- suppressWarnings(plm::cipstest(panel[[P_SERI[[k]]]], lags = g, type = if (tur == "trend") "trend" else "drift", model = "cmg", truncated = TRUE))
    stopifnot(abs(paket$statistic - z$istatistik) < 1e-8)
  }
  data.table(series = k, terms = tur, lags = g, N = ncol(genis[[k]]), T = z$T, cips = z$istatistik, cv1 = kr[1], cv5 = kr[2], cv10 = kr[3], truncated = z$kirpilan,
             p = c("<0.01", "0.01\u20130.05", "0.05\u20130.10", ">0.10")[findInterval(z$istatistik, kr) + 1], rejected = z$istatistik < kr[2])
}))))))

u <- cp[, .(iso3, region, year, d = dif / 10)]
u[, e := d - mean(d), by = iso3]
u[, e1 := shift(e), by = iso3]
wd <- feols(e ~ e1, u[!is.na(e1)], cluster = ~iso3, ssc = KUCUK, notes = FALSE)
PC <- data.table(N = 193, T = P_T - 1, coefficient = coef(wd)[["e1"]], null = -1 / (P_T - 1), se = se(wd)[["e1"]])
PC[, t := (coefficient - null) / se]
PC[, p := 2 * pt(-abs(t), N - 1)]
wd_el <- u[!is.na(e1), .(x = e1 - mean(e1), r = resid(wd), iso3)]
stopifnot(abs(PC$se - sqrt(193 / 192 * wd_el[, sum(x * r), by = iso3][, sum(V1^2)]) / wd_el[, sum(x^2)]) < 1e-8)

dk_sh <- function(gecikme) {
  h <- u[, sum(d - A0$b), keyby = year]$V1
  g <- vapply(0:gecikme, function(l) sum(h[(1 + l):P_T] * h[1:(P_T - l)]), 0)
  sqrt(P_T / (P_T - 1) * (g[1] + 2 * sum((1 - seq_len(gecikme) / (gecikme + 1)) * g[-1]))) / nrow(u)
}
PD_model <- list(country = feols(d ~ 1, u, cluster = ~iso3, ssc = KUCUK), region = feols(d ~ 1, u, cluster = ~region, ssc = KUCUK),
                 country_year = feols(d ~ 1, u, cluster = ~iso3 + year, ssc = KUCUK),
                 dk4 = feols(d ~ 1, u, vcov = vcov_DK(time = ~year, lag = 4, ssc = KUCUK)), dk6 = feols(d ~ 1, u, vcov = vcov_DK(time = ~year, lag = 6, ssc = KUCUK)))
PD <- rbindlist(lapply(names(PD_model), function(k) {
  s <- se(PD_model[[k]])[[1]]
  sd <- c(country = 192, region = 5, country_year = P_T - 1, dk4 = P_T - 1, dk6 = P_T - 1)[[k]]
  data.table(variance = k, N = 193, T = P_T, beta = coef(PD_model[[k]])[[1]], se = s, df = sd, lo = A0$b - qt(0.975, sd) * s, hi = A0$b + qt(0.975, sd) * s, p = 2 * pt(-abs(A0$b / s), sd))
}))
iki_yonlu <- sqrt(P_T / (P_T - 1) * (u[, sum(d - A0$b), by = iso3][, sum(V1^2)] + u[, sum(d - A0$b), by = year][, sum(V1^2)] - u[, sum((d - A0$b)^2)])) / nrow(u)
stopifnot(PD[, all(abs(beta - A0$b) < 1e-10)], abs(PD[variance == "country", se] - A0$se_ulke) < 1e-8, abs(PD[variance == "region", se] - A0$se_bolge) < 1e-8,
          abs(PD[variance == "country_year", se] - iki_yonlu) < 1e-8,
          abs(PD[variance == "dk4", se] - dk_sh(4)) < 1e-8, abs(PD[variance == "dk6", se] - dk_sh(6)) < 1e-8)

for (i in seq_len(nrow(PA))) {
  z <- PA[i]
  on <- paste0("P.A.", z$series)
  kaydet(paste0(on, ".cd"), z$cd, 1, "Pesaran CD statistic")
  kaydet(paste0(on, ".cd.formula_minus_package"), z$cd - z$cd_package, 6, "difference")
  kaydet(paste0(on, ".p"), z$p, 3, "p value")
  kaydet(paste0(on, ".mean_correlation"), z$rho, 2, "correlation", "Mean of the 18,528 pairwise correlations between countries")
  kaydet(paste0(on, ".mean_absolute_correlation"), z$abs_rho, 2, "correlation", "Mean of the absolute pairwise correlations between countries")
}
for (i in seq_len(nrow(PB))) {
  z <- PB[i]
  on <- sprintf("P.B.%s.%s.lag%d", z$series, z$terms, z$lags)
  kaydet(paste0(on, ".cips"), z$cips, 2, "truncated CIPS statistic")
  kaydet(paste0(on, ".critical_5pct"), z$cv5, 2, "critical value")
  kaydet(paste0(on, ".p_bound"), z$p)
  kaydet(paste0(on, ".years"), z$T, 0, "years per country")
}
kaydet("P.B.truncated.max.n", max(PB$truncated), 0, "countries", "Largest number of countries whose statistic was set to a limit in one specification")
kaydet("P.B.rejected.n", PB[, sum(rejected)], 0, "specifications", "Specifications out of 18 in which a unit root in all countries is rejected at the 5% level")
for (k in names(P_SERI)) kaydet(paste0("P.B.", k, ".rejected.n"), PB[series == k, sum(rejected)], 0, "specifications", "Out of 6 specifications")
kaydet("P.C.coefficient", PC$coefficient, 3, "regression coefficient")
kaydet("P.C.null_value", PC$null, 3, "regression coefficient")
kaydet("P.C.se", PC$se, 3, "regression coefficient")
kaydet("P.C.t", PC$t, 1, "t statistic")
kaydet("P.C.p", PC$p, 3, "p value")
for (i in seq_len(nrow(PD))) {
  z <- PD[i]
  on <- paste0("P.D.", z$variance)
  kaydet(paste0(on, ".se"), z$se, 4, PP)
  kaydet(paste0(on, ".df"), z$df, 0, "degrees of freedom")
  kaydet_ga(paste0(on, ".ci"), z$lo, z$hi, 2, PP)
  kaydet(paste0(on, ".p"), z$p, 3, "p value")
}
