Sys.setenv(LANG = "en")
suppressPackageStartupMessages({
  library(data.table)
  library(parallel)
})
setDTthreads(1)
RNGkind("L'Ecuyer-CMRG")
set.seed(20261227)
CEKIRDEK <- 14L

for (k in parse("Codes/R/panel_tanilari.R", encoding = "UTF-8"))
  if (is.call(k) && identical(k[[1]], as.name("<-")) && is.name(k[[2]]) && as.character(k[[2]]) %in% c("CIPS_SINIR", "CIPS_TABLO", "cips_kritik", "cips")) eval(k)

cift <- as.data.table(readRDS("R_Data ve Python Data/turetilmis/ciftler.rds"))[status == "p" & primary == TRUE]
setorder(cift, iso3, year)
N <- uniqueN(cift$iso3)
YIL <- uniqueN(cift$year)
stopifnot(N == 193, YIL == 20, nrow(cift) == N * YIL)
seri <- lapply(c(mixed = "mix", same = "new", difference = "dif"), function(s) matrix(cift[[s]] / 10, YIL))
yaz <- function(...) cat(sprintf(...), "\n", sep = "")

yaz("1. CD with the signs of the countries drawn at random, 20000 draws")
for (k in names(seri)) {
  r <- cor(seri[[k]])
  olcek <- sqrt(2 * YIL / (N * (N - 1)))
  cd <- olcek * sum(r[lower.tri(r)])
  isaret <- matrix(sample(c(-1, 1), N * 20000, TRUE), N)
  y <- olcek * (colSums(isaret * (r %*% isaret)) - N) / 2
  yaz("%s: CD %.1f, standard deviation of the draws %.2f, P %.4f", k, cd, sd(y), (1 + sum(abs(y) >= abs(cd))) / 20001)
}
bolge <- cift[, region[1], by = iso3]$V1
ayni <- outer(bolge, bolge, "==")
for (k in names(seri)) {
  r <- cor(seri[[k]])
  yaz("%s: mean correlation within regions %.2f, between regions %.2f", k, mean(r[lower.tri(r) & ayni]), mean(r[lower.tri(r) & !ayni]))
}

yaz("2. Critical values of the truncated CIPS statistic at the 5%% level, 3000 draws")
for (tur in names(CIPS_SINIR)) for (g in 0:2) {
  s <- unlist(mclapply(seq_len(3000), function(b) cips(apply(matrix(rnorm(YIL * N), YIL) + rnorm(YIL) %o% runif(N, 0, 2), 2, cumsum), tur, g)$istatistik, mc.cores = CEKIRDEK))
  yaz("%s, lags %d: simulation %.2f, table %.2f", tur, g, quantile(s, 0.05), cips_kritik(tur, N, YIL - 1 - g)[2])
}

d <- seri$difference
yil <- rowMeans(d)
yaz("3. Yearly mean of the within-pair difference: %.2f in the first and %.2f in the last start year, increases in %d of %d steps, correlation of successive years %.3f",
    yil[1], yil[YIL], sum(diff(yil) > 0), YIL - 1, cor(yil[-1], yil[-YIL]))
ss <- c(ulke = sd(colMeans(d)), yil = sd(yil), artik = sd(d - outer(yil, colMeans(d), "+") + mean(d)))
dk <- function(h, gecikme) {
  g <- vapply(0:gecikme, function(l) sum(h[(1 + l):YIL] * h[1:(YIL - l)]), 0)
  YIL / (YIL - 1) * (g[1] + 2 * sum((1 - seq_len(gecikme) / (gecikme + 1)) * g[-1]))
}
yaz("4. Coverage of the 95%% intervals in 193 simulated countries and 20 start years, 6000 draws")
for (rho in c(0, 0.5, 0.9, 0.95)) {
  k <- do.call(rbind, mclapply(seq_len(6000), function(b) {
    f <- as.numeric(stats::filter(sqrt(1 - rho^2) * rnorm(YIL), rho, "recursive", init = rnorm(1)))
    x <- f * ss[["yil"]] + rep(1, YIL) %o% rnorm(N, 0, ss[["ulke"]]) + matrix(rnorm(YIL * N, 0, ss[["artik"]]), YIL)
    e <- x - mean(x)
    h <- rowSums(e)
    v <- c(YIL / (YIL - 1) * (sum(colSums(e)^2) + sum(h^2) - sum(e^2)), dk(h, 4), dk(h, 6))
    abs(mean(x)) <= qt(0.975, YIL - 1) * sqrt(pmax(v, 0)) / (N * YIL)
  }, mc.cores = CEKIRDEK))
  yaz("correlation of successive years %.2f: country and start-year clusters %.0f%%, Driscoll-Kraay with 4 lags %.0f%%, with 6 lags %.0f%%", rho, 100 * mean(k[, 1]), 100 * mean(k[, 2]), 100 * mean(k[, 3]))
}
