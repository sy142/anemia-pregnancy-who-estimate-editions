suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(fixest)
})

TOHUM <- 20261226L
B_ULKE <- 10000L
setDTthreads(8)
setFixest_nthreads(4)
KUCUK <- ssc(K.adj = FALSE, G.adj = TRUE)

HAM <- file.path("R_Data ve Python Data", "ham_kopya")
TUR <- file.path("R_Data ve Python Data", "turetilmis")
FIG <- file.path("R_Data ve Python Data", "figur_verileri")
TAB <- file.path("Results", "Tables")
EKT <- file.path("Results", "Supplementary")
DEN <- file.path("Results", "denetim")
for (d in c(TUR, FIG, TAB, EKT, DEN)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

ETIKET <- fromJSON("Codes/etiketler.json", simplifyVector = FALSE)
PROFIL <- Sys.getenv("YAZIM_PROFILI", unset = ETIKET$profil)
YAZIM <- ETIKET$profiller[[PROFIL]]
stopifnot(!is.null(YAZIM))

yazim <- function(x) {
  for (k in names(YAZIM$yazim)) x <- gsub(k, YAZIM$yazim[[k]], x, fixed = TRUE)
  x
}
et <- function(...) {
  v <- ETIKET[[c(...)]]
  if (is.null(v)) stop("etiket yok: ", paste(c(...), collapse = "."))
  if (is.list(v)) lapply(v, function(z) if (is.character(z)) yazim(z) else z) else yazim(v)
}

EKSI <- "\u2212"
yuvarla <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
sy <- function(x, d = 0, arti = FALSE) {
  r <- yuvarla(as.numeric(x), d)
  m <- formatC(abs(r), format = "f", digits = d)
  tam <- sub("\\..*$", "", m)
  kes <- ifelse(grepl(".", m, fixed = TRUE), sub("^[^.]*", "", m), "")
  uzun <- nchar(tam) >= 5
  tam[uzun] <- gsub("(?<=\\d)(?=(\\d{3})+$)", YAZIM$binlik, tam[uzun], perl = TRUE)
  on <- ifelse(r < 0, EKSI, ifelse(arti & r > 0, "+", ""))
  ifelse(is.na(x), "", paste0(on, tam, kes))
}
ar <- function(a, b, d = 0) {
  ra <- yuvarla(as.numeric(a), d)
  rb <- yuvarla(as.numeric(b), d)
  ifelse(is.na(a) | is.na(b), "", paste0(sy(a, d), ifelse(ra < 0 | rb < 0, " to ", "\u2013"), sy(b, d)))
}
nk <- function(a, b, c, d = 0) paste0(sy(a, d), " (", ar(b, c, d), ")")
pv <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sy(p, 3)))
yuzde <- function(k, n, d = 1) paste0(sy(k), " (", sy(100 * k / n, d), ")")

SAYILAR <- list()
kaydet <- function(ad, deger, d = 0, birim = "", acik = NULL) {
  if (!is.null(SAYILAR[[ad]])) stop("anahtar iki kez yazildi: ", ad)
  y <- if (is.character(deger) || is.logical(deger)) as.character(deger) else if (birim == "p value") pv(deger) else sy(deger, d)
  z <- list(value = deger, rounded = y, digits = d, unit = birim)
  if (!is.null(acik)) z$note <- acik
  SAYILAR[[ad]] <<- z
  invisible(deger)
}
kaydet_ga <- function(ad, a, b, d = 2, birim = "", acik = NULL) {
  kaydet(paste0(ad, ".low"), a, d, birim, acik)
  kaydet(paste0(ad, ".high"), b, d, birim, acik)
  invisible(NULL)
}

BOLGELER <- c("AFR", "AMR", "SEAR", "EUR", "EMR", "WPR")
DUZEN <- as.matrix(expand.grid(rep(list(c(-1, 1)), length(BOLGELER))))
stopifnot(nrow(DUZEN) == 64)

isaret_p <- function(deger, bolge) {
  s <- tapply(deger, factor(bolge, BOLGELER), sum)
  stopifnot(length(s) == 6, all(!is.na(s)))
  mean(abs(DUZEN %*% as.numeric(s)) >= abs(sum(s)) - 1e-8)
}

cr2_ga <- function(d, kume) {
  n <- length(d)
  b <- mean(d)
  ng <- as.numeric(table(kume))
  duzeltme <- 1 / sqrt(1 - ng / n)
  s <- as.numeric(tapply(d - b, kume, sum)) * duzeltme
  sh <- sqrt(sum(s^2)) / n
  m <- outer(duzeltme, duzeltme) * (diag(ng) - outer(ng, ng) / n)
  oz <- eigen(m, symmetric = TRUE, only.values = TRUE)$values
  sd <- sum(oz)^2 / sum(oz^2)
  list(sh = sh, sd = sd, ga = b + c(-1, 1) * qt(0.975, sd) * sh)
}
kaydet_cr2 <- function(on, d, kume) {
  z <- cr2_ga(d, kume)
  kaydet_ga(paste0(on, ".ci_region_cr2"), z$ga[1], z$ga[2], 2, "percentage points", "Region clusters, CR2 variance, Satterthwaite degrees of freedom")
  kaydet(paste0(on, ".df_region_cr2"), z$sd, 1, "degrees of freedom")
  invisible(z)
}

elle_sh <- function(d, kume) {
  b <- mean(d)
  s <- tapply(d - b, kume, sum)
  k <- length(s)
  sqrt(k / (k - 1) * sum(s^2)) / length(d)
}

cift_model <- function(y1, y0, iso3, region, w = NULL) {
  n <- length(y1)
  u <- data.table(y = c(y1, y0), kural = rep(1:0, each = n), cift = rep(seq_len(n), 2),
                  iso3 = rep(iso3, 2), region = rep(region, 2))
  if (is.null(w)) {
    mi <- feols(y ~ kural | cift, u, cluster = ~iso3, ssc = KUCUK, notes = FALSE)
    mr <- feols(y ~ kural | cift, u, cluster = ~region, ssc = KUCUK, notes = FALSE)
  } else {
    u[, w := rep(w, 2)]
    mi <- feols(y ~ kural | cift, u, weights = ~w, cluster = ~iso3, ssc = KUCUK, notes = FALSE)
    mr <- feols(y ~ kural | cift, u, weights = ~w, cluster = ~region, ssc = KUCUK, notes = FALSE)
  }
  d <- y1 - y0
  ort <- if (is.null(w)) mean(d) else sum(w * d) / sum(w)
  b <- coef(mi)[["kural"]]
  stopifnot(abs(b - ort) < 1e-8)
  ki <- uniqueN(iso3)
  kr <- uniqueN(region)
  si <- se(mi)[["kural"]]
  sr <- se(mr)[["kural"]]
  if (is.null(w)) stopifnot(abs(si - elle_sh(d, iso3)) < 1e-6, abs(sr - elle_sh(d, region)) < 1e-6)
  ti <- qt(0.975, ki - 1)
  tr <- qt(0.975, kr - 1)
  list(n = n, ulke = ki, bolge = kr,
       m1 = if (is.null(w)) mean(y1) else sum(w * y1) / sum(w),
       m0 = if (is.null(w)) mean(y0) else sum(w * y0) / sum(w),
       b = b, std = mean(d) / sqrt(mean(d^2)), medyan = median(d),
       art = sum(d > 0), aza = sum(d < 0), esit = sum(d == 0),
       se_ulke = si, ga_ulke = b + c(-1, 1) * ti * si, p_ulke = 2 * pt(-abs(b / si), ki - 1),
       se_bolge = sr, ga_bolge = b + c(-1, 1) * tr * sr, p_bolge = 2 * pt(-abs(b / sr), kr - 1),
       p_isaret = if (kr == 6 && is.null(w)) isaret_p(d, region) else NA_real_,
       mde_ulke = (ti + qt(0.8, ki - 1)) * si, mde_bolge = (tr + qt(0.8, kr - 1)) * sr)
}

kaydet_model <- function(on, m, d = 2) {
  pp <- "percentage points"
  kaydet(paste0(on, ".pairs"), m$n, 0, "pairs")
  kaydet(paste0(on, ".countries"), m$ulke, 0, "countries")
  kaydet(paste0(on, ".mean_1"), m$m1, d, pp)
  kaydet(paste0(on, ".mean_0"), m$m0, d, pp)
  kaydet(paste0(on, ".beta"), m$b, d, pp)
  kaydet(paste0(on, ".beta_std"), m$std, 3, "ratio", "Mean within-pair difference divided by the square root of the mean squared difference")
  kaydet(paste0(on, ".median_difference"), m$medyan, 1, pp)
  kaydet(paste0(on, ".positive.n"), m$art, 0, "pairs")
  kaydet(paste0(on, ".negative.n"), m$aza, 0, "pairs")
  kaydet(paste0(on, ".zero.n"), m$esit, 0, "pairs")
  kaydet(paste0(on, ".se_country"), m$se_ulke, 4, pp)
  kaydet(paste0(on, ".se_region"), m$se_bolge, 4, pp)
  kaydet_ga(paste0(on, ".ci_country"), m$ga_ulke[1], m$ga_ulke[2], d, pp)
  kaydet_ga(paste0(on, ".ci_region"), m$ga_bolge[1], m$ga_bolge[2], d, pp)
  kaydet(paste0(on, ".p_country"), m$p_ulke, 3, "p value")
  kaydet(paste0(on, ".p_region"), m$p_bolge, 3, "p value")
  if (!is.na(m$p_isaret)) kaydet(paste0(on, ".p_region_sign_patterns"), m$p_isaret, 3, "p value")
  invisible(m)
}

ceyrek <- function(x) as.numeric(quantile(x, c(0.25, 0.5, 0.75), type = 7))
