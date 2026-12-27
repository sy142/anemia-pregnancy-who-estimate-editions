unlink(list.files(TAB, pattern = "\\.(docx|csv)$", full.names = TRUE))
unlink(list.files(EKT, pattern = "\\.(docx|csv)$", full.names = TRUE))
E <- ETIKET$tablolar
st <- function(kod, ad) doldur(yazim(E[[kod]]$satir[[ad]]))
ga <- function(v, d = 2) ar(v[1], v[2], d)
op <- function(p) ifelse(p < 0.005, "<0.01", ifelse(p >= 0.995, ">0.99", sy(p, 2)))

ort_ceyrek <- function(a, b, c) paste0(sy(b, 1), " (", ar(a, c, 1), ")")
grup_ozeti <- function(ad, z) c(ad, sy(z$n), sy(z$asagi), sy(z$yukari), ort_ceyrek(z$r1, z$r2, z$r3), ort_ceyrek(z$t1, z$t2, z$t3), sy(z$buyuk))
t1 <- t(sapply(BOLGELER, function(k) {
  z <- E1[bolme == "region" & grup == k]
  y <- B2_bolge[region == k]
  stopifnot(nrow(z) == 1, z$n == y$countries, z$asagi == y$rev_down, z$yukari == y$rev_up)
  c(grup_ozeti(yazim(ETIKET$bolge[[k]]), z), sy(y$mixed_down), sy(y$same_down))
}))
tum <- B2_bolge[region == "ALL"]
t1 <- rbind(t1, c(yazim(ETIKET$bolge$ALL), sy(tum$countries), sy(tum$rev_down), sy(tum$rev_up), with(B1[measure == "abs_revision"], ort_ceyrek(q1, q2, q3)),
                  with(B1[measure == "within2025"], ort_ceyrek(q1, q2, q3)), sy(SAYILAR$B1.H1.larger.n$value), sy(tum$mixed_down), sy(tum$same_down)))
stopifnot(all(sapply(c(2:4, 7:9), function(j) sum(as.integer(t1[1:6, j])) == as.integer(t1[7, j]))))
tablo_yaz("T1", t1, c(4.4, 1.7, 1.5, 1.3, 2.4, 2.4, 1.7, 1.5, 1.5), TAB, toplam = 7)

t2_seri <- function(k) yazim(E$T2$seri[[k]])
t2 <- rbind(grup_satiri(st("T2", "a"), 7),
            t(sapply(seq_len(nrow(PA)), function(i) with(PA[i], c(t2_seri(series), "", sy(N), sy(T), sy(cd, 1), "", pv(p))))),
            grup_satiri(st("T2", "b"), 7),
            t(sapply(seq_len(nrow(PB)), function(i) with(PB[i], c(t2_seri(series), paste(E$T2$terim[[terms]], E$T2$gecikme[[as.character(lags)]], sep = ", "),
                                                                 sy(N), sy(T), sy(cips, 2), sy(cv5, 2), p)))),
            grup_satiri(st("T2", "c"), 7),
            c(t2_seri("difference"), st("T2", "onceki"), sy(PC$N), sy(PC$T), sy(PC$t, 1), "", pv(PC$p)))
stopifnot(nrow(PA) == 3, nrow(PB) == 18, identical(PB$series, rep(names(E$T2$seri), each = 6)))
tablo_yaz("T2", t2, c(4.67, 3.79, 1.13, 1.13, 1.77, 1.94, 1.57), TAB, punto = 8, sola = 1:2, grup = which(t2[, 3] == ""), bosluk = 1.2, girinti = TRUE,
          dikey = lapply(c(6, 12, 18), function(i) list(i:(i + 5), 1)))

t3_satir <- function(ad, m, kume, sh, aralik, p) c(st("T3", ad), sy(m$m1, 2), sy(m$m0, 2), st("T3", kume), sy(m$b, 2), sy(m$std, 3), sy(sh, 2), sy(m$b / sh, 2), ga(aralik), pv(p))
t3_iki <- function(ad, m) rbind(t3_satir(ad, m, "country", m$se_ulke, m$ga_ulke, m$p_ulke), t3_satir(ad, m, "region", m$se_bolge, m$ga_bolge, m$p_bolge))
stopifnot(sy(A1_mix$m0, 2) == sy(A1_old$m0, 2), A1_mix$n == A1_old$n)
t3 <- rbind(grup_satiri(st("T3", "esas"), 10), t3_iki("mixed", A0),
            t(sapply(c("country_year", "dk4", "dk6"), function(k) with(PD[variance == k], t3_satir("mixed", A0, k, se, c(lo, hi), p)))),
            grup_satiri(st("T3", "ortak"), 10), t3_iki("mixed", A1_mix), t3_iki("within2021", A1_old))
tablo_yaz("T3", t3, c(2.3, 1.7, 1.5, 2.8, 1.1, 1.2, 1.1, 1.1, 2.2, 1.3), TAB, punto = 8, sola = c(1, 4), grup = c(1, 7), girinti = TRUE,
          dikey = list(list(2:6, c(1:3, 5:6)), list(8:9, c(1:2, 5:6)), list(10:11, c(1:2, 5:6)), list(8:11, 3)))

t4_satir <- function(z) {
  kayit <- SAYILAR[[paste0("E1.latest_record.", z$iso3)]]$rounded
  if (kayit == "None") kayit <- yazim(ETIKET$ortak$none)
  s <- cikan_gebe[iso3 == z$iso3]
  cikan <- if (nrow(s) == 0) rep("\u2013", 2) else with(s[.N], c(if (y1 == y2) as.character(y1) else ar(y1, y2), paste0(sy(100 * below110, 1), " (", sy(n), ")")))
  c(ulke_adi(z$country), nk(z$O / 10, z$o_lo / 10, z$o_hi / 10, 1), nk(z$N / 10, z$n_lo / 10, z$n_hi / 10, 1), nk(z$L / 10, z$l_lo / 10, z$l_hi / 10, 1),
    sy(z$p21, 2), sy(z$p25, 2), kayit, cikan)
}
s12 <- c19[SINIF12$iso3][order(N > O, -O)]
asagi <- which(s12$N < s12$O)
yukari <- which(s12$N > s12$O)
t4 <- rbind(grup_satiri(st("T4", "down"), 9), t(sapply(asagi, function(i) t4_satir(s12[i]))),
            grup_satiri(st("T4", "up"), 9), t(sapply(yukari, function(i) t4_satir(s12[i]))))
stopifnot(sum(!t4[, 8] %in% c("", "\u2013")) + 1 == SAYILAR$E2.class_changed.any_removed.n$value, SAYILAR$E2.class_changed.KGZ$value == "both")
tablo_yaz("T4", t4, c(4.4, 3.1, 3.1, 3.1, 1.9, 1.9, 2.4, 2.1, 3), TAB, yatay = TRUE, grup = c(1, length(asagi) + 2), girinti = TRUE)

t5_blok <- function(z, k, gruplar) rbind(grup_satiri(st("T5", k), 7), t(sapply(gruplar, function(g) grup_ozeti(st("T5", paste0(k, ".", g)), z[bolme == k & grup == g]))))
t5 <- rbind(t5_blok(E1, "any_record", c("none", "to2019", "from2020")), t5_blok(E2, "women", E2_GRUP))
for (i in list(2:4, 6:10)) stopifnot(sum(as.integer(t5[i, 2])) == 193, sum(as.integer(t5[i, 7])) == SAYILAR$B1.H1.larger.n$value)
tablo_yaz("T5", t5, c(5.2, 1.7, 1.6, 1.4, 2.8, 2.8, 1.9), TAB, grup = c(1, 5), girinti = TRUE)

g <- E$S1$govde
s1 <- do.call(rbind, lapply(g, function(z) if (length(z) == 1) grup_satiri(st("S1", z[[1]]), 5) else doldur(yazim(unlist(z)))))
tablo_yaz("S1", s1, c(5.6, 6.6, 2.4, 2, 8.6), EKT, yatay = TRUE, sola = c(1, 2, 5), grup = which(lengths(g) == 1))
s2 <- do.call(rbind, lapply(E$S2$govde, function(z) doldur(yazim(unlist(z)))))
tablo_yaz("S2", s2, c(4.8, 9.4, 2.8), EKT, sola = 1:2)

ga_yil <- function(k) A2[calc == k][order(year), ifelse(is.na(mean), "", paste0(sy(mean, 2), " (", ar(lo, hi, 2), ")"))]
s3 <- cbind(as.character(2000:2019), ga_yil("mixed"), ga_yil("within2025"), ga_yil("within2021"), ga_yil("difference"), ar(A2_model$lo_r, A2_model$hi_r, 2),
            sy(A2_model$up), sy(A2_model$equal), sy(A2_model$down))
s3[s3 == ""] <- "\u2013"
tablo_yaz("S3", s3, c(1.5, 3.1, 3.1, 3.1, 3.9, 2.6, 1.5, 1.4, 1.6), EKT, yatay = TRUE)

s4 <- t(sapply(c("met", "not", "all"), function(k) {
  z <- ARIT[kosul == k]
  c(st("S4", k), paste0(sy(z$pairs), " (", sy(100 * z$share, 1), ")"), sy(z$mean, 2), sy(z$median, 1), sy(z$up), sy(z$equal), sy(z$down))
}))
tablo_yaz("S4", s4, c(5.6, 2.8, 1.7, 1.7, 1.7, 1.7, 1.8), EKT)

s5d <- t(sapply(c("mixed", "within2025", "difference", "abs_revision"), function(k) {
  z <- B1[measure == k]
  c(st("S5", k), sy(z$mean, 2), sy(z$q2, 1), ar(z$q1, z$q3, 1), sy(z$max, 1))
}))
nH <- c(larger = SAYILAR$B1.H1.larger.n$value, equal = SAYILAR$B1.H1.equal.n$value, smaller = SAYILAR$B1.H1.smaller.n$value)
tek <- function(ad, v, n = 5) c(st("S5", ad), v, rep("", n - 2))
s5 <- rbind(grup_satiri(st("S5", "dagilim"), 5), s5d, grup_satiri(st("S5", "h1"), 5),
            t(sapply(names(nH), function(k) tek(k, yuzde(nH[[k]], 193)))),
            grup_satiri(st("S5", "pay"), 5),
            tek("agirliksiz", SAYILAR$B1.H1.share$rounded), tek("tabaka", doldur("{B1.H1.share.region_stratified_resampling}")), tek("agirlik", SAYILAR$B1.H1.share_birth_weighted$rounded),
            grup_satiri(st("S5", "p"), 5),
            tek("p_binom", pv(SAYILAR$B1.H1.p_exact_binomial$value)), tek("p_isaret", pv(SAYILAR$B1.H1.p_region_sign_patterns$value)))
tablo_yaz("S5", s5, c(7.4, 2.3, 2.1, 2.7, 2.3), EKT, grup = c(1, 6, 10, 14))

mily <- function(b) sy(b / 1e6, 1)
s6 <- do.call(rbind, lapply(c(0, 0.5, 1, 2), function(l) {
  z <- B2[limit == l]
  v <- function(mm, ss) c(sy(z[m %in% mm & s %in% ss, sum(n)]), mily(z[m %in% mm & s %in% ss, sum(births)]))
  rbind(grup_satiri(st("S6", paste0("l", l)), 9),
        do.call(rbind, lapply(1:4, function(i) {
          mm <- list(-1, 0, 1, -1:1)[[i]]
          c(yazim(ETIKET$ortak[[c("decline", if (l == 0) "no_change" else paste0("within", l), "increase", "total")[i]]]), v(mm, -1), v(mm, 0), v(mm, 1), v(mm, -1:1))
        })))
}))
tablo_yaz("S6", s6, c(3.4, rep(1.7, 8)), EKT, grup = c(1, 6, 11, 16))

s7 <- t(sapply(c(BOLGELER, "ALL"), function(r) {
  z <- B2_bolge[region == r]
  c(yazim(ETIKET$bolge[[r]]), sy(z$countries), sy(z$rev_down), sy(z$rev_zero), sy(z$rev_up), sy(z$absrev_median, 1), sy(z$mixed_down), sy(z$mixed_zero), sy(z$mixed_up),
    sy(z$same_down), sy(z$same_zero), sy(z$same_up), sy(z$down_up + z$down_zero), sy(z$up_down + z$up_zero), sy(z$opposite))
}))
tablo_yaz("S7", s7, c(4.4, 1.7, 1.2, 1.2, 1.2, 1.7, 1.4, 1.5, 1.5, 1.4, 1.5, 1.5, 1.5, 1.5, 1.7), EKT, yatay = TRUE, punto = 8.5)
s8 <- t(sapply(2000:2019, function(y) {
  z <- B2_yil[year == y]
  c(as.character(y), sy(z$mixed_down), sy(z$mixed_zero), sy(z$mixed_up), sy(z$same_down), sy(z$same_zero), sy(z$same_up), sy(z$down_up + z$down_zero), sy(z$up_down + z$up_zero), sy(z$opposite))
}))
tablo_yaz("S8", s8, c(1.6, rep(1.65, 8), 2), EKT)

s9k <- function(k, f = sy) c(st("S9", k), f(B3$e40[[k]]), f(B3$e20[[k]]))
hp <- function(p, q) paste0(pv(p), " (", pv(q), ")")
s9e <- function(k, e) c(st("S9", k), vapply(c(40, 20), function(x) SAYILAR[[sprintf("B3.at_or_above%d.%s.2019.n", x, e)]]$rounded, ""))
s9 <- rbind(grup_satiri(st("S9", "g0"), 3), s9e("p21", "2021ed"), s9e("p25", "2025ed"), grup_satiri(st("S9", "g1"), 3), s9k("rev"), s9k("rev_down"), s9k("rev_up"), s9k("time"), s9k("time_down"), s9k("time_up"),
            s9k("only_rev"), s9k("only_time"), s9k("both"), s9k("neither"),
            grup_satiri(st("S9", "g2"), 3),
            c(st("S9", "p1"), hp(B3$e40$p_mcnemar, holm_ulke[1]), st("S9", "yok")), c(st("S9", "p2"), hp(B3$e40$p_isaret, holm_bolge[1]), st("S9", "yok")),
            grup_satiri(st("S9", "g3"), 3),
            c(st("S9", "ui1"), SAYILAR$B3.ui_not_overlapping_2019.n$rounded, ""), c(st("S9", "ui2"), SAYILAR$B3.new_value_outside_old_ui.n$rounded, ""),
            c(st("S9", "ui3"), SAYILAR$B3.probability_0_8_to_0_2.n$rounded, ""),
            c(st("S9", "ui4"), SAYILAR$B3.revision_cross40.both_ui_include_40.n$rounded,
              SAYILAR$B3.revision_cross20.both_ui_include_20.n$rounded))
s9[19:20, 3] <- s9[19:20, 2]
s9[21, 3] <- "\u2013"
tablo_yaz("S9", s9, c(10.4, 3.2, 3.2), EKT, grup = c(1, 4, 15, 18))

eh <- function(v) yazim(ifelse(v >= 400, ETIKET$ortak$yes, ETIKET$ortak$no))
u10 <- c19[order(stringi::stri_trans_general(country, "Latin-ASCII"))]
s10 <- u10[, cbind(ulke_adi(country), region, nk(O / 10, o_lo / 10, o_hi / 10, 1), nk(N / 10, n_lo / 10, n_hi / 10, 1), nk(L / 10, l_lo / 10, l_hi / 10, 1),
                   sy(R / 10, 1), sy(G / 10, 1), sy(T / 10, 1), eh(O), eh(N), eh(L), op(p21), op(p25))]
tablo_yaz("S10", s10, c(4.4, 1.2, 2.8, 2.8, 2.8, 1.5, 1.5, 1.5, 1.4, 1.4, 1.4, 1.4, 1.4), EKT, yatay = TRUE, punto = 8)

b11 <- list(mean_mixed = sy(B1_model$m1, 2), median_mixed = sy(median(c19$mix) / 10, 1), mean_same = sy(B1_model$m0, 2), median_same = sy(median(c19$new) / 10, 1),
            beta = sy(B1_model$b, 2), revision_larger.n = sy(nH[["larger"]]), revision_equal.n = sy(nH[["equal"]]),
            opposite_both_over_0_5.n = SAYILAR$B2.limit_0_5.opposite.n$rounded, mixed_decline_at_least_1.n = SAYILAR$B2.limit_1.mixed_decline.n$rounded,
            same_decline_at_least_1.n = SAYILAR$B2.limit_1.same_decline.n$rounded, both_decline_at_least_1.n = SAYILAR$B2.limit_1.both_decline.n$rounded)
s11_satir <- function(k) {
  z <- C1_say[key == k]
  sag <- if (!is.null(b11[[k]])) b11[[k]] else SAYILAR[[paste0("B2.", k)]]$rounded
  stopifnot(nrow(z) == 1, !is.null(sag))
  c(st("S11", k), sy(z$value, z$digits), if (is.na(z$low)) "" else ar(z$low, z$high, z$digits), sag)
}
s11 <- rbind(grup_satiri(st("S11", "g1"), 4), t(sapply(c("mean_mixed", "mean_same", "beta"), s11_satir)),
             c(st("S11", "ci_c"), ga(C1_model$ga_ulke), "", ga(B1_model$ga_ulke)), c(st("S11", "ci_r"), ga(C1_model$ga_bolge), "", ga(B1_model$ga_bolge)),
             t(sapply(c("median_mixed", "median_same"), s11_satir)), grup_satiri(st("S11", "g2"), 4),
             t(sapply(c("revision_larger.n", "revision_equal.n", "mixed_decline.n", "mixed_no_change.n", "mixed_increase.n", "same_decline.n", "same_no_change.n", "same_increase.n",
                        "mixed_decline_not_in_same.n", "mixed_increase_not_in_same.n", "opposite.n", "opposite_both_over_0_5.n",
                        "mixed_decline_at_least_1.n", "same_decline_at_least_1.n", "both_decline_at_least_1.n"), s11_satir)))
tablo_yaz("S11", s11, c(7.4, 2.7, 4, 2.9), EKT, grup = c(1, 9))

sv <- function(k) SAYILAR[[k]]$rounded
s12t <- rbind(grup_satiri(st("S12", "g1"), 4),
              c(st("S12", "decline"), sv("D1.mixed_decline.n"), sv("D1.same_decline.n"), sv("D1.both_decline.n")),
              c(st("S12", "decline10"), sv("D1.mixed_decline_10pct.n"), sv("D1.same_decline_10pct.n"), sv("D1.both_decline_10pct.n")),
              c(st("S12", "target"), sv("D1.mixed_target_met.n"), sv("D1.same_target_met.n"), sv("D1.both_target_met.n")),
              c(st("S12", "medyan"), sv("D1.relative_change.mixed.median"), sv("D1.relative_change.same.median"), ""),
              grup_satiri(st("S12", "g2"), 4),
              c(st("S12", "w12"), sv("D1.world.2012.2021ed"), sv("D1.world.2012.2025ed"), ""),
              c(st("S12", "w23"), sv("D1.world.2023.2025ed"), sv("D1.world.2023.2025ed"), ""),
              c(st("S12", "wt"), sv("D1.world.target_2021"), sv("D1.world.target_2025"), ""),
              c(st("S12", "wr"), sv("D1.world.relative_change.mixed"), sv("D1.world.relative_change.same"), ""),
              grup_satiri(st("S12", "g3"), 4),
              c(st("S12", "ra"), paste0(sv("D1.revision_2012.abs_median"), " (", doldur("{D1.revision_2012.abs_quartiles}"), ")"), "", ""),
              c(st("S12", "rt"), sy(SAYILAR$D1.target_shift.abs_median$value, 1), "", ""),
              c(st("S12", "rn"), sv("D1.target_shift.at_least_1_point.n"), "", ""))
tablo_yaz("S12", s12t, c(7, 3.6, 3.6, 2.4), EKT, grup = c(1, 6, 11), birlestir = lapply(12:14, function(i) list(i, 2:4)))

u13 <- d1[order(stringi::stri_trans_general(country, "Latin-ASCII"))]
s13 <- u13[, cbind(ulke_adi(country), sy(O / 10, 1), sy(N / 10, 1), sy(L / 10, 1), sy(R / 10, 1), sy(hedef21 / 10, 2), sy(hedef25 / 10, 2), sy(goreli_mix, 1), sy(goreli_same, 1))]
tablo_yaz("S13", s13, c(5.4, 1.5, 1.5, 1.5, 1.6, 1.4, 1.4, 1.4, 1.4), EKT, punto = 8.5)

s14_bolme <- c("record", "any_record", "device", "blood", "region")
s14_ad <- function(b, k) if (b == "region") yazim(ETIKET$bolge[[k]]) else st("S14", k)
s14 <- do.call(rbind, lapply(s14_bolme, function(b) rbind(grup_satiri(st("S14", b), 8),
  E1[bolme == b, cbind(vapply(grup, function(k) s14_ad(b, k), ""), sy(n), paste0(sy(r2, 1), " (", ar(r1, r3, 1), ")"), sy(isaretli, 1), sy(asagi), sy(yukari),
                       paste0(sy(t2, 1), " (", ar(t1, t3, 1), ")"), sy(buyuk))])))
tablo_yaz("S14", s14, c(6.4, 2, 3.6, 2.2, 2, 2, 3.6, 3.4), EKT, yatay = TRUE, grup = match(vapply(s14_bolme, function(b) st("S14", b), ""), s14[, 1]))

s15 <- do.call(rbind, lapply(c("women", "pregnant"), function(b) rbind(grup_satiri(st("S15", b), 8),
  E2[bolme == b, cbind(vapply(grup, function(k) st("S15", k), ""), sy(n), paste0(sy(r2, 1), " (", ar(r1, r3, 1), ")"), sy(isaretli, 1), sy(asagi), sy(yukari),
                       paste0(sy(t2, 1), " (", ar(t1, t3, 1), ")"), sy(buyuk))])))
tablo_yaz("S15", s15, c(6.4, 2, 3.6, 2.2, 2, 2, 3.6, 3.4), EKT, yatay = TRUE, grup = c(1, 7))

u16 <- f1[order(stringi::stri_trans_general(country, "Latin-ASCII"))]
s16 <- u16[, cbind(ulke_adi(country), yil, sy(u90, 1), sy(q90_1, 1), sy(q90_2, 1), sy(q90_3, 1), sy(q90_4, 1), sy(q90_5, 1), sy(fark90, 1),
                   sy(u180, 1), sy(q180_1, 1), sy(q180_2, 1), sy(q180_3, 1), sy(q180_4, 1), sy(q180_5, 1), sy(fark180, 1))]
md <- function(on) c(sapply(paste0("q", on, "_", 1:5), function(k) sy(median(f1[[k]]), 1)))
s16 <- rbind(s16, c(st("S16", "medyan"), "", sy(median(f1$u90), 1), md("90"), sy(median(f1$fark90), 1), sy(median(f1$u180), 1), md("180"), sy(median(f1$fark180), 1)),
             c(st("S16", "pozitif"), rep("", 7), sv("F1.gap90.positive.n"), rep("", 6), sv("F1.gap180.positive.n")),
             c(st("S16", "alt"), rep("", 7), sv("F1.gap90.unknown_low.positive.n"), rep("", 6), sv("F1.gap180.unknown_low.positive.n")),
             c(st("S16", "ust"), rep("", 7), sv("F1.gap90.unknown_high.positive.n"), rep("", 6), sv("F1.gap180.unknown_high.positive.n")))
n16 <- nrow(f1)
tablo_yaz("S16", s16, c(4.1, 1.6, 1.45, rep(1.35, 5), 1.65, 1.45, rep(1.35, 5), 1.65), EKT, yatay = TRUE, punto = 8,
          birlestir = lapply(n16 + 2:4, function(i) list(i, 1:8)))

s17 <- do.call(rbind, lapply(E$S17$govde, function(z) doldur(yazim(unlist(z)))))
tablo_yaz("S17", s17, c(6.2, 6.2, 8, 4.8), EKT, yatay = TRUE, sola = 1:4)

paketler <- c("data.table", "fixest", "plm", "jsonlite", "readxl", "digest", "stringi", "officer", "flextable", "writexl")
py <- readLines("Codes/requirements.txt")
py <- do.call(rbind, strsplit(grep("^(matplotlib|numpy|pandas|pillow|colorspacious)==", py, value = TRUE), "=="))
py_surum <- sub("^python==", "", grep("^python==", readLines("Codes/python_surumu.txt"), value = TRUE))
s18 <- rbind(c("R", paste(R.version$major, R.version$minor, sep = "."), E$S18$kullanim$R),
             t(sapply(paketler, function(p) c(p, as.character(packageVersion(p)), E$S18$kullanim[[p]]))),
             c("Python", py_surum, E$S18$kullanim$Python), cbind(py, vapply(py[, 1], function(p) E$S18$kullanim[[p]], "")))
tablo_yaz("S18", s18, c(4, 3, 8), EKT, sola = c(1, 3))

g <- E$S19$govde
s19 <- do.call(rbind, lapply(g, function(z) if (length(z) == 1) grup_satiri(st("S19", z[[1]]), 3) else doldur(yazim(unlist(z)))))
tablo_yaz("S19", s19, c(1.9, 4.3, 10.8), EKT, sola = 1:3, grup = which(lengths(g) == 1))

writexl::write_xlsx(TABLO_KAYDI, file.path("Results", "tablolar_tumu.xlsx"), col_names = FALSE)
