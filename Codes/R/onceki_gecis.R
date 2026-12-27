a33 <- readLines(file.path(HAM, "WHO15_A33.txt"), encoding = "UTF-8", warn = FALSE)
sayi_deseni <- "(\\d+)\\s+(\\d+) to (\\d+)\\s+(\\d+)\\s+(\\d+) to (\\d+)\\s+([\\d.]+)\\s+([\\d.]+) to ([\\d.]+)\\s+(Severe|Moderate|Mild)\\s*$"
i33 <- grep(paste0("\\s", sayi_deseni), a33, perl = TRUE)
r15 <- rbindlist(lapply(i33, function(i) {
  s <- regmatches(a33[i], regexec(sayi_deseni, a33[i], perl = TRUE))[[1]]
  ad <- trimws(substr(a33[i], 1, regexpr(sayi_deseni, a33[i], perl = TRUE) - 1))
  if (ad == "") ad <- paste(trimws(a33[i - 1]), trimws(a33[i + 1]))
  data.table(name_2015 = trimws(gsub("\\s*\\(the\\)", "", ad)), est = as.integer(s[5]), lo = as.integer(s[6]), hi = as.integer(s[7]), class = s[11])
}))
ad15 <- fread("Codes/ulke_adlari_2015.csv", encoding = "UTF-8")
r15 <- merge(r15, ad15, by = "name_2015", all = TRUE)
stopifnot(nrow(r15) == 185, !anyNA(r15$iso3), !anyNA(r15$est), r15[, all(lo <= est & est <= hi)],
          r15[, all((class == "Severe") == (est >= 40))])
fwrite(r15, file.path(TUR, "rapor2015_2011.csv"))

e21 <- iki[status == "p" & primary == TRUE & year %in% c(2011L, 2015L), .(iso3, country, region, year, o, births2011)]
c11 <- dcast(e21, iso3 + country + region + births2011 ~ paste0("y", year), value.var = "o")
c11 <- merge(c11, r15[, .(iso3, est15 = est * 10L, lo15 = lo * 10L, hi15 = hi * 10L)], by = "iso3")
stopifnot(nrow(c11) == 183)
c11[, `:=`(O = est15, N = y2011, L = y2015)]
c11[, `:=`(R = N - O, T = L - N, G = L - O)]
c11[, `:=`(mix = abs(G), new = abs(T), dif = abs(G) - abs(T))]
setkey(c11, iso3)
kaydet("DATA.source.report2015.countries", nrow(r15), 0, "countries and areas")
kaydet("C1.excluded", paste(c("Nicaragua", "Sudan (former)", "10 countries without a value in the 2015 report"), collapse = "; "), 0, "text")
stopifnot(length(setdiff(iki[primary == TRUE, unique(iso3)], c11$iso3)) == 10)
C1_model <- with(c11, cift_model(mix / 10, new / 10, iso3, region))
kaydet_model("C1", C1_model)

alt <- function(x) pmax(0, abs(x) - 5)
ust <- function(x) abs(x) + 5
C1_say <- rbindlist(list(
  list("mean_mixed", c11[, mean(mix)] / 10, c11[, mean(alt(G))] / 10, c11[, mean(ust(G))] / 10, 2, PP),
  list("median_mixed", c11[, median(mix)] / 10, c11[, median(alt(G))] / 10, c11[, median(ust(G))] / 10, 1, PP),
  list("mean_same", c11[, mean(new)] / 10, NA, NA, 2, PP),
  list("median_same", c11[, median(new)] / 10, NA, NA, 1, PP),
  list("beta", c11[, mean(dif)] / 10, c11[, mean(alt(G) - new)] / 10, c11[, mean(ust(G) - new)] / 10, 2, PP),
  list("revision_larger.n", c11[, sum(abs(R) > abs(T))], c11[, sum(alt(R) > abs(T))], c11[, sum(ust(R) > abs(T))], 0, "countries"),
  list("revision_equal.n", c11[, sum(abs(R) == abs(T))], NA, NA, 0, "countries"),
  list("mixed_decline.n", c11[, sum(G < 0)], c11[, sum(G + 5 < 0)], c11[, sum(G - 5 < 0)], 0, "countries"),
  list("mixed_increase.n", c11[, sum(G > 0)], c11[, sum(G - 5 > 0)], c11[, sum(G + 5 > 0)], 0, "countries"),
  list("mixed_no_change.n", c11[, sum(G == 0)], NA, NA, 0, "countries"),
  list("same_decline.n", c11[, sum(T < 0)], NA, NA, 0, "countries"),
  list("same_increase.n", c11[, sum(T > 0)], NA, NA, 0, "countries"),
  list("same_no_change.n", c11[, sum(T == 0)], NA, NA, 0, "countries"),
  list("mixed_decline_not_in_same.n", c11[, sum(G < 0 & T >= 0)], c11[, sum(G + 5 < 0 & T >= 0)], c11[, sum(G - 5 < 0 & T >= 0)], 0, "countries"),
  list("mixed_increase_not_in_same.n", c11[, sum(G > 0 & T <= 0)], c11[, sum(G - 5 > 0 & T <= 0)], c11[, sum(G + 5 > 0 & T <= 0)], 0, "countries"),
  list("opposite.n", c11[, sum(G * T < 0)], c11[, sum((G + 5 < 0 & T > 0) | (G - 5 > 0 & T < 0))],
       c11[, sum((G - 5 < 0 & T > 0) | (G + 5 > 0 & T < 0))], 0, "countries"),
  list("opposite_both_over_0_5.n", c11[, sum(G * T < 0 & pmin(abs(G), abs(T)) > 5)],
       c11[, sum((G + 5 < -5 & T > 5) | (G - 5 > 5 & T < -5))], c11[, sum((G - 5 < -5 & T > 5) | (G + 5 > 5 & T < -5))], 0, "countries"),
  list("mixed_decline_at_least_1.n", c11[, sum(G <= -10)], c11[, sum(G + 5 <= -10)], c11[, sum(G - 5 <= -10)], 0, "countries"),
  list("same_decline_at_least_1.n", c11[, sum(T <= -10)], NA, NA, 0, "countries"),
  list("both_decline_at_least_1.n", c11[, sum(G <= -10 & T <= -10)], c11[, sum(G + 5 <= -10 & T <= -10)], c11[, sum(G - 5 <= -10 & T <= -10)], 0, "countries")))
setnames(C1_say, c("key", "value", "low", "high", "digits", "unit"))
stopifnot(C1_say[!is.na(low), all(low <= value & value <= high)])
for (i in seq_len(nrow(C1_say))) {
  z <- C1_say[i]
  if (z$key != "beta") kaydet(paste0("C1.", z$key), z$value, z$digits, z$unit)
  if (!is.na(z$low)) kaydet_ga(paste0("C1.", z$key, ".rounding"), z$low, z$high, z$digits, z$unit,
                               "Lowest and highest value when each 2011 value of the 2015 report varies by up to 0.5 points")
}
kaydet("C1.revision_larger.share", 100 * c11[, mean(abs(R) > abs(T))], 1, "%")
C1_yon <- rbindlist(lapply(SINIR, function(s) capraz_yon(c11, s, "births2011")))
fwrite(C1_yon, file.path(DEN, "onceki_gecis_yon_2011_dogumlari.csv"))
for (e in c(0.25, 0.75)) kaydet(paste0("C1.mixed.quartile_", e * 100), quantile(c11$mix, e, type = 7, names = FALSE) / 10, 1, PP)
for (e in c(0.25, 0.75)) kaydet(paste0("C1.same.quartile_", e * 100), quantile(c11$new, e, type = 7, names = FALSE) / 10, 1, PP)

set.seed(TOHUM)
yirmi <- r15[iso3 %in% sample(sort(iso3), 20)][order(name_2015), .(name_2015, iso3, est, lo, hi, class)]
fwrite(yirmi, file.path(DEN, "rapor2015_yirmi_satir.csv"))
