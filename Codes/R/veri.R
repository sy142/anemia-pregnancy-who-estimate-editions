liste <- fread("Codes/ham_veri_sha256.csv")
for (i in seq_len(nrow(liste))) {
  yol <- file.path(HAM, liste$file[i])
  if (!file.exists(yol)) stop("ham dosya yok: ", liste$file[i])
  if (digest::digest(file = yol, algo = "sha256") != liste$sha256[i]) stop("SHA-256 farkli: ", liste$file[i])
}

onda <- function(x) {
  y <- round(as.numeric(x) * 10)
  stopifnot(all(is.na(x) | abs(as.numeric(x) * 10 - y) < 1e-6))
  as.integer(y)
}

kod <- fread("Codes/ulke_kodlari.csv", colClasses = c(m49 = "character"), encoding = "UTF-8")
stopifnot(nrow(kod) == 194, !anyDuplicated(kod$iso3), !anyDuplicated(kod$m49))

oku_json <- function(ad) as.data.table(fromJSON(file.path(HAM, ad), simplifyVector = TRUE)$value)
eski_ham <- list(p = oku_json("WHO21_p.json"), n = oku_json("WHO21_n.json"))
eski <- rbindlist(lapply(names(eski_ham), function(s) {
  x <- eski_ham[[s]][SpatialDimType == "COUNTRY" & Dim1 == "SEVERITY_TOTAL"]
  stopifnot(nrow(x) == 195 * 20, uniqueN(x$SpatialDim) == 195, !anyDuplicated(x[, .(SpatialDim, TimeDim)]))
  k <- eski_ham[[s]][SpatialDimType == "COUNTRY" & Dim1 == "SEX_FMLE" & TimeDim >= 2000]
  ortak <- merge(x[, .(SpatialDim, TimeDim, a = NumericValue)], k[, .(SpatialDim, TimeDim, b = NumericValue)],
                 by = c("SpatialDim", "TimeDim"))
  stopifnot(ortak[, all(a == b)])
  x[, .(iso3 = SpatialDim, region = ParentLocationCode, year = as.integer(TimeDim), status = s,
        o = onda(NumericValue), o_lo = onda(Low), o_hi = onda(High))]
}))

ISTATUS <- c(PREGNANT = "p", NONPREGNANT = "n", TOTAL = "a")
yeni_ham <- fread(file.path(HAM, "WHO25.csv"), colClasses = c(DIM_GEO_CODE_M49 = "character"), encoding = "UTF-8")
yeni_ham[, m49 := formatC(as.integer(DIM_GEO_CODE_M49), width = 3, flag = "0")]
yeni <- yeni_ham[DIM_GEO_CODE_TYPE %in% c("COUNTRY", "NATIONAL LIBERATION MOVEMENT"),
                 .(m49, geo = DIM_GEO_CODE_TYPE, year = as.integer(DIM_TIME), status = ISTATUS[DIM_PREGNANCYSTATUS],
                   n = onda(RATE_PER_100_N), n_lo = onda(RATE_PER_100_NL), n_hi = onda(RATE_PER_100_NU))]
yeni <- merge(yeni, kod[, .(m49, iso3, country = who_name)], by = "m49", all.x = TRUE)
stopifnot(!anyNA(yeni$iso3), yeni[geo != "COUNTRY", unique(iso3)] == "PSE", yeni[geo == "COUNTRY", uniqueN(iso3)] == 193)

ayni <- oku_json("WHO21_a.json")[SpatialDimType == "COUNTRY"]
ayni <- ayni[, .(iso3 = SpatialDim, year = as.integer(TimeDim),
                 status = ISTATUS[sub("PREGNANCYSTATUS_", "", Dim2)],
                 j = onda(NumericValue), j_lo = onda(Low), j_hi = onda(High))]
stopifnot(nrow(ayni) == 194 * 24 * 3)
capraz <- merge(ayni, yeni, by = c("iso3", "year", "status"), all = TRUE)
stopifnot(capraz[!is.na(n), all(n == j & n_lo == j_lo & n_hi == j_hi)], !anyNA(capraz$j))
bosluk <- capraz[is.na(n)]
stopifnot(nrow(bosluk) == 4, all(bosluk$status == "a"))
kaydet("DATA.all_women_cells_from_json.n", nrow(bosluk), 0, "country-years",
       "Cells of the 2025 edition for all women that are absent from the csv file and were read from the json file of the same edition")
fwrite(bosluk[, .(iso3, year, value = j / 10, low = j_lo / 10, high = j_hi / 10)], file.path(DEN, "bosluk_butun_kadinlar.csv"))
yeni <- capraz[, .(iso3, year, status, n = j, n_lo = j_lo, n_hi = j_hi)]

dogum_ham <- fread(file.path(HAM, "UN_WPP.csv"), encoding = "UTF-8")
dogum <- dogum_ham[nchar(Code) == 3 & Year %in% c(2011L, 2019L), .(iso3 = Code, Year, Births)]
dogum <- dcast(dogum, iso3 ~ paste0("births", Year), value.var = "Births")

bolge <- unique(eski[, .(iso3, region)])
stopifnot(!anyDuplicated(bolge$iso3), setequal(bolge[iso3 %in% kod$iso3, unique(region)], BOLGELER))
stopifnot(identical(sort(setdiff(eski$iso3, yeni$iso3)), "NIC"), length(setdiff(yeni$iso3, eski$iso3)) == 0)

iki <- merge(yeni, eski[, !"region"], by = c("iso3", "year", "status"), all.x = TRUE)
iki <- merge(iki, bolge, by = "iso3")
iki <- merge(iki, kod[, .(iso3, country = who_name)], by = "iso3")
iki <- merge(iki, dogum, by = "iso3", all.x = TRUE)
iki[, primary := iso3 != "PSE"]
setkey(iki, iso3, status, year)
stopifnot(iki[primary == TRUE & status != "a", .N] == 193 * 24 * 2,
          iki[primary == TRUE & status != "a" & year <= 2019, all(!is.na(o))],
          iki[year > 2019 | status == "a", all(is.na(o))], !anyNA(iki$births2019), !anyDuplicated(iki[, .(iso3, year, status)]))
saveRDS(iki, file.path(TUR, "iki_baski.rds"))
fwrite(iki, file.path(TUR, "iki_baski.csv"))

cift_kur <- function(d) {
  a <- d[year <= 2019, .(iso3, country, region, births2019, primary, status, year, O = o, N = n)]
  s <- d[, .(iso3, status, year = year - 4L, L = n, P = o)]
  x <- merge(a, s, by = c("iso3", "status", "year"))
  x[, `:=`(R = N - O, T = L - N, G = L - O, mix = abs(L - O), new = abs(L - N), old = abs(P - O))]
  x[, dif := mix - new]
  setkey(x, status, iso3, year)
  x[]
}
cift_hepsi <- cift_kur(iki[status != "a"])
stopifnot(cift_hepsi[primary == TRUE & status == "p", .N] == 3860, cift_hepsi[, all(is.na(P) == (year > 2015))],
          cift_hepsi[, all(R + T == G)])
saveRDS(cift_hepsi, file.path(TUR, "ciftler.rds"))
fwrite(cift_hepsi, file.path(TUR, "ciftler.csv"))

dunya21 <- rbindlist(lapply(names(eski_ham), function(s) eski_ham[[s]][SpatialDimType == "GLOBAL" & Dim1 == "SEVERITY_TOTAL",
  .(edition = "2021", status = s, year = as.integer(TimeDim), v = onda(NumericValue), lo = onda(Low), hi = onda(High))]))
dunya25 <- yeni_ham[DIM_GEO_CODE_TYPE == "GLOBAL",
  .(edition = "2025", status = ISTATUS[DIM_PREGNANCYSTATUS], year = as.integer(DIM_TIME), v = onda(RATE_PER_100_N),
    lo = onda(RATE_PER_100_NL), hi = onda(RATE_PER_100_NU))]
dunya <- rbind(dunya21, dunya25)
setkey(dunya, edition, status, year)
stopifnot(dunya[edition == "2021", .N] == 40, dunya[edition == "2025", .N] == 72)

rm(iki, cift_hepsi)
iki <- readRDS(file.path(TUR, "iki_baski.rds"))
cift_hepsi <- readRDS(file.path(TUR, "ciftler.rds"))
cp <- cift_hepsi[status == "p" & primary == TRUE]
c19 <- cp[year == 2019]
setkey(c19, iso3)
stopifnot(nrow(c19) == 193)

kaydet("DATA.countries", uniqueN(cp$iso3), 0, "countries")
kaydet("DATA.source.edition2021.countries", uniqueN(eski$iso3), 0, "countries and areas")
kaydet("DATA.source.edition2025.countries", uniqueN(yeni$iso3), 0, "countries and areas")
kaydet("DATA.resamples.n", B_ULKE, 0, "resamples")
kaydet("DATA.births2019", c19[, sum(births2019)], 0, "live births")
kaydet("DATA.world.pregnant.2021ed.2019", dunya[.("2021", "p", 2019L), v] / 10, 1, "%")
kaydet("DATA.world.pregnant.2025ed.2019", dunya[.("2025", "p", 2019L), v] / 10, 1, "%")
kaydet("DATA.world.pregnant.2025ed.2023", dunya[.("2025", "p", 2023L), v] / 10, 1, "%")
for (z in list(c("2021", 2019), c("2025", 2019), c("2025", 2023)))
  kaydet_ga(paste0("DATA.world.pregnant.", z[1], "ed.", z[2], ".ui"), dunya[.(z[1], "p", as.integer(z[2])), lo] / 10,
            dunya[.(z[1], "p", as.integer(z[2])), hi] / 10, 1, "%", "95% uncertainty interval")
kaydet("DATA.world.pregnant.mixed_change_2019_2023", (dunya[.("2025", "p", 2023L), v] - dunya[.("2021", "p", 2019L), v]) / 10, 1, "percentage points")
kaydet("DATA.world.pregnant.same_change_2019_2023", (dunya[.("2025", "p", 2023L), v] - dunya[.("2025", "p", 2019L), v]) / 10, 1, "percentage points")
