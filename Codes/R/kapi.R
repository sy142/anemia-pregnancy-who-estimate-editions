KAPI <- fread("Codes/kapi_beklenen.csv")
KAPI[, result := vapply(key, function(k) {
  v <- SAYILAR[[k]]$value
  if (is.null(v)) stop("kapi anahtari yok: ", k)
  as.numeric(v)
}, 0)]
KAPI[, difference := result - expected]
KAPI[, match := abs(difference) <= tolerance + 1e-9]
fwrite(KAPI, file.path(DEN, "kapi_tablosu.csv"))
if (!all(KAPI$match)) {
  print(KAPI[match == FALSE])
  stop("kapi tutmuyor: ", sum(!KAPI$match), " satir")
}
stopifnot(setequal(SON_KAYIT[SINIF12$iso3][is.na(son_kadin), iso3], c("CPV", "KIR", "SLB", "YEM")))
stopifnot(setequal(c19[(N >= 400) != (L >= 400), iso3], c("PAK", "YEM")), identical(A2_model[lo_r <= 0, year], 2000:2007),
          identical(B2_yil[up_down + up_zero > down_up + down_zero, year], 2000:2014))
sinif_kayit <- split(sinif_grup$iso3, factor(sinif_grup$women, E2_GRUP))
stopifnot(setequal(sinif_kayit$none, "KIR"), setequal(sinif_kayit$same, c("FJI", "PNG")), length(sinif_kayit$added) == 0, setequal(sinif_kayit$both, c("KGZ", "NPL")),
          setequal(sinif_kayit$removed, c("BGD", "CPV", "IDN", "KEN", "LAO", "SLB", "YEM")), e2[women != women_unclear_apart, iso3] == "ETH", e2[iso3 == "ETH", women == "same" & women_unclear_apart == "both"])
message("kapi: ", nrow(KAPI), " satirin tamami tuttu")
