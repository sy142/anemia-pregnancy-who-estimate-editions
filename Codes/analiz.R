options(encoding = "UTF-8", stringsAsFactors = FALSE, scipen = 999, warn = 1)
if (!l10n_info()[["UTF-8"]]) for (yerel in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", yerel)))) break
if (!l10n_info()[["UTF-8"]]) stop("UTF-8 yerel ayari gerekli")
invisible(Sys.setlocale("LC_COLLATE", "C"))
betik <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(betik) == 1) setwd(dirname(dirname(normalizePath(gsub("~+~", " ", betik, fixed = TRUE)))))
stopifnot(file.exists("Codes/analiz.R"))

baslangic <- proc.time()[["elapsed"]]
for (parca in c("ortak", "veri", "esas_model", "baski_gecisi", "onceki_gecis", "kuresel_hedef",
                "veri_durumu_demir", "girdi_karsilastirma", "duyarlilik", "panel_tanilari", "kapi", "tablo_araclari", "tablolar", "figur_verileri", "kayit")) {
  t0 <- proc.time()[["elapsed"]]
  source(file.path("Codes", "R", paste0(parca, ".R")), encoding = "UTF-8")
  message(sprintf("%-20s %6.1f sn", parca, proc.time()[["elapsed"]] - t0))
}
message(sprintf("%-20s %6.1f sn", "toplam", proc.time()[["elapsed"]] - baslangic))
