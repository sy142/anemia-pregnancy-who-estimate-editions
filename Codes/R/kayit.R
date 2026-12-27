write(toJSON(SAYILAR, auto_unbox = TRUE, digits = 10, pretty = TRUE, null = "null"), file.path("Results", "sayilar.json"))
yazan <- file("Results/sessionInfo.txt", "w", encoding = "UTF-8")
writeLines(capture.output(print(sessionInfo(), locale = FALSE)), yazan)
close(yazan)
atif <- c("base", "data.table", "fixest", "plm", "jsonlite", "readxl", "digest", "stringi", "officer", "flextable", "writexl")
yazan <- file("Results/paket_atiflari.txt", "w", encoding = "UTF-8")
for (p in atif) {
  writeLines(c(if (p == "base") paste("R", paste(R.version$major, R.version$minor, sep = ".")) else paste(p, packageVersion(p)),
               format(citation(p), style = "text"), ""), yazan)
}
close(yazan)
