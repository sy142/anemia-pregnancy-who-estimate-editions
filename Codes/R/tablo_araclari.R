suppressPackageStartupMessages({
  library(officer)
  library(flextable)
})

YAZI <- "Times New Roman"
INCE <- fp_border(color = "black", width = 0.5)
KALIN <- fp_border(color = "black", width = 1)

doldur <- function(x) {
  vapply(x, function(s) {
    repeat {
      m <- regmatches(s, regexpr("\\{[A-Za-z0-9_.]+\\}", s))
      if (length(m) == 0) break
      k <- substr(m, 2, nchar(m) - 1)
      z <- SAYILAR[[k]]
      y <- if (!is.null(z)) {
        z$rounded
      } else {
        a <- SAYILAR[[paste0(k, ".low")]]
        b <- SAYILAR[[paste0(k, ".high")]]
        if (is.null(a) || is.null(b)) stop("yer tutucu yok: ", k)
        ar(a$value, b$value, a$digits)
      }
      s <- sub(m, y, s, fixed = TRUE)
    }
    s
  }, "", USE.NAMES = FALSE)
}

ulke_adi <- function(x) gsub("'", "\u2019", x, fixed = TRUE)
TABLO_KAYDI <- list()

tablo_yaz <- function(kod, govde, genislik, klasor, yatay = FALSE, punto = 9, sola = 1L, grup = integer(0), birlestir = NULL, son_blok = integer(0), bosluk = 1.5, girinti = FALSE, dikey = NULL, toplam = integer(0)) {
  t <- ETIKET$tablolar[[kod]]
  baslik <- doldur(yazim(t$baslik))
  notu <- doldur(yazim(t$not))
  sutun <- yazim(unlist(t$sutun))
  govde <- as.matrix(govde)
  stopifnot(ncol(govde) == length(sutun), length(genislik) == length(sutun), !anyNA(govde))
  dimnames(govde) <- NULL
  ust <- NULL
  if (!is.null(t$ust)) {
    ust <- list(ad = yazim(vapply(t$ust, function(z) z[[1]], "")), en = vapply(t$ust, function(z) as.integer(z[[2]]), 0L))
    stopifnot(sum(ust$en) == length(sutun))
  }
  duz <- if (is.null(ust)) sutun else {
    u <- rep(ust$ad, ust$en)
    ifelse(u == "", sutun, paste(u, sutun, sep = " | "))
  }
  yaz <- as.data.frame(govde, stringsAsFactors = FALSE)
  names(yaz) <- duz
  data.table::fwrite(yaz, file.path(klasor, paste0(t$dosya, ".csv")), bom = TRUE)

  d <- as.data.frame(govde, stringsAsFactors = FALSE)
  names(d) <- paste0("c", seq_along(sutun))
  f <- flextable(d)
  f <- set_header_labels(f, values = setNames(as.list(sutun), names(d)))
  if (!is.null(ust)) f <- add_header_row(f, values = ust$ad, colwidths = ust$en, top = TRUE)
  f <- border_remove(f)
  f <- bold(f, part = "header")
  f <- font(f, fontname = YAZI, part = "all")
  f <- fontsize(f, size = punto, part = "all")
  f <- align(f, align = "center", part = "all")
  f <- align(f, j = sola, align = "left", part = "all")
  f <- valign(f, valign = "center", part = "body")
  f <- valign(f, valign = "bottom", part = "header")
  f <- padding(f, padding.top = bosluk, padding.bottom = bosluk, padding.left = 2.5, padding.right = 2.5, part = "all")
  f <- hline_top(f, border = KALIN, part = "header")
  f <- hline_bottom(f, border = INCE, part = "header")
  f <- hline_bottom(f, border = KALIN, part = "body")
  if (!is.null(ust)) {
    bas <- cumsum(c(1, head(ust$en, -1)))
    for (i in which(ust$ad != "")) f <- hline(f, i = 1, j = seq(bas[i], length.out = ust$en[i]), border = INCE, part = "header")
  }
  for (i in grup) {
    f <- merge_at(f, i = i, j = seq_along(sutun))
    f <- align(f, i = i, align = "left")
    f <- italic(f, i = i)
    if (i > 1) f <- hline(f, i = i - 1, border = if (girinti) INCE else fp_border(color = "gray60", width = 0.5))
  }
  if (girinti) f <- padding(f, i = setdiff(seq_len(nrow(d)), grup), j = 1, padding.left = 8.5)
  for (b in birlestir) f <- merge_at(f, i = b[[1]], j = b[[2]])
  for (b in dikey) for (j in b[[2]]) f <- merge_at(f, i = b[[1]], j = j)
  for (i in toplam) f <- hline(f, i = i - 1, border = INCE)
  f <- width(f, j = seq_along(sutun), width = genislik / 2.54)
  f <- set_table_properties(f, layout = "fixed", align = "left", opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = TRUE))

  b <- read_docx("Codes/araclar/tablo_sablonu.docx")
  b <- cursor_begin(b)
  b <- body_remove(b)
  kn <- fp_text(font.size = 10, font.family = YAZI, bold = TRUE)
  nr <- fp_text(font.size = 10, font.family = YAZI)
  kc <- fp_text(font.size = 8, font.family = YAZI)
  b <- body_add_fpar(b, fpar(ftext(paste0(t$no, ". "), kn), ftext(paste0(baslik, "."), nr), fp_p = fp_par(padding.bottom = 4, line_spacing = 1, keep_with_next = TRUE)))
  b <- body_add_flextable(b, f, align = "left")
  b <- body_add_fpar(b, fpar(ftext(notu, kc), fp_p = fp_par(padding.top = 4, line_spacing = 1)))
  b <- body_set_default_section(b, prop_section(
    page_size = page_size(width = 21 / 2.54, height = 29.7 / 2.54, orient = if (yatay) "landscape" else "portrait"),
    page_margins = page_mar(top = 2 / 2.54, bottom = 2 / 2.54, left = 2 / 2.54, right = 2 / 2.54, header = 1.25 / 2.54, footer = 1.25 / 2.54, gutter = 0)))
  b <- set_doc_properties(b, title = "", subject = "", creator = "Salim Y\u0131lmaz", description = "")
  print(b, target = file.path(klasor, paste0(t$dosya, ".docx")))

  sayfa <- rbind(c(paste0(t$no, ". ", baslik, "."), rep("", ncol(govde) - 1)),
                 if (!is.null(ust)) unlist(Map(function(a, n) c(a, rep("", n - 1)), ust$ad, ust$en), use.names = FALSE),
                 sutun, govde, c(notu, rep("", ncol(govde) - 1)))
  sayfa <- as.data.frame(sayfa, stringsAsFactors = FALSE)
  names(sayfa) <- paste0("c", seq_len(ncol(sayfa)))
  TABLO_KAYDI[[t$no]] <<- sayfa
  invisible(f)
}

grup_satiri <- function(ad, n) c(ad, rep("", n - 1))
