# JSON köprüsü: Python ya da başka bir dilden dogrusalmodel fonksiyonlarını çağırır.
#
#   Rscript cli.R girdi.json        (ya da girdi standart girişten)
#
# Girdi: {"islem": "<fonksiyon adı>", "argumanlar": {...}}
# Çıktı: sonuc nesnesinin JSON'u (sonuc listesi ise ada göre sözlük).
# Hata: {"hata": "<mesaj>"} ve çıkış kodu 1.

IZINLI <- c("tek_ortalama_testi", "grup_ortalamalari_testi", "dogrusallik_testi", "egilim_testi",
            "iki_faktor_cozumle", "gruplu_dogrusallik_cozumle", "ykt_tara", "beklenen_deger",
            "bagimsiz_sayisi", "bilesen_olarak_yaz")

paketi_yukle <- function() {
  if (suppressWarnings(requireNamespace("dogrusalmodel", quietly = TRUE))) return(asNamespace("dogrusalmodel"))
  # Kurulmamış geliştirme kopyası: inst/../R altındaki dosyalar.
  betik <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  kok <- normalizePath(file.path(dirname(betik), ".."), mustWork = FALSE)
  ortam <- new.env()
  for (f in list.files(file.path(kok, "R"), "\\.R$", full.names = TRUE)) sys.source(f, ortam, keep.source = FALSE)
  ortam
}

yaz <- function(metin) {
  con <- stdout()
  writeLines(enc2utf8(as.character(metin)), con, useBytes = TRUE)
}

calistir <- function() {
  arg <- commandArgs(TRUE)
  metin <- if (length(arg) && arg[1] != "-") readLines(arg[1], encoding = "UTF-8", warn = FALSE) else readLines(file("stdin"), encoding = "UTF-8", warn = FALSE)
  girdi <- jsonlite::fromJSON(paste(metin, collapse = "\n"), simplifyVector = TRUE)
  if (is.null(girdi$islem) || !(girdi$islem %in% IZINLI))
    stop(sprintf("islem şunlardan biri olmalı: %s.", paste(IZINLI, collapse = ", ")), call. = FALSE)
  ns <- paketi_yukle()
  sonuc <- do.call(get(girdi$islem, envir = ns), as.list(girdi$argumanlar))
  cikti <- if (inherits(sonuc, "sonuc") || inherits(sonuc, "sonuc_listesi")) get("sonuc_json", envir = ns)(sonuc)
           else jsonlite::toJSON(sonuc, auto_unbox = TRUE, digits = NA, pretty = TRUE)
  yaz(cikti)
}

tryCatch(calistir(), error = function(e) {
  yaz(jsonlite::toJSON(list(hata = conditionMessage(e)), auto_unbox = TRUE))
  quit(status = 1)
})
