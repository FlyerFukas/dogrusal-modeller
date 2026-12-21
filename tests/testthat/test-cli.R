# inst/cli.R JSON köprüsü: başka bir dil Rscript'i alt süreç olarak çağırır.

cli_cagir <- function(girdi) {
  betik <- system.file("cli.R", package = "dogrusalmodel")
  if (!nzchar(betik)) betik <- test_path("..", "..", "inst", "cli.R")
  dosya <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(girdi, auto_unbox = TRUE, na = "null"), dosya, useBytes = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  cikti <- suppressWarnings(system2(rscript, c(shQuote(betik), shQuote(dosya)), stdout = TRUE, stderr = FALSE))
  list(durum = attr(cikti, "status"), json = jsonlite::fromJSON(paste(cikti, collapse = "\n"), simplifyVector = FALSE))
}

test_that("cli: grup ortalamaları testi JSON döndürür", {
  skip_on_cran()
  r <- cli_cagir(list(islem = "grup_ortalamalari_testi",
                      argumanlar = list(y = dv$B4_PUAN, gruplar = dv$B4_SINIF)))
  expect_null(r$durum)
  yakin(r$json$deger, 4.561265, 1e-6)
  expect_equal(r$json$ek$qt, 2530)
  expect_equal(r$json$istatistik_adi, "F")
  expect_true(all(c("yontem", "p", "etki", "varsayimlar", "yorum") %in% names(r$json)))
})

test_that("cli: sonuç listesi ada göre sözlük olur", {
  skip_on_cran()
  r <- cli_cagir(list(islem = "iki_faktor_cozumle",
                      argumanlar = list(y = dv$B4_PUAN, a = dv$B7_CINSIYET, b = dv$B4_SINIF)))
  expect_named(r$json, c("hucre_ici_esitlik", "etkilesimsizlik", "toplamsal_A", "toplamsal_B"))
  yakin(r$json$etkilesimsizlik$deger, 4.006, 0.001)
})

test_that("cli: izinsiz işlem ve hatalı girdi {hata} ile 1 çıkış kodu verir", {
  skip_on_cran()
  r <- cli_cagir(list(islem = "system", argumanlar = list("dir")))
  expect_equal(r$durum, 1L)
  expect_match(r$json$hata, "islem")
  r <- cli_cagir(list(islem = "grup_ortalamalari_testi", argumanlar = list(y = c(1, 2, NA), gruplar = c(1, 1, 2))))
  expect_equal(r$durum, 1L)
  expect_match(r$json$hata, "eksik")
})
