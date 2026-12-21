# Hatalı girdi, eksik değer politikası, sözleşme ve köşe durumları.

y4 <- dv$B4_PUAN; g4 <- dv$B4_SINIF

test_that("eksik değer: hata varsayılan, dusur açıkça çıkarır", {
  y <- c(y4[1:19], NA)
  expect_error(grup_ortalamalari_testi(y, g4), "eksik")
  s <- grup_ortalamalari_testi(y, g4, eksik = "dusur")
  expect_equal(s$ek$n, 19)
  expect_match(s$yorum, "1 eksik gözlem çıkarıldı")
  g <- g4; g[3] <- NA
  expect_error(grup_ortalamalari_testi(y4, g), "eksik")
  expect_error(grup_ortalamalari_testi(y4, g4, eksik = "sessiz"), "eksik şu değerlerden")
})

test_that("formul_karsilastir eksik satırı iki modelden birlikte atar", {
  v <- data.frame(y = y4, s = factor(g4), x = c(NA, 1:19))
  expect_error(formul_karsilastir(y ~ 0 + s, y ~ x, v), "eksik")
  s <- formul_karsilastir(y ~ 0 + s + x, y ~ x, v, eksik = "dusur")
  expect_equal(s$ek$n, 19)
  # Formülde olmayan sütundaki eksik değer satır düşürmez.
  expect_equal(formul_karsilastir(y ~ 0 + s, y ~ 1, v)$ek$n, 20)
  expect_error(formul_karsilastir(y ~ 0 + z, y ~ 1, v), "Veride olmayan")
})

test_that("iç içe olmayan modeller reddedilir", {
  x <- seq_along(y4)
  expect_error(model_karsilastir(lm(y4 ~ factor(g4)), lm(y4 ~ x)), "içinde değil")
  expect_false(ic_ice_mi(lm(y4 ~ factor(g4)), lm(y4 ~ x)))
  expect_true(ic_ice_mi(lm(y4 ~ factor(g4)), lm(y4 ~ 1)))
})

test_that("farklı y, sıfır serbestlik ve tam uyum hataları", {
  expect_error(model_karsilastir(lm(y4 ~ 1), lm(rev(y4) ~ 1)), "aynı ilgi vektörü")
  expect_error(model_karsilastir(lm(y4 ~ factor(g4)), lm(y4 ~ 0 + factor(g4))), "daraltmıyor")
  y <- c(1, 2, 3)
  expect_error(model_karsilastir(lm(y ~ factor(1:3)), lm(y ~ 1)), "Payda")
  y <- c(5, 5, 7, 7)
  expect_error(model_karsilastir(lm(y ~ factor(c(1, 1, 2, 2))), lm(y ~ 1)), "sıfır")
})

test_that("sıra ve puan denetimleri", {
  expect_error(grup_ortalamalari_testi(y4, g4, sira = 1:3), "sırada olmayan")
  expect_error(grup_ortalamalari_testi(y4, g4, sira = 1:5), "gözlem yok")
  expect_error(dogrusallik_testi(y4, g4, puanlar = 1:3), "4 sayısal puan")
  expect_error(dogrusallik_testi(y4, g4, puanlar = c(1, 1, 2, 3)), "farklı")
  expect_error(dogrusallik_testi(y4[1:10], g4[1:10]), "üç kategori")
  expect_error(grup_ortalamalari_testi(y4, rep(1, 20)), "iki grup")
  expect_error(iki_faktor_cozumle(y4, rep("k", 20), g4), "iki düzeyi")
  expect_error(veri_temizle(letters[1:3]), "sayısal")
})

test_that("dogrusal_kisit hataları", {
  y <- dv$B2_PUAN
  X <- kategori_vektorleri(dv$B3_CINSIYET)
  M <- cbind(1, X$`X(k)`, X$`X(e)`)
  m <- lm(y ~ 0 + M)
  expect_error(dogrusal_kisit(m, c(0, 1, 0)), "sınanamaz")
  expect_equal(deviance(dogrusal_kisit(m, c(0, 1, -1))), 550)      # ak = ae kestirilebilir
  expect_error(dogrusal_kisit(m, c(1, 0)), "3 sütunu")
  expect_error(dogrusal_kisit(lm(y ~ 1), rbind(1, 1), c(1, 2)), "çelişkili")
})

test_that("vektör yardımcıları", {
  expect_null(bilesen_olarak_yaz(c(1, 2, 3), list(a = c(1, 1, 1))))
  expect_equal(toplam_vektoru(3), c(1, 1, 1))
  expect_error(toplam_vektoru(0))
  expect_error(kategori_vektorleri(c("a", NA)), "eksik")
  X <- kategori_vektorleri(c("a", "b", "a"))
  expect_equal(Reduce(`+`, X), c(1, 1, 1))
  expect_output(print(alt_kumelere_ayir(dv$B5_ORNEK)), "p = 3")
})

test_that("sonuc sözleşmesi cikarimsal ile aynı alanlar", {
  s <- grup_ortalamalari_testi(y4, g4)
  expect_s3_class(s, "sonuc")
  expect_named(sozluk(s), c("yontem", "istatistik_adi", "deger", "se", "guven_araligi", "guven_duzeyi", "p",
                            "etki", "varsayimlar", "yorum", "ek"), ignore.order = TRUE)
  expect_named(s$varsayimlar[[1]], c("ad", "saglandi", "aciklama", "oneri"))
  j <- jsonlite::fromJSON(sonuc_json(s), simplifyVector = FALSE)
  expect_equal(j$deger, s$deger, tolerance = 1e-12)
  expect_null(j$ek$tam)
  expect_null(j$se)
  expect_true(is.null(j$varsayimlar[[3]]$saglandi))           # bağımsızlık: NA -> null
  expect_output(print(s), "Yorum:")
  expect_output(print(iki_faktor_cozumle(y4, dv$B7_CINSIYET, g4)), "== etkilesimsizlik ==")
  t <- tek_ortalama_testi(dv$B2_PUAN, 70)
  expect_equal(t$guven_araligi, unname(t.test(dv$B2_PUAN, mu = 70)$conf.int[1:2]))
  expect_output(print(t), "güven aralığı")
})

test_that("varsayım yardımcıları", {
  expect_true(is.na(normallik(c(1, 2))$saglandi))
  expect_false(normallik(rep(1, 10))$saglandi)
  set.seed(1)
  expect_false(normallik(rexp(200))$saglandi)
  expect_false(esit_varyans(c(rnorm(50), rnorm(50, sd = 10)), rep(1:2, each = 50))$saglandi)
  expect_true(is.na(esit_varyans(1:3, c(1, 2, 2))$saglandi))
  s <- model_karsilastir(lm(c(1, 3, 2, 5, 4, 6) ~ factor(c(1, 1, 2, 2, 3, 3))), lm(c(1, 3, 2, 5, 4, 6) ~ 1))
  expect_true(any(grepl("Yeterli hata", uyarilar(s))))
  expect_equal(eta_kare_yorumu(c(0.005)), "önemsiz")
  expect_equal(eta_kare_yorumu(0.2), "büyük")
})
