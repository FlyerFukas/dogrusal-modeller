# kaynaktaki çözümlü örneklerin yeniden hesabı, Bölüm 6-8.

# ---------------------------------------------------------------- Bölüm 6
test_that("B6 doğrusallık: w0 = 42.3, w1 = 9.3, F = 0.0047", {
  s <- dogrusallik_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4)
  yakin(c(s$ek$w0, s$ek$w1), c(42.3, 9.3), 1e-9)
  expect_equal(s$ek$qk, 2531.5)
  yakin(s$deger, 0.0047, 5e-5)
  yakin(s$p, 0.995, 5e-4)
  yakin(s$ek$kritik_F, 3.63)
})

test_that("B6 Tablo 6.1 kestirimleri", {
  s <- dogrusallik_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4)
  yakin(s$ek$dogrusal_kestirimler, c(42.3, 51.6, 60.9, 70.2), 1e-9)
})

test_that("B6 G kodlaması (1..k) C ile denk: d0 = 33, aynı w1 ve F", {
  C <- dogrusallik_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4)
  G <- dogrusallik_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4, puanlar = 1:4)
  yakin(G$ek$w0, 33, 1e-9)
  expect_equal(G$ek$w1, C$ek$w1)
  expect_equal(G$deger, C$deger)
  expect_true(denk_mi(list(U = rep(1, 20), C = dv$B4_SINIF - 1), list(U = rep(1, 20), G = dv$B4_SINIF))$denk)
})

test_that("B6 kesim 6.15 'modeller denk' iddiası duzeltilen (iç içe, denk değil)", {
  dogrusal <- list(U = rep(1, 20), C = dv$B4_SINIF - 1)          # model 6.4
  kategorik <- kategori_vektorleri(dv$B4_SINIF, 1:4)            # model 6.1
  s <- denk_mi(dogrusal, kategorik)
  expect_false(s$denk)
  expect_equal(unname(s$kosullar[3:4]), c(TRUE, FALSE))
  expect_match(s$aciklama, "iç içe")
  expect_false(isTRUE(all.equal(deviance(lm(dv$B4_PUAN ~ dv$B4_SINIF)), deviance(lm(dv$B4_PUAN ~ factor(dv$B4_SINIF))))))
})

test_that("B6 eğilim: F = 15.37, p = 0.001", {
  s <- egilim_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4)
  expect_equal(c(s$ek$qt, s$ek$qk), c(2531.5, 4693.75))
  yakin(s$deger, 15.37)
  yakin(s$p, 0.001, 5e-4)
  yakin(s$ek$kritik_F, 4.41)
  expect_true(any(vapply(s$varsayimlar, function(v) grepl("Doğrusallık", v$ad) && isTRUE(v$saglandi), TRUE)))
})

test_that("B6 P1 daktilo (grup ve doğrusallık)", {
  d <- duzlestir(dv$B6_P1_DAKTILO)
  sira <- names(dv$B6_P1_DAKTILO)
  a <- grup_ortalamalari_testi(d$y, d$grup, sira)
  yakin(a$ek$ortalamalar[["34"]], 8.67)
  yakin(c(a$ek$qt, a$ek$qk), c(24.87, 54.68))
  yakin(a$deger, 3.43)
  yakin(a$p, 0.0143, 5e-4)
  expect_false(varsayimlar_saglandi(a))                     # 38 kelimelik grupta tek gözlem
  b <- dogrusallik_testi(d$y, d$grup, sira)
  yakin(c(b$ek$w0, b$ek$w1), c(9.75, -0.05))
  yakin(b$ek$qk, 54.38)
  yakin(b$deger, 3.96)
  yakin(b$p, 0.0091, 5e-4)
})

# ---------------------------------------------------------------- Bölüm 7
iki <- iki_faktor_cozumle(dv$B4_PUAN, dv$B7_CINSIYET, dv$B4_SINIF, c("k", "e"), 1:4)
okuma <- duzlestir(dv$B7_P1_OKUMA)

test_that("B7 hücre ortalamaları, q = 1175", {
  yakin(iki$hucre_ici_esitlik$ek$hucre_ortalamalari, c(30, 50, 60, 40, 70, 55, 80, 67.5), 1e-9)
  expect_equal(names(iki$hucre_ici_esitlik$ek$hucre_ortalamalari)[1:2], c("X(k,1)", "X(e,1)"))
  expect_equal(iki$hucre_ici_esitlik$ek$qt, 1175)
})

test_that("B7 aynı sınıfta kız / erkek: F = 3.46, p = 0.0423", {
  s <- iki$hucre_ici_esitlik
  expect_equal(s$ek$qk, 2530)
  yakin(s$deger, 3.46)
  yakin(s$p, 0.0423, 5e-4)
})

test_that("B7 etkileşimsizlik: q = 2351.82, F = 4.01, p = 0.0343", {
  s <- iki$etkilesimsizlik
  yakin(s$ek$qk, 2351.82)
  expect_equal(c(s$ek$nt, s$ek$nk), c(8, 5))
  yakin(s$deger, 4.01)
  yakin(s$p, 0.0343, 5e-4)
})

test_that("B7 Tablo 7.1 toplamsal model katsayıları", {
  # Kaynakta sınıf katsayıları erkek düzeyinde, c1 = kız - erkek farkı.
  r <- iki_faktor_cozumle(dv$B4_PUAN, dv$B7_CINSIYET, dv$B4_SINIF, c("e", "k"), 1:4)
  yakin(r$etkilesimsizlik$ek$toplamsal_katsayilar, c(39.45, 48.18, 58.45, 68.73, 6.36))
})

test_that("B7 toplamsal modelde cinsiyet: F = 1.14, etkileşim uyarısı", {
  s <- iki$toplamsal_A
  yakin(s$deger, 1.14)
  yakin(s$p, 0.3025, 0.001)                                 # tam değer 0.3033
  expect_true(any(vapply(s$varsayimlar, function(v) v$ad == "Etkileşimsizlik" && isFALSE(v$saglandi), TRUE)))
})

test_that("B7 P1 hücre modeli", {
  r <- iki_faktor_cozumle(okuma$y, okuma$a, okuma$b, c("k", "e"), c("18", "9", "0"))
  yakin(r$hucre_ici_esitlik$ek$qt, 3.90)
  yakin(r$hucre_ici_esitlik$ek$hucre_ortalamalari[["X(e,18)"]], 3.93)
  yakin(r$hucre_ici_esitlik$ek$hucre_ortalamalari[["X(k,9)"]], 4.08, 0.006)
})

test_that("B7 P1a F duzeltilen (0.44 değil 0.38)", {
  y <- okuma$y
  h <- interaction(factor(okuma$a), factor(okuma$b))
  A <- factor(okuma$a)
  s <- model_karsilastir(lm(y ~ 0 + h), lm(y ~ 0 + A))
  yakin(s$ek$qk, 4.15)
  yakin(s$deger, 0.38)
  yakin(s$p, 0.818, 0.001)                                  # kaynakta 0.8137
})

test_that("B7 P1b F duzeltilen (0.14 değil 0.26)", {
  r <- iki_faktor_cozumle(okuma$y, okuma$a, okuma$b, c("k", "e"), c("18", "9", "0"))
  s <- r$etkilesimsizlik
  yakin(s$ek$toplamsal_katsayilar, c(4.27, 4.10, 4.24, -0.38))
  yakin(s$ek$qk, 3.99)
  yakin(s$deger, 0.26)                                      # kaynakta 0.14
  yakin(s$p, 0.773, 0.001)                                  # kaynakta 0.8701
})

# ---------------------------------------------------------------- Bölüm 8
gruplu <- gruplu_dogrusallik_cozumle(dv$B4_PUAN, dv$B7_CINSIYET, dv$B4_SINIF, c("k", "e"), 1:4, puanlar = 0:3)
okul <- with(duzlestir(dv$B8_P1_OKUL), gruplu_dogrusallik_cozumle(y, a, b, c("k", "ö"), c("d", "o", "y")))

test_that("B8 her cinsiyette doğrusallık: q = 1841.42, F = 1.70", {
  s <- gruplu$dogrusallik
  yakin(s$ek$katsayilar, c(36.67, 44.25, 16.67, 6.70))
  yakin(s$ek$qk, 1841.42)
  yakin(s$deger, 1.70)
  yakin(s$p, 0.2144, 5e-4)
})

test_that("B8 G kodlaması: dk0 = 20, de0 = 37.55, F aynı", {
  s <- gruplu_dogrusallik_cozumle(dv$B4_PUAN, dv$B7_CINSIYET, dv$B4_SINIF, c("k", "e"), 1:4)
  yakin(s$dogrusallik$ek$katsayilar[c("X(k)", "X(e)")], c(20, 37.55))
  yakin(s$dogrusallik$deger, 1.7015, 1e-4)
})

test_that("B8 doğrular aynı: F = 3.0, p = 0.0783", {
  s <- gruplu$dogrular_ayni
  expect_equal(s$ek$qk, 2531.5)
  yakin(s$deger, 3.0)
  yakin(s$p, 0.0783, 5e-4)
})

test_that("B8 paralellik: q = 2355.22, F = 4.46", {
  s <- gruplu$paralellik
  # Kaynağın paralel model katsayıları G kodlamasıyla (1..4); C ile kesişimler 9.79 kayar, F aynı.
  G <- gruplu_dogrusallik_cozumle(dv$B4_PUAN, dv$B7_CINSIYET, dv$B4_SINIF, c("k", "e"), 1:4)$paralellik
  yakin(G$ek$katsayilar, c(35.47, 29.30, 9.79))
  expect_equal(G$deger, s$deger)
  yakin(s$ek$qk, 2355.22)
  yakin(s$deger, 4.46)
  yakin(s$p, 0.0508, 5e-4)
  yakin(s$ek$kritik_F, 4.49)
})

test_that("B8 paralel doğrular çakışık: F = 1.27", {
  s <- gruplu$kesisim_esitligi
  yakin(s$deger, 1.27)
  yakin(s$p, 0.2754, 5e-4)
})

test_that("B8 Şekil 8.1 başlığı duzeltilen (q3 = 2351.82 değil 2531.5)", {
  expect_equal(gruplu$dogrular_ayni$ek$qk, 2531.5)
  expect_gt(abs(gruplu$dogrular_ayni$ek$qk - 2351.82), 1)
})

test_that("B8 P1 okul ve gelir: doğrusallık", {
  s <- okul$dogrusallik
  yakin(c(s$ek$qt, s$ek$qk), c(26.87, 31.77))
  yakin(s$deger, 3.10)
  yakin(s$p, 0.058, 5e-4)
  k <- s$ek$katsayilar
  yakin(k[c("X(k)", "G(k)", "G(ö)")], c(8.76, 0.47, 0.08))
  yakin(k[["X(ö)"]], 10.01, 0.01)
})

test_that("B8 P1a tablo F değeri duzeltilen (4.13 değil 3.28)", {
  yakin(okul$dogrusallik$ek$kritik_F, 3.28)
  yakin(qf(0.95, 1, 34), 4.13)                              # kaynağın yazdığı, yanlış serbestlik
})

test_that("B8 P1c tek doğru", {
  s <- okul$dogrular_ayni
  yakin(s$ek$katsayilar, c(9.26, 0.33))
  yakin(s$ek$qk, 35.53, 0.04)                               # tam değer 35.50 (not yuvarlanmış katsayıyla)
  yakin(s$deger, 2.13, 0.03)
  expect_gt(s$p, 0.05)
})
