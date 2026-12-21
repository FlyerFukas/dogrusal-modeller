# kaynaktaki çözümlü örneklerin yeniden hesabı, Bölüm 1-5.
# Tutanlar kaynağın değeriyle (yuvarlamaya izin vererek) karşılaştırılır. Tutmayanların
# adında "duzeltilen" var: kaynakta yazanın yanlış olduğunu ve doğru değeri kanıtlar.
# Ayrıntı: dokuman/kaynak.

# ---------------------------------------------------------------- Bölüm 1
test_that("B1 P2 vektör işlemleri", {
  X <- dv$B1_P2_X; Y <- dv$B1_P2_Y
  expect_equal(X + Y, c(12, 14, 16))
  expect_equal(X - Y, c(-6, -2, 2))
  expect_equal(3 * X - 2 * Y, c(-9, 2, 13))
  expect_equal((X + Y) / 2, c(6, 7, 8))
})

test_that("B1 P1 farklı boyutlu vektörler bileşene giremez", {
  expect_error(dogrusal_bilesen(c(1, 1), list(rep(1, 4), rep(1, 5))), "eşit")
})

test_that("iç çarpım duzeltilen (kaynakta 30, doğrusu -30)", {
  expect_equal(sum(dv$B1_P6_X * dv$B1_P6_Y), -30)
})

test_that("B1 P7 dış çarpım", {
  expect_equal(unname(outer(dv$B1_P7_X, dv$B1_P7_Y)), rbind(c(42, 24, 6), c(35, 20, 5), c(14, 8, 2)))
})

test_that("B1 P8a ve P8c", {
  p <- dv$B1_P8
  expect_equal(p$a * p$X + p$c * p$Y, c(2, 4, -1, -3, 10))
  expect_equal(p$X - p$c * p$X, c(6, 4, 2, 0, 12))
})

test_that("B1 P8b duzeltilen (dört eleman yanlış)", {
  p <- dv$B1_P8
  s <- dogrusal_bilesen(c(p$b, p$a, p$c, p$d), list(p$X, p$Y, p$Z, p$W))
  expect_equal(s, c(10.5, 10, 0.5, 17, 26))
  expect_equal(sum(s != c(10.5, -8, 12.5, -13, -16)), 4)
})

test_that("B1 P8d duzeltilen (ikinci eleman 7.5 değil 7)", {
  p <- dv$B1_P8
  expect_equal(p$c * p$X - p$b * p$Z + p$d * p$W, c(-2.5, 7, -7, 13, 14))
})

test_that("B1 P9 doğrusal bileşen", {
  p <- dv$B1_P9
  yakin(dogrusal_bilesen(c(p$k1, p$k2), list(p$X, p$Y)), c(196, 183.2, 285.6), 1e-9)
})

test_that("B1 P10 verilen Y ile çözümdeki Y farklı duzeltilen", {
  p <- dv$B1_P10
  expect_equal(dogrusal_bilesen(p$k, list(p$X, p$Y_cozumde, p$Z, p$W)), c(97, 78, 87, 71, 151, 80))
  expect_equal(dogrusal_bilesen(p$k, list(p$X, p$Y_verilen, p$Z, p$W)), c(57, 38, 47, 31, 71, 80))
})

# ---------------------------------------------------------------- Bölüm 2
test_that("B2 en küçük kareler değeri ortalama, q = 550", {
  m <- lm(dv$B2_PUAN ~ 1)
  expect_equal(unname(coef(m)), 55)
  expect_equal(deviance(m), 550)
})

test_that("B2 Tablo 2.1 doğru satırlar", {
  t <- dv$B2_TABLO_2_1
  dogru <- t[names(t) != "68"]
  expect_equal(ykt_tara(dv$B2_PUAN, as.numeric(names(dogru))), dogru)
})

test_that("B2 Tablo 2.1 a0 = 68 duzeltilen (1150 değil 1564)", {
  expect_equal(unname(ykt_tara(dv$B2_PUAN, 68)), 1564)
  expect_equal(unname(dv$B2_TABLO_2_1["68"]), 1150)
})

test_that("B5 Tablo 5.1 b0 = 34 duzeltilen (T = 2U ile aynı hata)", {
  expect_equal(ykt(dv$B2_PUAN, 34 * rep(2, 6)), 1564)
})

test_that("B2 a0 = 70 iddiası: q = 1900, F = 12.27, p = 0.017", {
  s <- tek_ortalama_testi(dv$B2_PUAN, 70)
  expect_equal(s$ek$qk, 1900)
  yakin(s$deger, 12.27)
  yakin(s$p, 0.017, 5e-4)
  yakin(s$ek$kritik_F, 6.61)
  expect_equal(c(s$ek$sd1, s$ek$sd2), c(1, 5))
  expect_equal(s$deger, unname(t.test(dv$B2_PUAN, mu = 70)$statistic)^2)
})

test_that("B2 P1 zeka", {
  s <- tek_ortalama_testi(dv$B2_P1_ZEKA, 100)
  expect_equal(s$ek$ortalama, 115)
  expect_equal(c(s$ek$qt, s$ek$qk), c(1800, 4500))
  expect_lt(s$p, 0.05)
})

test_that("B2 P2 pi q2 duzeltilen (0.000002 değil 0.000022)", {
  y <- dv$B2_P2_PI
  yakin(ykt(y, 3.140), 0.000022, 1e-12)
  yakin(ykt(y, 3.142), 0.000006, 1e-12)                    # kaynağın q1'i yuvarlanmış ortalamada
  yakin(deviance(lm(y ~ 1)), 5.3333e-6, 1e-9)               # gerçek en küçük
  yakin(tek_ortalama_testi(y, 3.140)$p, 0.0108, 5e-4)       # karar yine doğru
})

# ---------------------------------------------------------------- Bölüm 3
test_that("B3 Tablo 3.1 doğru satırlar", {
  t <- dv$B3_TABLO_3_1
  k <- dv$B3_CINSIYET == "k"
  for (i in which(!(t$ak == 40 & t$ae == 40)))
    expect_equal(ykt(dv$B2_PUAN, ifelse(k, t$ak[i], t$ae[i])), t$q[i])
})

test_that("B3 Tablo 3.1 ak = ae = 40 duzeltilen (1375 değil 1900)", {
  expect_equal(ykt(dv$B2_PUAN, rep(40, 6)), 1900)
  t <- dv$B3_TABLO_3_1
  expect_equal(t$q[t$ak == 40 & t$ae == 40], 1375)
})

test_that("B3 kız / erkek: qt = 400, qk = 550, F = 1.5", {
  s <- grup_ortalamalari_testi(dv$B2_PUAN, dv$B3_CINSIYET, c("k", "e"))
  expect_equal(s$ek$ortalamalar, list(k = 50, e = 60))
  expect_equal(c(s$ek$qt, s$ek$qk), c(400, 550))
  expect_equal(s$deger, 1.5)
  yakin(s$p, 0.2879, 5e-5)
  yakin(s$ek$kritik_F, 7.71)
})

test_that("B3 P1 'önemli derecede farklı' kararı duzeltilen", {
  d <- duzlestir(dv$B3_P1)
  s <- grup_ortalamalari_testi(d$y, d$grup)
  yakin(s$ek$ortalamalar, c(64, 68), 1e-9)
  expect_equal(s$ek$qt, 162)
  yakin(s$ek$qk, 208.67)                                    # kaynakta 208.68
  yakin(s$deger, 2.88)
  yakin(s$p, 0.1205, 5e-4)
  expect_gt(s$p, 0.05)
})

test_that("B3 P2 'anlamlı' kararı duzeltilen", {
  d <- duzlestir(dv$B3_P2)
  s <- grup_ortalamalari_testi(d$y, d$grup)
  expect_equal(c(s$ek$qt, s$ek$qk), c(180, 270))
  expect_equal(s$deger, 4)
  yakin(s$p, 0.0805, 5e-4)
  expect_gt(s$p, 0.05)
})

# ---------------------------------------------------------------- Bölüm 4
test_that("B4 Tablo 4.1 beklenen değerler", {
  E <- vapply(dv$B4_TABLO_4_1_F, function(f) beklenen_deger(dv$B4_TABLO_4_1_PUAN, f), 0)
  yakin(E, c(47.56, 48.29, 54.38, 50.29))
  expect_equal(unname(vapply(dv$B4_TABLO_4_1_F, sum, 0)), c(100, 200, 400, 250))
})

test_that("B4 dört sınıf: qt = 2530, qk = 4693.75, F = 4.56", {
  s <- grup_ortalamalari_testi(dv$B4_PUAN, dv$B4_SINIF, 1:4)
  expect_equal(unname(unlist(s$ek$ortalamalar)), c(42, 52, 61, 70))
  expect_equal(c(s$ek$qt, s$ek$qk), c(2530, 4693.75))
  yakin(s$deger, 4.56)
  yakin(s$p, 0.017, 5e-4)
  yakin(s$ek$kritik_F, 3.24)
  expect_equal(s$deger, unname(summary(aov(dv$B4_PUAN ~ factor(dv$B4_SINIF)))[[1]][1, "F value"]))
})

test_that("B4 P1 rejim", {
  d <- duzlestir(dv$B4_P1_REJIM)
  s <- grup_ortalamalari_testi(d$y, d$grup)
  yakin(s$ek$ortalamalar, c(5.6, 13, 18.5, 7.6), 1e-9)
  yakin(s$ek$qt, 53.4, 1e-9)
  yakin(s$ek$qk, 490.24)
  yakin(s$deger, 35.43, 0.03)                               # not ara değerleri yuvarlamış (35.45)
  expect_lt(s$p, 1e-5)
  yakin(s$ek$kritik_F, 3.41)
})

test_that("B4 P2 yöntem", {
  d <- duzlestir(dv$B4_P2_YONTEM)
  s <- grup_ortalamalari_testi(d$y, d$grup)
  yakin(s$ek$ortalamalar, c(4, 5.6, 3.8), 1e-9)
  yakin(s$ek$qt, 60, 1e-9)
  yakin(s$ek$qk, 79.47)
  yakin(s$deger, 4.39, 0.015)                               # tam değer 4.38
  yakin(s$p, 0.0223, 5e-4)
})

# ---------------------------------------------------------------- Bölüm 5
test_that("B5 T = 2U denk model", {
  y <- dv$B2_PUAN
  T <- rep(2, 6)
  m1 <- lm(y ~ 1)
  m2 <- lm(y ~ 0 + T)
  expect_equal(unname(coef(m2)), 27.5)
  expect_equal(deviance(m2), deviance(m1))
  expect_equal(unname(fitted(m1)), unname(fitted(m2)))
  expect_true(denk_mi(list(U = rep(1, 6)), list(T = T))$denk)
})

test_that("B5 üç vektörlü model sonsuz çözümlü, kestirimler tek", {
  y <- dv$B2_PUAN
  X <- kategori_vektorleri(dv$B3_CINSIYET, c("k", "e"))
  M <- cbind(U = 1, X$`X(k)`, X$`X(e)`)
  expect_equal(bagimsiz_sayisi(M), 2L)
  m <- lm(y ~ 0 + M)
  expect_equal(m$rank, 2L)
  expect_equal(deviance(m), 400)
  for (cozum in list(c(70, -20, -10), c(62, -12, -2), c(-100, 150, 160), c(100, -50, -40),
                     c(10, 40, 50), c(0, 50, 60), c(33, 17, 27), c(55, -5, 5)))
    expect_equal(ykt(y, M %*% cozum), 400)
})

test_that("B5 kesim 5.9 bağımsızlar / fazlalıklar, iki sıra", {
  a <- alt_kumelere_ayir(dv$B5_ORNEK)
  expect_equal(a$bagimsizlar, c("U", "X(1)", "X(3)"))
  yakin(a$fazlaliklar$`X(2)`, c(1, -1), 1e-9)
  yakin(a$fazlaliklar$`X(4)`, c(9, 0, 1), 1e-9)
  b <- alt_kumelere_ayir(dv$B5_ORNEK, c("X(4)", "X(3)", "X(2)", "X(1)", "U"))
  expect_equal(b$bagimsizlar, c("X(4)", "X(3)", "X(2)"))
  yakin(b$fazlaliklar$`X(1)`, c(1 / 9, -1 / 9, -1), 1e-9)
  yakin(b$fazlaliklar$U, c(1 / 9, -1 / 9, 0), 1e-9)
  expect_equal(a$p, b$p)
  expect_equal(a$p, 3L)
})

test_that("B5 kesim 5.9 'a1 = 2, a2 = -2' ikinci yazılış duzeltilen", {
  U <- dv$B5_ORNEK$U; X1 <- dv$B5_ORNEK$`X(1)`; X2 <- dv$B5_ORNEK$`X(2)`
  expect_equal(U - X1, X2)
  expect_false(isTRUE(all.equal(2 * U - 2 * X1, X2)))
  yakin(bilesen_olarak_yaz(X2, list(U = U, `X(1)` = X1)), c(1, -1), 1e-9)
})

test_that("B5 problem 1 ve 4", {
  a <- alt_kumelere_ayir(dv$B5_PROBLEM)
  expect_equal(a$bagimsizlar, c("U", "R(1)", "C(1)", "C(2)"))
  yakin(a$fazlaliklar$`R(2)`, c(1, -1), 1e-9)
  yakin(a$fazlaliklar$`C(3)`, c(1, 0, -1, -1), 1e-9)
  b <- alt_kumelere_ayir(dv$B5_PROBLEM, c("C(3)", "C(2)", "C(1)", "R(2)", "R(1)", "U"))
  expect_equal(b$bagimsizlar, c("C(3)", "C(2)", "C(1)", "R(2)"))
  yakin(b$fazlaliklar$`R(1)`, c(1, 1, 1, -1), 1e-9)
  expect_equal(a$p, 4L)
  expect_equal(b$p, 4L)
})

test_that("B5 problem 7 serbestlik", {
  P <- dv$B5_PROBLEM
  expect_equal(bagimsiz_sayisi(P), 4L)
  expect_equal(bagimsiz_sayisi(P[c("U", "R(1)", "R(2)")]), 2L)
})

test_that("B5 problem 8 denk modeller", {
  P <- dv$B5_PROBLEM
  m2 <- P[c("U", "R(1)", "C(1)", "C(2)")]
  m3 <- P[c("R(2)", "C(1)", "C(2)", "C(3)")]
  m4 <- P[c("U", "R(1)", "R(2)", "C(1)")]
  expect_true(denk_mi(P, m2)$denk)
  expect_true(denk_mi(P, m3)$denk)
  expect_true(denk_mi(m2, m3)$denk)
  s <- denk_mi(P, m4)
  expect_false(s$denk)
  expect_equal(bagimsiz_sayisi(m4), 3L)
  expect_match(s$aciklama, "iç içe")
})
