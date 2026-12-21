# Her örnek bir de lm kullanmadan, doğrudan matris cebiriyle hesaplanır:
#   b = (X'X)^-1 X'y,  q = |y - Xb|²,  F = ((qk - qt) / (nt - nk)) / (qt / (n - nt)).
# Rank eksik modelde (X'X)^-1 yerine genelleştirilmiş ters kullanılır (kestirim tektir).

matris_q <- function(y, X, ofset = 0) {
  z <- y - ofset
  if (ncol(X) == 0) return(sum(z^2))
  XtX <- crossprod(X)
  b <- if (qr(X)$rank == ncol(X)) solve(XtX, crossprod(X, z)) else MASS::ginv(XtX) %*% crossprod(X, z)
  sum((z - X %*% b)^2)
}

matris_F <- function(y, Xt, Xk, ofset_k = 0) {
  n <- length(y); nt <- qr(Xt)$rank; nk <- if (ncol(Xk)) qr(Xk)$rank else 0
  qt <- matris_q(y, Xt); qk <- matris_q(y, Xk, ofset_k)
  F <- ((qk - qt) / (nt - nk)) / (qt / (n - nt))
  list(qt = qt, qk = qk, F = F, p = pf(F, nt - nk, n - nt, lower.tail = FALSE))
}

kukla <- function(g, sira = unique(g)) sapply(sira, function(l) as.numeric(g == l))

ayni <- function(s, m) {
  expect_equal(s$ek$qt, m$qt, tolerance = 1e-10)
  expect_equal(s$ek$qk, m$qk, tolerance = 1e-10)
  expect_equal(s$deger, m$F, tolerance = 1e-10)
  expect_equal(s$p, m$p, tolerance = 1e-10)
}

y4 <- dv$B4_PUAN; g4 <- dv$B4_SINIF; c4 <- dv$B7_CINSIYET
U20 <- matrix(1, 20, 1)
hucre <- kukla(paste(c4, g4), as.vector(outer(c("k", "e"), 1:4, paste)))

test_that("matris: tek ortalama (a0 = 70)", {
  y <- dv$B2_PUAN
  ayni(tek_ortalama_testi(y, 70), matris_F(y, matrix(1, 6, 1), matrix(0, 6, 0), ofset_k = 70))
})

test_that("model_karsilastir R'ın anova(kisitli, tam) sonucuyla aynı", {
  tam <- lm(y4 ~ 0 + factor(g4)); kisitli <- lm(y4 ~ 1)
  a <- anova(kisitli, tam)
  s <- model_karsilastir(tam, kisitli)
  expect_equal(s$deger, a$F[2], tolerance = 1e-12)
  expect_equal(s$p, a[["Pr(>F)"]][2], tolerance = 1e-12)
})

test_that("matris: iki ve dört grup", {
  y <- dv$B2_PUAN
  ayni(grup_ortalamalari_testi(y, dv$B3_CINSIYET), matris_F(y, kukla(dv$B3_CINSIYET), matrix(1, 6, 1)))
  ayni(grup_ortalamalari_testi(y4, g4), matris_F(y4, kukla(g4), U20))
})

test_that("matris: doğrusallık ve eğilim", {
  L <- cbind(1, g4 - 1)
  ayni(dogrusallik_testi(y4, g4), matris_F(y4, kukla(g4), L))
  ayni(egilim_testi(y4, g4), matris_F(y4, L, U20))
})

test_that("matris: rank eksik tam model (U + bütün kategori vektörleri) aynı F'yi verir", {
  Xt <- cbind(U20, kukla(g4))
  expect_equal(qr(Xt)$rank, 4L)
  ayni(grup_ortalamalari_testi(y4, g4), matris_F(y4, Xt, U20))
})

test_that("matris: iki faktör (hücre, toplamsal, tek faktör)", {
  B <- kukla(g4, 1:4); A_e <- as.numeric(c4 == "e")
  top <- cbind(B, A_e)
  r <- iki_faktor_cozumle(y4, c4, g4, c("k", "e"), 1:4)
  ayni(r$hucre_ici_esitlik, matris_F(y4, hucre, B))
  ayni(r$etkilesimsizlik, matris_F(y4, hucre, top))
  ayni(r$toplamsal_A, matris_F(y4, top, B))
  ayni(r$toplamsal_B, matris_F(y4, top, kukla(c4, c("k", "e"))))
})

test_that("matris: gruplu doğrusallık ve paralellik", {
  XA <- kukla(c4, c("k", "e")); G <- g4 - 1
  ayri <- cbind(XA, XA * G); paralel <- cbind(XA, G); tek <- cbind(1, G)
  r <- gruplu_dogrusallik_cozumle(y4, c4, g4, c("k", "e"), 1:4, puanlar = 0:3)
  ayni(r$dogrusallik, matris_F(y4, hucre, ayri))
  ayni(r$dogrular_ayni, matris_F(y4, ayri, tek))
  ayni(r$paralellik, matris_F(y4, ayri, paralel))
  ayni(r$kesisim_esitligi, matris_F(y4, paralel, tek))
  b <- solve(crossprod(ayri), crossprod(ayri, y4))
  expect_equal(unname(unlist(r$dogrusallik$ek$katsayilar)), as.numeric(b), tolerance = 1e-10)
})

test_that("matris: Bölüm 7 problem 1 ve Bölüm 8 problem 1", {
  o <- duzlestir(dv$B7_P1_OKUMA)
  H <- kukla(o$grup)
  ayni(model_karsilastir(lm(o$y ~ 0 + H), lm(o$y ~ 0 + kukla(o$a))), matris_F(o$y, H, kukla(o$a)))
  k <- duzlestir(dv$B8_P1_OKUL)
  XA <- kukla(k$a, c("k", "ö")); G <- match(k$b, c("d", "o", "y"))
  r <- gruplu_dogrusallik_cozumle(k$y, k$a, k$b, c("k", "ö"), c("d", "o", "y"))
  ayni(r$dogrusallik, matris_F(k$y, kukla(k$grup), cbind(XA, XA * G)))
  ayni(r$dogrular_ayni, matris_F(k$y, cbind(XA, XA * G), cbind(1, G)))
})

test_that("matris: dogrusal_kisit C·b = d örnek kısıtlarını üretir", {
  tam <- lm(y4 ~ 0 + factor(g4))
  esit <- dogrusal_kisit(tam, rbind(c(1, -1, 0, 0), c(0, 1, -1, 0), c(0, 0, 1, -1)))
  expect_equal(deviance(esit), 4693.75)
  dogru <- dogrusal_kisit(tam, rbind(c(1, -2, 1, 0), c(0, 1, -2, 1)))
  expect_equal(deviance(dogru), 2531.5)
  ayni(model_karsilastir(tam, dogru), matris_F(y4, kukla(g4), cbind(1, g4)))
  y <- dv$B2_PUAN
  sabit <- dogrusal_kisit(lm(y ~ 1), matrix(1), 70)
  expect_equal(deviance(sabit), 1900)
  # Toplamsal model = hücre modelinde "her sınıfta k - e farkı aynı" (3 kısıt).
  ht <- lm(y4 ~ 0 + hucre)
  C <- rbind(c(1, -1, -1, 1, 0, 0, 0, 0), c(0, 0, 1, -1, -1, 1, 0, 0), c(0, 0, 0, 0, 1, -1, -1, 1))
  expect_equal(deviance(dogrusal_kisit(ht, C)), matris_q(y4, cbind(kukla(g4, 1:4), c4 == "e")), tolerance = 1e-10)
})
