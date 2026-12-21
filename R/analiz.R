# Hazır testler. Her biri tam ve kısıtlı modeli lm ile
# kurar, model_karsilastir ile sınar ve yönteme özgü ara değerleri ek'e koyar.

#' Frekans tablosundan beklenen değer (Tablo 4.1 hesabı)
#' @param degerler Değerler.
#' @param frekans Frekanslar.
#' @export
beklenen_deger <- function(degerler, frekans) {
  if (length(degerler) != length(frekans)) stop("Değer ve frekans sayısı eşit olmalı.", call. = FALSE)
  if (any(frekans < 0) || sum(frekans) <= 0) stop("Frekanslar negatif olamaz, toplamı pozitif olmalı.", call. = FALSE)
  sum(degerler * frekans) / sum(frekans)
}

faktor_yap <- function(etiketler, sira = NULL, ad = "gruplar") {
  if (is.null(sira)) sira <- if (is.factor(etiketler)) levels(etiketler) else unique(etiketler)
  sira <- as.character(sira)
  e <- as.character(etiketler)
  disarida <- setdiff(unique(e), sira)
  if (length(disarida)) stop(sprintf("%s içinde sırada olmayan kategori(ler): %s", ad, paste(disarida, collapse = ", ")), call. = FALSE)
  bos <- setdiff(sira, unique(e))
  if (length(bos)) stop(sprintf("Sıradaki kategori(ler)de gözlem yok: %s", paste(bos, collapse = ", ")), call. = FALSE)
  factor(e, levels = sira)
}

adli_liste <- function(x, adlar = names(x)) stats::setNames(as.list(as.numeric(x)), adlar)

tek_gozlem_varsayimi <- function(g) {
  n <- table(g)
  if (all(n >= 2)) return(NULL)
  varsayim("Grup başına en az iki gözlem", FALSE,
           sprintf("Tek gözlemli grup(lar): %s. O grubun ortalaması tek değerdir, yanılgı varyansına katkısı yok.",
                   paste(names(n)[n < 2], collapse = ", ")),
           "Tek gözlemli grubu komşu grupla birleştirin ya da daha fazla gözlem toplayın.")
}

ekle_varsayim <- function(s, v) {
  if (is.null(v)) return(s)
  s$varsayimlar[[length(s$varsayimlar) + 1]] <- v
  if (isFALSE(v$saglandi)) s$yorum <- paste0(s$yorum, " Dikkat: ", v$ad, " varsayımı bozuldu.")
  s
}

#' Tek ortalama testi: Y = a0·U + E, H0: a0 = deger (Bölüm 2)
#'
#' Kısıtlı model a0'ı sabitler (lm'de offset). F = t².
#' @param y İlgi vektörü.
#' @param deger İddia edilen ortalama.
#' @param alfa Anlamlılık düzeyi.
#' @param guven_duzeyi Ortalamanın güven aralığı düzeyi.
#' @param eksik "hata" ya da "dusur".
#' @export
tek_ortalama_testi <- function(y, deger, alfa = 0.05, guven_duzeyi = 0.95, eksik = "hata") {
  tv <- veri_temizle(y, eksik = eksik)
  y <- tv$y
  n <- length(y)
  if (n < 2) stop("En az iki gözlem gerekli.", call. = FALSE)
  ofset <- rep(deger, n)
  tam <- stats::lm(y ~ 1)
  kisitli <- stats::lm(y ~ 0 + offset(ofset))
  s <- model_karsilastir(tam, kisitli, hipotez = sprintf("a0 = %g", deger), alfa = alfa)
  ort <- mean(y)
  se <- stats::sd(y) / sqrt(n)
  tk <- stats::qt(1 - (1 - guven_duzeyi) / 2, n - 1)
  s$yontem <- "Tek ortalama testi (Y = a0·U + E, H0: a0 = d)"
  s$se <- se
  s$guven_araligi <- c(ort - tk * se, ort + tk * se)
  s$guven_duzeyi <- guven_duzeyi
  s$ek$ortalama <- ort
  s$ek$cohen_d <- (ort - deger) / stats::sd(y)
  s$yorum <- paste0(sprintf("Ortalama %.4g, iddia edilen %g, Cohen d = %.2f. ", ort, deger, s$ek$cohen_d),
                    s$yorum, dusurme_notu(tv$dusen))
  s
}

#' Grup ortalamalarının eşitliği: Y = a1·X(1) + ... + ak·X(k) + E, H0: a1 = ... = ak (Bölüm 3-4)
#'
#' @param y İlgi vektörü.
#' @param gruplar Grup etiketleri.
#' @param sira Grup sırası.
#' @param alfa Anlamlılık düzeyi.
#' @param eksik "hata" ya da "dusur".
#' @return sonuc; ek$ortalamalar, ek$omega2.
#' @export
grup_ortalamalari_testi <- function(y, gruplar, sira = NULL, alfa = 0.05, eksik = "hata") {
  tv <- veri_temizle(y, gruplar, eksik = eksik)
  y <- tv$y
  g <- faktor_yap(tv$etiketler[[1]], sira)
  k <- nlevels(g)
  if (k < 2) stop("En az iki grup gerekli.", call. = FALSE)
  tam <- stats::lm(y ~ 0 + g)
  kisitli <- stats::lm(y ~ 1)
  s <- model_karsilastir(tam, kisitli, hipotez = "tüm grup ortalamaları eşit", alfa = alfa, gruplar = g)
  ort <- tapply(y, g, mean)
  mse <- s$ek$qt / s$ek$sd2
  s$yontem <- "Grup ortalamalarının eşitliği (tek yönlü varyans analizi)"
  s$ek$ortalamalar <- adli_liste(ort)
  s$ek$grup_n <- adli_liste(table(g))
  s$ek$omega2 <- max(0, (s$ek$qk - s$ek$qt - (k - 1) * mse) / (s$ek$qk + mse))
  s$yorum <- paste0("Grup ortalamaları: ", paste(sprintf("%s = %.4g", names(ort), ort), collapse = ", "), ". ",
                    s$yorum, dusurme_notu(tv$dusen))
  ekle_varsayim(s, tek_gozlem_varsayimi(g))
}

sirali_hazirla <- function(y, gruplar, sira, puanlar, eksik, varsayilan) {
  tv <- veri_temizle(y, gruplar, eksik = eksik)
  g <- faktor_yap(tv$etiketler[[1]], sira)
  k <- nlevels(g)
  if (is.null(puanlar)) puanlar <- varsayilan(k)
  if (!is.numeric(puanlar) || length(puanlar) != k) stop(sprintf("%d kategori için %d sayısal puan gerekli.", k, k), call. = FALSE)
  if (anyDuplicated(puanlar)) stop("Puanlar birbirinden farklı olmalı.", call. = FALSE)
  list(y = tv$y, g = g, k = k, puanlar = stats::setNames(puanlar, levels(g)), p = puanlar[as.integer(g)], dusen = tv$dusen)
}

#' Doğrusallık testi: H0 a(i) = w0 + w1·puan(i) (Bölüm 6)
#'
#' Varsayılan puanlar klasik C kodlaması (0, 1, ..., k-1); G kodlaması (1..k)
#' aynı F'yi verir, yalnız w0 değişir.
#' @param y İlgi vektörü.
#' @param gruplar Sıralı kategori etiketleri.
#' @param sira Kategori sırası.
#' @param puanlar Kategorilere verilen sayısal değerler.
#' @param alfa Anlamlılık düzeyi.
#' @param eksik "hata" ya da "dusur".
#' @return sonuc; ek$w0, ek$w1, ek$dogrusal_kestirimler.
#' @export
dogrusallik_testi <- function(y, gruplar, sira = NULL, puanlar = NULL, alfa = 0.05, eksik = "hata") {
  h <- sirali_hazirla(y, gruplar, sira, puanlar, eksik, function(k) seq_len(k) - 1)
  if (h$k < 3) stop("Doğrusallık testi en az üç kategori ister (iki noktadan her zaman bir doğru geçer).", call. = FALSE)
  y <- h$y; g <- h$g; p <- h$p
  tam <- stats::lm(y ~ 0 + g)
  kisitli <- stats::lm(y ~ p)
  s <- model_karsilastir(tam, kisitli, hipotez = "ortalamalar puanla doğrusal artar / azalır", alfa = alfa, gruplar = g)
  w <- stats::coef(kisitli)
  s$yontem <- "Doğrusallık testi (sıralı kategoriler)"
  s$ek$w0 <- unname(w[1])
  s$ek$w1 <- unname(w[2])
  s$ek$puanlar <- adli_liste(h$puanlar)
  s$ek$dogrusal_kestirimler <- adli_liste(w[1] + w[2] * h$puanlar, levels(g))
  s$ek$ortalamalar <- adli_liste(tapply(y, g, mean))
  s$yorum <- paste0(sprintf("Doğru: %.4g + %.4g·puan. ", w[1], w[2]), s$yorum, dusurme_notu(h$dusen))
  ekle_varsayim(s, tek_gozlem_varsayimi(g))
}

#' Eğilim testi: doğrusal modelde H0 w1 = 0 (Bölüm 6)
#'
#' Doğrusal model doğru varsayılır; en az üç kategori varsa doğrusallık da sınanıp varsayım olarak eklenir.
#' @inheritParams dogrusallik_testi
#' @export
egilim_testi <- function(y, gruplar, sira = NULL, puanlar = NULL, alfa = 0.05, eksik = "hata") {
  h <- sirali_hazirla(y, gruplar, sira, puanlar, eksik, function(k) seq_len(k) - 1)
  y <- h$y; g <- h$g; p <- h$p
  tam <- stats::lm(y ~ p)
  kisitli <- stats::lm(y ~ 1)
  s <- model_karsilastir(tam, kisitli, hipotez = "w1 = 0 (eğilim yok)", alfa = alfa, gruplar = g)
  w <- stats::coef(tam)
  s$yontem <- "Eğilim testi (doğrusal modelde eğim sıfır mı)"
  s$ek$w0 <- unname(w[1])
  s$ek$w1 <- unname(w[2])
  s$yorum <- paste0(sprintf("Eğim w1 = %.4g (puan başına). ", w[2]), s$yorum, dusurme_notu(h$dusen))
  if (h$k >= 3) {
    d <- dogrusallik_testi(y, g, levels(g), unname(h$puanlar), alfa)
    s <- ekle_varsayim(s, varsayim("Doğrusallık (tam model doğru)", d$p >= alfa,
      sprintf("Doğrusallık testi F = %.4g, p = %.4g.", d$deger, d$p),
      "Doğrusallık reddedildi: eğilim yerine grup ortalamalarının eşitliği testini kullanın."))
  }
  s
}

#' Sonuç listesi yazdırma
#' @param x sonuc_listesi.
#' @param ... Kullanılmaz.
#' @export
print.sonuc_listesi <- function(x, ...) {
  for (ad in names(x)) {
    cat("==", ad, "==\n")
    print(x[[ad]])
  }
  invisible(x)
}

iki_hazirla <- function(y, a, b, sira_a, sira_b, eksik) {
  tv <- veri_temizle(y, a, b, eksik = eksik)
  A <- faktor_yap(tv$etiketler[[1]], sira_a, "a")
  B <- faktor_yap(tv$etiketler[[2]], sira_b, "b")
  if (nlevels(A) < 2 || nlevels(B) < 2) stop("Her iki özelliğin de en az iki düzeyi olmalı.", call. = FALSE)
  h <- interaction(A, B, sep = ",", drop = FALSE)
  list(y = tv$y, A = A, B = B, h = h, dusen = tv$dusen)
}

hucre_ozeti <- function(y, h) {
  n <- table(h)
  bos <- names(n)[n == 0]
  ort <- tapply(y, h, mean)
  list(ortalamalar = adli_liste(ort, sprintf("X(%s)", names(ort))), n = adli_liste(n, sprintf("X(%s)", names(n))),
       varsayim = if (length(bos)) varsayim("Her hücrede gözlem", FALSE,
                                            sprintf("Boş hücre(ler): %s; o hücrelerin ortalaması kestirilemez.", paste(bos, collapse = "; ")),
                                            "Boş hücreli tasarımda etkileşim testinin serbestlik derecesi azalır; sonuçları temkinli okuyun.")
                  else tek_gozlem_varsayimi(droplevels(h)))
}

#' İki nitel özellik: hücre modeli, etkileşim ve toplamsal model testleri (Bölüm 7)
#'
#' @param y İlgi vektörü.
#' @param a,b İki özelliğin etiketleri (ör. cinsiyet, sınıf).
#' @param sira_a,sira_b Düzey sıraları.
#' @param alfa Anlamlılık düzeyi.
#' @param eksik "hata" ya da "dusur".
#' @return sonuc_listesi: hucre_ici_esitlik, etkilesimsizlik, toplamsal_A, toplamsal_B.
#' @export
iki_faktor_cozumle <- function(y, a, b, sira_a = NULL, sira_b = NULL, alfa = 0.05, eksik = "hata") {
  v <- iki_hazirla(y, a, b, sira_a, sira_b, eksik)
  y <- v$y; A <- v$A; B <- v$B; h <- v$h
  ozet <- hucre_ozeti(y, h)
  tam <- stats::lm(y ~ 0 + h)
  toplamsal <- stats::lm(y ~ 0 + B + A)
  sadece_B <- stats::lm(y ~ 0 + B)
  sadece_A <- stats::lm(y ~ 0 + A)
  ka <- levels(A)
  tk <- stats::setNames(stats::coef(toplamsal), c(sprintf("B(%s)", levels(B)), sprintf("A(%s)-A(%s)", ka[-1], ka[1])))

  r1 <- model_karsilastir(tam, sadece_B, "her B düzeyinde A düzeylerinin ortalamaları eşit", alfa, gruplar = h)
  r1$yontem <- "Hücre içi eşitlik (B'nin her düzeyinde A etkisi yok)"
  r2 <- model_karsilastir(tam, toplamsal, "etkileşim yok: A farkı B'nin her düzeyinde aynı", alfa, gruplar = h)
  r2$yontem <- "Etkileşimsizlik testi (toplamsal model yeterli mi)"
  r2$ek$toplamsal_katsayilar <- as.list(tk)
  ev <- varsayim("Etkileşimsizlik", r2$p >= alfa, sprintf("Etkileşimsizlik testi F = %.4g, p = %.4g.", r2$deger, r2$p),
                 "Etkileşim anlamlı: A'nın etkisini B'nin her düzeyinde ayrı yorumlayın (hücre içi eşitlik testi).")
  r3 <- model_karsilastir(toplamsal, sadece_B, "toplamsal modelde A etkisi yok", alfa, gruplar = h)
  r3$yontem <- "Toplamsal modelde A etkisi"
  r4 <- model_karsilastir(toplamsal, sadece_A, "toplamsal modelde B etkisi yok", alfa, gruplar = h)
  r4$yontem <- "Toplamsal modelde B etkisi"
  sonuclar <- list(hucre_ici_esitlik = r1, etkilesimsizlik = r2,
                   toplamsal_A = ekle_varsayim(r3, ev), toplamsal_B = ekle_varsayim(r4, ev))
  sonuclar <- lapply(sonuclar, function(s) {
    s$ek$hucre_ortalamalari <- ozet$ortalamalar
    s$ek$hucre_n <- ozet$n
    s$yorum <- paste0(s$yorum, dusurme_notu(v$dusen))
    ekle_varsayim(s, ozet$varsayim)
  })
  structure(sonuclar, class = "sonuc_listesi")
}

#' Bir nitel, bir sıralı özellik: gruplu doğrusallık ve paralellik (Bölüm 8)
#'
#' Her a düzeyi için ayrı doğru (Y = X(a) + G(a)·puan) kurulur. Varsayılan puanlar
#' klasik bu bölümdeki G kodlaması (1, ..., k); C kodlaması (0..k-1) aynı F'leri verir.
#' @param y İlgi vektörü.
#' @param a Nitel özellik (ör. cinsiyet).
#' @param b Sıralı özellik (ör. sınıf).
#' @param sira_a,sira_b Düzey sıraları.
#' @param puanlar b düzeylerinin puanları.
#' @param alfa Anlamlılık düzeyi.
#' @param eksik "hata" ya da "dusur".
#' @return sonuc_listesi: dogrusallik (b en az 3 düzeyliyse), dogrular_ayni, paralellik, kesisim_esitligi.
#' @export
gruplu_dogrusallik_cozumle <- function(y, a, b, sira_a = NULL, sira_b = NULL, puanlar = NULL, alfa = 0.05, eksik = "hata") {
  v <- iki_hazirla(y, a, b, sira_a, sira_b, eksik)
  y <- v$y; A <- v$A; B <- v$B; h <- v$h
  kb <- nlevels(B)
  if (is.null(puanlar)) puanlar <- seq_len(kb)
  if (!is.numeric(puanlar) || length(puanlar) != kb) stop(sprintf("b'nin %d düzeyi için %d sayısal puan gerekli.", kb, kb), call. = FALSE)
  if (anyDuplicated(puanlar)) stop("Puanlar birbirinden farklı olmalı.", call. = FALSE)
  p <- puanlar[as.integer(B)]
  la <- levels(A)
  tam <- stats::lm(y ~ 0 + h)
  ayri <- stats::lm(y ~ 0 + A + A:p)
  paralel <- stats::lm(y ~ 0 + A + p)
  tek <- stats::lm(y ~ p)
  k_ayri <- as.list(stats::setNames(stats::coef(ayri), c(sprintf("X(%s)", la), sprintf("G(%s)", la))))
  k_paralel <- as.list(stats::setNames(stats::coef(paralel), c(sprintf("X(%s)", la), "G")))
  k_tek <- as.list(stats::setNames(stats::coef(tek), c("U", "G")))

  sonuclar <- list()
  dv <- NULL
  if (kb >= 3) {
    r <- model_karsilastir(tam, ayri, "her a düzeyinde ortalamalar puanla doğrusal", alfa, gruplar = h)
    r$yontem <- "Gruplu doğrusallık (her a düzeyinde ayrı doğru)"
    r$ek$katsayilar <- k_ayri
    sonuclar$dogrusallik <- r
    dv <- varsayim("Doğrusallık (ayrı doğrular modeli doğru)", r$p >= alfa,
                   sprintf("Gruplu doğrusallık testi F = %.4g, p = %.4g.", r$deger, r$p),
                   "Doğrusallık reddedildi: iki nitel özellik (hücre) modeliyle çalışın.")
  }
  r <- model_karsilastir(ayri, tek, "a düzeylerinin doğruları aynı (tek doğru)", alfa, gruplar = h)
  r$yontem <- "Doğruların aynılığı"
  r$ek$katsayilar <- k_tek
  sonuclar$dogrular_ayni <- ekle_varsayim(r, dv)
  r <- model_karsilastir(ayri, paralel, "doğrular paralel (eğimler eşit)", alfa, gruplar = h)
  r$yontem <- "Paralellik testi"
  r$ek$katsayilar <- k_paralel
  sonuclar$paralellik <- ekle_varsayim(r, dv)
  pv <- varsayim("Paralellik", sonuclar$paralellik$p >= alfa,
                 sprintf("Paralellik testi p = %.4g.", sonuclar$paralellik$p),
                 "Doğrular paralel değil: kesişim farkı puana göre değişir, tek bir 'a farkı' yorumlanamaz.")
  r <- model_karsilastir(paralel, tek, "paralel doğruların kesişimleri eşit (doğrular çakışık)", alfa, gruplar = h)
  r$yontem <- "Paralel doğruların kesişim eşitliği"
  r$ek$katsayilar <- k_tek
  sonuclar$kesisim_esitligi <- ekle_varsayim(ekle_varsayim(r, dv), pv)
  sonuclar <- lapply(sonuclar, function(s) {
    s$ek$puanlar <- adli_liste(puanlar, levels(B))
    s$yorum <- paste0(s$yorum, dusurme_notu(v$dusen))
    s
  })
  structure(sonuclar, class = "sonuc_listesi")
}
