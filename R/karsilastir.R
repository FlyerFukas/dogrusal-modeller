# Tam ve kısıtlı modelin yanılgı kareleri toplamlarının F ile karşılaştırılması :
#   F = [(qk - qt) / (nt - nk)] / [qt / (n - nt)],  H0 doğruysa F(nt - nk, n - nt).
# R karşılığı anova(kisitli, tam) (testlerde eşitliği denetlenir). Burada ayrıca iç içelik, serbestlik derecesi,
# varsayımlar ve etki büyüklüğü (kısmi η² = (qk - qt) / qk) denetlenir.

#' Yanılgı kareleri toplamı (klasik q)
#' @param y İlgi vektörü.
#' @param kestirim Kestirim vektörü ya da tek sayı.
#' @export
ykt <- function(y, kestirim) sum((as.numeric(y) - kestirim)^2)

#' Y = a0·U + E modelinde aday a0 değerleri için YKT (Tablo 2.1 hesabı)
#' @param y İlgi vektörü.
#' @param adaylar Sayısal adaylar.
#' @export
ykt_tara <- function(y, adaylar) stats::setNames(vapply(adaylar, function(a) ykt(y, a), numeric(1)), adaylar)

#' Kısmi η² için Cohen (1988) eşikleri
#' @param eta2 Etki büyüklüğü.
#' @export
eta_kare_yorumu <- function(eta2) {
  if (eta2 < 0.01) "önemsiz" else if (eta2 < 0.06) "küçük" else if (eta2 < 0.14) "orta" else "büyük"
}

model_ofseti <- function(m) {
  o <- m$offset
  if (is.null(o)) rep(0, length(stats::residuals(m))) else as.numeric(o)
}

#' Kısıtlı model tam modelin içinde mi?
#'
#' Kısıtlı modelin sütunları ve ofset farkı tam modelin sütun uzayında olmalı.
#' @param tam,kisitli lm nesneleri.
#' @export
ic_ice_mi <- function(tam, kisitli) {
  Xt <- stats::model.matrix(tam)
  Xk <- stats::model.matrix(kisitli)
  fark <- model_ofseti(kisitli) - model_ofseti(tam)
  ekle <- if (max(abs(fark)) > 1e-12) cbind(Xk, fark) else Xk
  rank_svd(cbind(Xt, ekle)) == rank_svd(Xt)
}

#' Tam / kısıtlı model F testi
#'
#' @param tam,kisitli Aynı y ile uydurulmuş lm nesneleri (kısıtlı, tamın içinde).
#' @param hipotez H0'ın sözlü hali (yoruma girer).
#' @param alfa Anlamlılık düzeyi.
#' @param gruplar Hücre / grup etiketleri; verilirse yanılgıların varyans eşitliği denetlenir.
#' @param ic_ice_denetle İç içelik denetimi.
#' @return sonuc nesnesi. ek: qt, qk, nt, nk, n, sd1, sd2, kritik_F, f2, tam, kisitli.
#' @export
model_karsilastir <- function(tam, kisitli, hipotez = "", alfa = 0.05, gruplar = NULL, ic_ice_denetle = TRUE) {
  yt <- stats::model.response(stats::model.frame(tam))
  yk <- stats::model.response(stats::model.frame(kisitli))
  if (length(yt) != length(yk) || !isTRUE(all.equal(as.numeric(yt), as.numeric(yk))))
    stop("Tam ve kısıtlı model aynı ilgi vektörünü (y) kullanmalı.", call. = FALSE)
  if (ic_ice_denetle && !ic_ice_mi(tam, kisitli))
    stop("Kısıtlı model tam modelin içinde değil: vektörleri tam modelin doğrusal bileşeni olarak yazılamıyor; F karşılaştırması geçersiz.", call. = FALSE)
  n <- length(yt)
  nt <- tam$rank
  nk <- kisitli$rank
  sd1 <- nt - nk
  sd2 <- n - nt
  if (sd1 <= 0) stop(sprintf("Pay serbestlik derecesi nt - nk = %d; kısıt modeli daraltmıyor (modeller denk olabilir).", sd1), call. = FALSE)
  if (sd2 <= 0) stop(sprintf("Payda serbestlik derecesi n - nt = %d; tam model veriyi tam açıklıyor, yanılgı varyansı kestirilemez.", sd2), call. = FALSE)
  qt <- sum(stats::residuals(tam)^2)
  qk <- sum(stats::residuals(kisitli)^2)
  if (qt <= 1e-12 * max(1, sum(yt^2))) stop("Tam modelin YKT'si sıfır: F tanımsız.", call. = FALSE)
  # anova(kisitli, tam) ile aynı sayı; ama anova yanıt adı farklı modelleri (ör.
  # dogrusal_kisit çıktısı) sessizce attığı için F burada YKT'lerden hesaplanır.
  F <- ((qk - qt) / sd1) / (qt / sd2)
  p <- stats::pf(F, sd1, sd2, lower.tail = FALSE)
  kritik <- stats::qf(1 - alfa, sd1, sd2)
  eta2 <- max(qk - qt, 0) / qk
  kfark <- max(abs(stats::fitted(tam) - stats::fitted(kisitli)))

  vs <- list(normallik(stats::residuals(tam), alfa, "Normallik (tam modelin yanılgıları)"))
  if (!is.null(gruplar)) vs[[length(vs) + 1]] <- esit_varyans(stats::residuals(tam), gruplar, alfa)
  vs[[length(vs) + 1]] <- varsayim("Bağımsızlık ve rasgele seçim", NA,
    "Veriyle sınanamaz; birimlerin rasgele ve bağımsız seçildiği tasarımdan bilinmeli.",
    "Aynı birimden tekrarlı ölçüm ya da bloklu tasarım varsa blok etkisini modele ekleyin.")
  if (sd2 < 5) vs[[length(vs) + 1]] <- varsayim("Yeterli hata serbestlik derecesi", FALSE,
    sprintf("n - nt = %d; σ² kestirimi oynak, testin gücü düşük.", sd2),
    "Daha fazla gözlem toplayın ya da daha az parametreli bir tam model kurun.")

  karar <- if (p < alfa) "reddedildi" else "reddedilemedi"
  yorum <- sprintf(paste0("H0 (%s) %s: F(%d, %d) = %.4g, p = %.4g. Kısıtlı modelin açıklayamadığı değişimin ",
                          "tam modelce açıklanan payı %%%.1f (kısmi η² = %.3f, %s etki); iki modelin kestirimleri en çok %.4g birim ayrışıyor."),
                   if (nzchar(hipotez)) hipotez else "kısıt", karar, sd1, sd2, F, p, 100 * eta2, eta2,
                   eta_kare_yorumu(eta2), kfark)
  if (p >= alfa) yorum <- paste(yorum, "Reddedilememesi H0'ın doğru olduğunu kanıtlamaz; daha sade model yeterli görünüyor.")
  bozuk <- Filter(function(v) isFALSE(v$saglandi), vs)
  if (length(bozuk)) yorum <- paste0(yorum, " Dikkat: ", paste(vapply(bozuk, `[[`, "", "ad"), collapse = "; "),
                                     " varsayımı bozuldu, p-değerini temkinli okuyun.")
  sonuc(yontem = "Tam / kısıtlı model F testi", deger = F, istatistik_adi = "F", p = p, yorum = yorum,
        etki = list(ad = "kısmi η²", deger = eta2, yorum = eta_kare_yorumu(eta2)), varsayimlar = vs,
        ek = list(qt = qt, qk = qk, nt = nt, nk = nk, n = n, sd1 = sd1, sd2 = sd2, kritik_F = kritik,
                  alfa = alfa, f2 = (qk - qt) / qt, kestirim_farki_en_buyuk = kfark, tam = tam, kisitli = kisitli))
}

#' Formüllerle (data.frame girişi) model karşılaştırma
#'
#' Eksik değer politikası açıktır: formüllerdeki değişkenlerin herhangi birinde
#' eksik olan satır eksik = "dusur" ile iki modelden birlikte atılır, "hata" ile hata verir.
#' @param tam_formul,kisitli_formul Model formülleri (ör. y ~ 0 + sinif ve y ~ 1).
#' @param veri data.frame.
#' @param eksik "hata" ya da "dusur".
#' @param ... model_karsilastir'a geçer.
#' @export
formul_karsilastir <- function(tam_formul, kisitli_formul, veri, eksik = "hata", ...) {
  eksik_denetle(eksik)
  degiskenler <- unique(c(all.vars(tam_formul), all.vars(kisitli_formul)))
  yok <- setdiff(degiskenler, names(veri))
  if (length(yok)) stop("Veride olmayan değişken: ", paste(yok, collapse = ", "), call. = FALSE)
  maske <- !stats::complete.cases(veri[degiskenler])
  if (any(maske) && eksik == "hata")
    stop(sprintf("%d satırda eksik değer var; eksik = \"dusur\" ile açıkça çıkarın.", sum(maske)), call. = FALSE)
  v <- veri[!maske, , drop = FALSE]
  s <- model_karsilastir(stats::lm(tam_formul, v, na.action = stats::na.fail),
                         stats::lm(kisitli_formul, v, na.action = stats::na.fail), ...)
  s$yorum <- paste0(s$yorum, dusurme_notu(sum(maske)))
  s
}

#' Genel doğrusal kısıt C·b = d altında kısıtlı model
#'
#' Tam modelin katsayıları b = b0 + N·t olarak yeniden yazılır (N: C'nin sıfır
#' uzayı); kısıtlı model y - X·b0 = (X·N)·t + e. Klasik "ortak değer",
#' "doğrusal eğilim" ve "sabit fark" kısıtları bunun özel durumlarıdır.
#' @param tam lm nesnesi (C'nin sütunları coef(tam) sırasında).
#' @param C Kısıt matrisi.
#' @param d Sağ taraf (varsayılan 0).
#' @return Kısıtlı lm nesnesi.
#' @export
dogrusal_kisit <- function(tam, C, d = NULL) {
  C <- rbind(C) * 1
  X <- stats::model.matrix(tam)
  if (ncol(C) != ncol(X)) stop(sprintf("C'nin %d sütunu olmalı (katsayı sayısı).", ncol(X)), call. = FALSE)
  if (is.null(d)) d <- rep(0, nrow(C))
  if (length(d) != nrow(C)) stop("d, C'nin satır sayısı kadar olmalı.", call. = FALSE)
  if (rank_svd(rbind(X, C)) != rank_svd(X))
    stop("Hipotez sınanamaz: kısıt kestirilebilir olmayan bir katsayı bileşimi içeriyor.", call. = FALSE)
  b0 <- as.numeric(MASS::ginv(C) %*% d)
  if (max(abs(C %*% b0 - d)) > 1e-9 * max(1, abs(d))) stop("Kısıtlar çelişkili: C·b = d'nin çözümü yok.", call. = FALSE)
  r <- rank_svd(C)
  N <- if (r < ncol(C)) MASS::Null(t(C)) else matrix(0, ncol(C), 0)
  y <- stats::model.response(stats::model.frame(tam))
  ofset <- model_ofseti(tam) + as.numeric(X %*% b0)
  Z <- X %*% N
  if (ncol(Z) == 0) stats::lm(y ~ 0 + offset(ofset)) else stats::lm(y ~ 0 + Z + offset(ofset))
}
