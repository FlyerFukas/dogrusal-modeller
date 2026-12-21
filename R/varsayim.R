# Varsayım denetimleri ve eksik değer politikası.
# R'ın na.action / na.rm varsayılanlarına güvenilmez: her giriş noktası eksik
# değeri açıkça "hata" ya da "dusur" politikasıyla işler.

EKSIK_POLITIKALARI <- c("hata", "dusur", "cikar")

#' Eksik değer politikasını uygular
#'
#' y ve etiket vektörlerinden herhangi birinde eksik olan satırlar
#' eksik = "dusur" (eş anlamlı "cikar") ise birlikte atılır, "hata" ise hata verilir.
#'
#' @param y Sayısal ilgi vektörü.
#' @param ... Aynı uzunlukta etiket / kestirici vektörleri.
#' @param eksik "hata" (varsayılan), "dusur" ya da "cikar".
#' @return list(y, etiketler (liste), dusen)
#' @export
veri_temizle <- function(y, ..., eksik = "hata") {
  eksik_denetle(eksik)
  if (!is.numeric(y)) stop("İlgi vektörü (y) sayısal olmalı.", call. = FALSE)
  y <- as.numeric(y)
  digerleri <- list(...)
  maske <- !is.finite(y)
  for (e in digerleri) {
    if (length(e) != length(y)) stop("Etiket vektörleri y ile aynı uzunlukta olmalı.", call. = FALSE)
    maske <- maske | is.na(e)
  }
  dusen <- sum(maske)
  if (dusen > 0 && eksik == "hata")
    stop(sprintf("%d gözlemde eksik değer var; eksik = \"dusur\" ile açıkça çıkarın.", dusen), call. = FALSE)
  list(y = y[!maske], etiketler = lapply(digerleri, function(e) e[!maske]), dusen = dusen)
}

eksik_denetle <- function(eksik) {
  if (!(length(eksik) == 1 && eksik %in% EKSIK_POLITIKALARI))
    stop(sprintf("eksik şu değerlerden biri olmalı: %s.", paste(EKSIK_POLITIKALARI, collapse = ", ")), call. = FALSE)
}

dusurme_notu <- function(dusen) if (dusen > 0) sprintf(" (%d eksik gözlem çıkarıldı.)", dusen) else ""

#' Shapiro-Wilk ile normallik (H0: veri normal dağılımdan gelir)
#'
#' n < 3 ya da n > 5000 denetlenemez (shapiro.test sınırı).
#' @param x Sayısal vektör (genelde tam modelin yanılgıları).
#' @param alfa Anlamlılık düzeyi.
#' @param ad Rapor adı.
#' @export
normallik <- function(x, alfa = 0.05, ad = "Normallik") {
  n <- length(x)
  if (n < 3) return(varsayim(ad, NA, sprintf("n = %d < 3, Shapiro-Wilk uygulanamaz.", n),
                             "Daha fazla gözlem toplayın ya da parametrik olmayan yöntem kullanın."))
  if (n > 5000) return(varsayim(ad, NA, "n > 5000; Shapiro-Wilk uygulanamaz, çarpıklık / basıklığa bakın."))
  if (diff(range(x)) < 1e-12 * max(1, abs(x))) return(varsayim(ad, FALSE, "Tüm değerler eşit.", "Veriyi kontrol edin."))
  t <- stats::shapiro.test(x)
  ok <- t$p.value >= alfa
  varsayim(ad, ok, sprintf("Shapiro-Wilk W = %.4f, p = %.4f (n = %d).", t$statistic, t$p.value, n),
           if (ok) "" else "Kruskal-Wallis / Wilcoxon gibi parametrik olmayan bir yöntem ya da dönüşüm deneyin.")
}

#' Brown-Forsythe (medyan merkezli Levene) ile grup varyanslarının eşitliği
#'
#' z = |x - grup medyanı| değişkeninde tek yönlü ANOVA; car::leveneTest(center = median) ile aynı.
#' @param x Sayısal vektör.
#' @param gruplar Grup etiketleri.
#' @param alfa Anlamlılık düzeyi.
#' @export
esit_varyans <- function(x, gruplar, alfa = 0.05) {
  g <- factor(gruplar)
  if (any(table(g) < 2)) return(varsayim("Eşit varyans", NA, "Bazı gruplarda 2'den az gözlem var."))
  z <- abs(x - stats::ave(x, g, FUN = stats::median))
  if (stats::var(z) < 1e-20) return(varsayim("Eşit varyans", NA, "Levene tanımsız: mutlak sapmalar sabit."))
  a <- stats::anova(stats::lm(z ~ g))
  W <- a[["F value"]][1]
  p <- a[["Pr(>F)"]][1]
  ok <- p >= alfa
  varsayim("Eşit varyans", ok, sprintf("Levene (Brown-Forsythe) W = %.4f, p = %.4f.", W, p),
           if (ok) "" else "Welch ANOVA (oneway.test) ya da Kruskal-Wallis kullanın.")
}
