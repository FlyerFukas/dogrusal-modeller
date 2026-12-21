# Vektörler: toplam vektörü U, kategori vektörleri,
# doğrusal bileşen, bağımsızlar / fazlalıklar ayrımı ve denk modeller.
# Vektör kümeleri adlı liste ya da sütunları adlı matris olarak verilir.

TOLERANS <- 1e-9

as_matris <- function(vektorler) {
  if (is.matrix(vektorler)) return(vektorler * 1)
  if (length(vektorler) == 0) return(matrix(numeric(0), 0, 0))
  boy <- unique(lengths(vektorler))
  if (length(boy) != 1) stop("Vektörlerin eleman sayıları eşit olmalı.", call. = FALSE)
  m <- do.call(cbind, lapply(vektorler, as.numeric))
  colnames(m) <- names(vektorler)
  m
}

rank_svd <- function(X) {
  if (length(X) == 0) return(0L)
  d <- svd(X, nu = 0, nv = 0)$d
  if (d[1] <= 0) return(0L)
  as.integer(sum(d > TOLERANS * max(dim(X)) * d[1]))
}

#' Bütün elemanları 1 olan n elemanlı vektör (klasik U)
#' @param n Eleman sayısı.
#' @export
toplam_vektoru <- function(n) {
  if (n < 1) stop("n en az 1 olmalı.", call. = FALSE)
  rep(1, n)
}

#' Her kategori için bir 0/1 vektörü (kategori sayısı kadar vektör)
#'
#' @param etiketler Kategori etiketleri (vektör ya da factor).
#' @param sira Kategori sırası; verilmezse factor düzeyleri ya da ilk görünüş sırası.
#' @param onek Vektör adı öneki.
#' @return Adlı liste: "X(k)" = 0/1 vektörü. Toplamları U'dur.
#' @export
kategori_vektorleri <- function(etiketler, sira = NULL, onek = "X") {
  if (anyNA(etiketler)) stop("Etiketlerde eksik değer var; o gözlemi açıkça çıkarın.", call. = FALSE)
  if (is.null(sira)) sira <- if (is.factor(etiketler)) levels(etiketler) else unique(etiketler)
  eksik <- setdiff(as.character(unique(etiketler)), as.character(sira))
  if (length(eksik)) stop("Sırada olmayan kategori(ler): ", paste(eksik, collapse = ", "), call. = FALSE)
  e <- as.character(etiketler)
  sonuc <- lapply(as.character(sira), function(k) as.numeric(e == k))
  names(sonuc) <- sprintf("%s(%s)", onek, sira)
  sonuc
}

#' k1·X(1) + k2·X(2) + ... (doğrusal bileşen)
#' @param katsayilar Sayısal katsayılar.
#' @param vektorler Adlı liste ya da matris.
#' @export
dogrusal_bilesen <- function(katsayilar, vektorler) {
  X <- as_matris(vektorler)
  if (length(katsayilar) != ncol(X)) stop(sprintf("%d vektör için %d katsayı verildi.", ncol(X), length(katsayilar)), call. = FALSE)
  as.numeric(X %*% katsayilar)
}

#' Kümedeki doğrusal bağımsız vektör sayısı (F testinin nt / nk değeri)
#' @param vektorler Adlı liste ya da matris.
#' @export
bagimsiz_sayisi <- function(vektorler) rank_svd(as_matris(vektorler))

#' Bir vektörü verilen vektörlerin doğrusal bileşeni olarak yazar
#'
#' Yazılamıyorsa NULL. Birden çok yazılış varsa en küçük normlu katsayılar (genelleştirilmiş ters).
#' @param hedef Sayısal vektör.
#' @param vektorler Adlı liste.
#' @export
bilesen_olarak_yaz <- function(hedef, vektorler) {
  hedef <- as.numeric(hedef)
  if (length(vektorler) == 0) return(if (all(abs(hedef) < 1e-12)) numeric(0) else NULL)
  X <- as_matris(vektorler)
  b <- as.numeric(MASS::ginv(X) %*% hedef)
  if (max(abs(hedef - X %*% b)) > 1e-7 * max(1, abs(hedef))) return(NULL)
  stats::setNames(round(b, 12), colnames(X))
}

#' Bağımsızlar (B) ve fazlalıklar (F) alt kümelerine ayırma 
#'
#' Vektörler sırayla incelenir; o ana kadarki B'nin bileşeni olarak yazılabilen
#' F'ye, yazılamayan B'ye gider. Farklı sıra farklı B verir, p = |B| değişmez.
#' @param vektorler Adlı liste.
#' @param sira İnceleme sırası (adlar).
#' @return list(bagimsizlar, fazlaliklar (her biri B cinsinden katsayılar), p, k)
#' @export
alt_kumelere_ayir <- function(vektorler, sira = names(vektorler)) {
  if (length(setdiff(sira, names(vektorler)))) stop("Kümede olmayan vektör adı.", call. = FALSE)
  B <- list()
  F <- list()
  for (ad in sira) {
    v <- as.numeric(vektorler[[ad]])
    yazilis <- if (length(B)) bilesen_olarak_yaz(v, B) else if (all(abs(v) < 1e-12)) numeric(0) else NULL
    if (is.null(yazilis)) B[[ad]] <- v else F[[ad]] <- yazilis
  }
  structure(list(bagimsizlar = names(B), fazlaliklar = F, p = length(B), k = length(sira)),
            class = "ayirma")
}

#' @export
print.ayirma <- function(x, ...) {
  cat(sprintf("B = {%s}  (p = %d)\n", paste(x$bagimsizlar, collapse = ", "), x$p))
  for (ad in names(x$fazlaliklar)) {
    k <- x$fazlaliklar[[ad]]
    k <- k[abs(k) > 1e-12]
    cat(sprintf("F: %s = %s\n", ad, if (length(k)) paste(sprintf("%g·%s", k, names(k)), collapse = " + ") else "0"))
  }
  invisible(x)
}

#' İki modelin denk olup olmadığı 
#'
#' Dört koşul: (1) ilgi vektörü aynı, (2) bağımsız vektör sayısı eşit,
#' (3) birincinin her vektörü ikincinin bileşeni, (4) tersi. Literatürde:
#' sütun uzaylarının eşitliği. Denk değil ama (3) ya da (4) tutuyorsa modeller
#' iç içedir ve küçük olan büyüğün kısıtlı modeli olarak F ile sınanabilir.
#' @param birinci,ikinci Adlı vektör listeleri.
#' @param y1,y2 İsteğe bağlı ilgi vektörleri.
#' @export
denk_mi <- function(birinci, ikinci, y1 = NULL, y2 = NULL) {
  k1 <- if (is.null(y1) && is.null(y2)) TRUE else length(y1) == length(y2) && isTRUE(all.equal(as.numeric(y1), as.numeric(y2)))
  k2 <- bagimsiz_sayisi(birinci) == bagimsiz_sayisi(ikinci)
  k3 <- all(vapply(birinci, function(v) !is.null(bilesen_olarak_yaz(v, ikinci)), logical(1)))
  k4 <- all(vapply(ikinci, function(v) !is.null(bilesen_olarak_yaz(v, birinci)), logical(1)))
  kosul <- c("1. ilgi vektörü aynı" = k1, "2. bağımsız vektör sayısı eşit" = k2,
             "3. birinci ⊂ ikinci" = k3, "4. ikinci ⊂ birinci" = k4)
  denk <- all(kosul)
  aciklama <- if (denk) {
    "Modeller denk: kestirimler, yanılgı vektörleri ve YKT aynıdır; katsayılar farklı olabilir."
  } else if (k3 || k4) {
    sprintf("Denk değil, iç içe: %s modelin vektörleri diğerinin bileşeni; küçük model F ile sınanabilir.",
            if (k3) "birinci" else "ikinci")
  } else "Denk değil ve iç içe de değil: F testiyle doğrudan karşılaştırılamaz."
  list(denk = denk, kosullar = kosul, aciklama = aciklama)
}
