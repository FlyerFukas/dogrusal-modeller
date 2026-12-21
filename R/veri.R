# Öğretici mini veri setleri (testler ve örnekler için): formüllerin elle
# takibi için yazılmış küçük tablolar. Etiket dizileri Y vektörüyle aynı sırada.

#' kaynaktaki veri setleri
#'
#' Adlar bölüm ve problem numarasını taşır (B4_PUAN: Bölüm 4 sınıf örneği).
#' Grup sözlükleri adlı listedir; iki etiketli gruplar "k|18" biçiminde adlanır.
#' @return Adlı liste.
#' @export
ornek_verileri <- function() {
  list(
    # Bölüm 1: vektör işlemleri
    B1_P2_X = c(3, 6, 9), B1_P2_Y = c(9, 8, 7),
    B1_P6_X = c(-9, 3, 0), B1_P6_Y = c(5, 5, 5),
    B1_P7_X = c(6, 5, 2), B1_P7_Y = c(7, 4, 1),
    B1_P8 = list(X = c(3, 2, 1, 0, 6), Y = c(4, 0, 3, 3, 2), Z = c(-1, 0, 0, 4, 2), W = c(0, 3, -2, 5, 7),
                 a = 2, b = 0.5, c = -1, d = 3),
    B1_P9 = list(X = c(40, 32, 56), Y = c(13, 17, 21), k1 = 3.6, k2 = 4),
    # Problem 10: problemde verilen Y ile çözümde kullanılan Y farklı.
    B1_P10 = list(X = c(5, 0, 5, 3, 7, 8), Y_verilen = c(2, 2, 1, 1, 0, 10), Y_cozumde = c(12, 12, 11, 11, 20, 10),
                  Z = c(3, 2, 5, 3, 6, 3), W = c(4, 5, 3, 2, 6, 0), k = c(5, 4, 0, 6)),

    # Bölüm 2: tek kategorili model
    B2_PUAN = c(40, 50, 60, 50, 70, 60),
    B2_TABLO_2_1 = c(`30` = 4300, `35` = 2950, `40` = 1900, `50` = 700, `54` = 556, `55` = 550, `56` = 556,
                     `60` = 700, `65` = 1150, `68` = 1150),            # kaynakta yazan (68 için hatalı)
    B2_P1_ZEKA = c(85, 100, 110, 112, 114, 116, 117, 118, 121, 128, 129, 130),
    B2_P2_PI = c(3.142, 3.142, 3.141, 3.142, 3.140, 3.143),

    # Bölüm 3: iki kategorili model
    B3_CINSIYET = c("k", "k", "k", "e", "e", "e"),
    B3_TABLO_3_1 = data.frame(ak = c(55, 53, 55, 50, 49, 60, 40), ae = c(50, 57, 57, 60, 60, 60, 40),
                              q = c(775, 454, 502, 400, 403, 700, 1375)),
    B3_P1 = list(I = c(60, 61, 62, 64, 66, 67, 68), II = c(74, 72, 68, 64, 62)),
    B3_P2 = list(A = c(1, 10, 4, 3, 12), B = c(18, 9, 10, 16, 7)),
    # Problem 3 (çözümü öğrenciye bırakılmış): her otomobile iki marka takılmış, sıra = otomobil.
    B3_P3_LASTIK = list(A = c(38.0, 24.5, 37.5, 20.5, 29.5, 22.0, 29.0, 25.0, 26.0, 27.0),
                        B = c(29.0, 36.0, 38.5, 33.5, 35.0, 33.0, 37.5, 21.5, 35.5, 23.5)),

    # Bölüm 4: çok kategorili model
    B4_TABLO_4_1_PUAN = c(30, 32, 40, 43, 46, 51, 55, 60, 68, 73),
    B4_TABLO_4_1_F = list(`1` = c(3, 10, 15, 10, 20, 15, 10, 10, 6, 1), `2` = c(3, 18, 25, 18, 45, 30, 40, 5, 10, 6),
                          `3` = c(10, 18, 40, 20, 60, 30, 50, 60, 80, 32), `4` = c(1, 20, 35, 28, 40, 30, 50, 10, 10, 26)),
    B4_PUAN = c(40, 20, 40, 60, 50, 35, 50, 70, 45, 60, 65, 45, 80, 60, 55, 70, 65, 60, 75, 80),
    B4_SINIF = rep(1:4, each = 5),
    B4_P1_REJIM = list(A = c(6, 8, 3, 5, 6), B = c(11, 13, 15), C = c(21, 20, 17, 16), D = c(5, 9, 10, 7, 7)),
    B4_P2_YONTEM = list(`1` = c(4, 5, 3, 6, 6, 3, 3, 4, 4, 2), `2` = c(5, 4, 4, 7, 8, 7, 6, 4, 4, 7),
                        `3` = c(5, 4, 6, 2, 2, 2, 6, 4, 3, 4)),
    # Problem 3 (çözümü öğrenciye bırakılmış): sıra = otomobil (blok), ad = marka.
    B4_P3_LASTIK = list(A = c(38.0, 24.5, 37.5, 20.5, 29.5, 22.0, 29.0, 25.0, 26.0, 27.0),
                        B = c(29.0, 36.0, 38.5, 33.5, 35.0, 33.0, 37.5, 21.5, 35.5, 23.5),
                        F = c(41.5, 35.5, 31.5, 29.5, 34.0, 35.0, 33.0, 28.0, 28.0, 34.0),
                        G = c(39.0, 25.0, 29.5, 21.5, 11.0, 17.0, 18.5, 18.0, 17.0, 16.5)),

    # Bölüm 5: doğrusal bağımsızlık
    B5_ORNEK = list(U = rep(1, 8), `X(1)` = c(1, 1, 1, 1, 0, 0, 0, 0), `X(2)` = c(0, 0, 0, 0, 1, 1, 1, 1),
                    `X(3)` = 0:7, `X(4)` = 9:16),
    B5_PROBLEM = list(U = rep(1, 6), `R(1)` = c(1, 1, 1, 0, 0, 0), `R(2)` = c(0, 0, 0, 1, 1, 1),
                      `C(1)` = c(1, 0, 0, 1, 0, 0), `C(2)` = c(0, 1, 0, 0, 1, 0), `C(3)` = c(0, 0, 1, 0, 0, 1)),

    # Bölüm 6: sıralı kategoriler
    B6_P1_DAKTILO = list(`10` = c(7, 8, 9, 9, 10), `14` = c(8, 9, 10, 11), `18` = c(9, 10, 11, 12),
                         `22` = c(11, 11, 12, 12), `26` = c(9, 10, 11), `30` = c(8, 9, 9, 10), `34` = c(7, 9, 10),
                         `38` = 8),
    B6_P2_TECRUBE = list(`1-2` = c(17, 8, 19, 19, 10), `3-4` = c(7, 8, 9, 11), `5-6` = c(11, 10, 12, 13),
                         `7-8` = c(12, 11, 13, 13), `9-10` = c(11, 12, 11, 9, 10), `11-12` = c(8, 12, 14, 11)),
    B6_P3_ISTEKLILIK = list(`Düşük` = c(40, 35, 50, 35, 50, 30, 50, 40, 35),
                            Orta = c(50, 55, 50, 55, 45, 40, 60, 60),
                            `Yüksek` = c(60, 70, 70, 70, 80, 50, 60, 80, 85, 75)),

    # Bölüm 7-8: iki nitel özellik. B4_PUAN'daki 20 öğrencinin cinsiyeti (kaynak açılımından).
    B7_CINSIYET = strsplit("kkeeeekkekeekkeeeeek", "")[[1]],
    B7_P1_OKUMA = list(`k|18` = c(4.0, 4.3, 3.8, 4.7), `e|18` = c(3.4, 4.0, 4.1, 3.8, 3.9, 4.4),
                       `k|9` = c(4.6, 4.2, 3.9, 3.6), `e|9` = c(3.7, 4.2, 3.8, 4.3, 3.3, 3.1),
                       `k|0` = c(4.4, 4.3, 4.0, 4.6), `e|0` = c(4.1, 4.4, 3.7, 3.2, 3.4, 4.0)),
    B8_P1_OKUL = list(`k|y` = c(9.5, 10.1, 8.7, 10.4), `ö|y` = c(10.4, 8.5, 11.6, 10.3, 9.3, 10.2),
                      `k|o` = c(8.4, 11.4, 10.5, 10.6, 9.8, 10.4, 10.6),
                      `ö|o` = c(10.4, 11.1, 9.4, 10.3, 10.6, 10.6, 11.0, 10.7),
                      `k|d` = c(8.6, 8.9, 7.3, 9.7, 10.2, 10.0, 9.5, 7.1, 9.8),
                      `ö|d` = c(10.0, 9.9, 9.5, 10.6, 8.9, 10.4)),
    # Problem 2 (çözümü öğrenciye bırakılmış): isteklilik|kararlılık → puanlar.
    B8_P2_INGILIZCE = list(`d|d` = c(25, 30, 32, 20), `d|o` = c(30, 30, 30), `d|y` = c(50, 50, 60),
                           `o|d` = c(30, 30, 30), `o|o` = c(50, 50, 60), `o|y` = c(70, 60, 80),
                           `y|d` = c(50, 50, 60), `y|o` = c(40, 50, 60, 70), `y|y` = c(80, 90, 90, 80))
  )
}

#' {grup: değerler} listesini y ve etiket vektörlerine açar
#'
#' Grup adı "a|b" biçimindeyse iki etiket sütunu (a, b) da döner.
#' @param sozluk Adlı liste.
#' @return list(y, grup, a, b)
#' @export
duzlestir <- function(sozluk) {
  grup <- rep(names(sozluk), lengths(sozluk))
  parca <- strsplit(grup, "|", fixed = TRUE)
  iki <- all(lengths(parca) == 2)
  list(y = as.numeric(unlist(sozluk, use.names = FALSE)), grup = grup,
       a = if (iki) vapply(parca, `[`, "", 1) else NULL,
       b = if (iki) vapply(parca, `[`, "", 2) else NULL)
}
