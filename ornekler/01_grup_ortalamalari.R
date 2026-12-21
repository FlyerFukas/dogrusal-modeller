# Dört kampanya kanalının sipariş tutarları farklı mı? (uydurma veri)
# Çalıştır: Rscript ornekler/01_grup_ortalamalari.R
library(dogrusalmodel)
set.seed(101)
kanal <- rep(c("e-posta", "sosyal", "arama", "ortak"), times = c(12, 15, 10, 13))
tutar <- round(rnorm(length(kanal), mean = c(`e-posta` = 240, sosyal = 255, arama = 290, ortak = 250)[kanal], sd = 35))
s <- grup_ortalamalari_testi(tutar, kanal, sira = c("e-posta", "sosyal", "arama", "ortak"))
print(s)
cat("\nω² =", round(s$ek$omega2, 3), "\n")
