# Eğitim düzeyi (sıralı: 1-4 modül) arttıkça ek örnek puanı doğrusal artıyor mu? (uydurma veri)
library(dogrusalmodel)
set.seed(202)
modul <- rep(1:4, each = 8)
puan <- round(50 + 6 * modul + rnorm(32, sd = 7))
d <- dogrusallik_testi(puan, modul)          # H0: ortalamalar modül puanıyla doğrusal
print(d)
e <- egilim_testi(puan, modul)               # doğrusal modelde eğim sıfır mı
print(e)
