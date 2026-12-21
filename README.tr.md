# dogrusalmodel: tam / kısıtlı model karşılaştırması (R)

<p align="center">
  <img src=".github/kapak.gif" alt="42'den 70'e çıkan dört sınıf ortalaması; F 4,56, p 0,017" width="100%">
</p>

[English](README.md)

Test edilmiş, Türkçe yorum veren bir doğrusal modeller R paketi. Yaklaşım bir
soruyu hep aynı yolla yanıtlar: soruyu bir **tam model** olarak yaz, hipotezi
modele kısıt olarak koy (**kısıtlı model**), iki modelin yanılgı kareleri
toplamlarını (YKT) F ile karşılaştır. Paket bu yolu her veri yapısı için hazır
verir ve her sonucu Türkçe yorum, etki büyüklüğü ve denetlenmiş varsayımlarla döndürür.

| Soru | İşlev |
|---|---|
| Ortalama iddia edilen değer mi? | `tek_ortalama_testi(y, deger)` |
| Grupların ortalamaları eşit mi? | `grup_ortalamalari_testi(y, gruplar)` |
| Sıralı kategorilerde ortalama doğrusal mı değişiyor, eğim var mı? | `dogrusallik_testi`, `egilim_testi` |
| İki nitel özellik: etkileşim var mı, toplamsal modelde etkiler | `iki_faktor_cozumle(y, a, b)` |
| Bir nitel, bir sıralı özellik: ayrı doğrular, paralellik, çakışma | `gruplu_dogrusallik_cozumle(y, a, b)` |
| Herhangi iki iç içe model / genel kısıt C·b = d | `model_karsilastir(tam, kisitli)`, `formul_karsilastir`, `dogrusal_kisit` |
| Vektörler: bağımsızlar / fazlalıklar, denk model | `alt_kumelere_ayir`, `bagimsiz_sayisi`, `denk_mi` |

## Kurulum

R 4.1 ya da üstü. Bağımlılık yalnız `stats`, `MASS`, `jsonlite`.

```bash
git clone https://github.com/FlyerFukas/dogrusal-modeller.git
R CMD INSTALL dogrusal-modeller
```

## Kullanım

```r
library(dogrusalmodel)
puan  <- c(40, 20, 40, 60, 50, 35, 50, 70, 45, 60, 65, 45, 80, 60, 55, 70, 65, 60, 75, 80)
sinif <- rep(1:4, each = 5)
s <- grup_ortalamalari_testi(puan, sinif)   # F(3, 16) = 4.56, p = 0.017, kısmi η² = 0.46
print(s)                                    # Türkçe özet + varsayımlar
dogrusallik_testi(puan, sinif)$p            # 0.995: ortalamalar sınıfla doğrusal artıyor
```

Python'dan (JSON köprüsü, örnek `ornekler/python_kopru.py`):

```bash
echo '{"islem":"egilim_testi","argumanlar":{"y":[3,4,6,7,9,8],"gruplar":[1,1,2,2,3,3]}}' | Rscript inst/cli.R -
```

## Sonuç nesnesi

S3 `sonuc`, alanlar `cikarimsal-istatistik` deposuyla aynı: `yontem, deger, se, guven_araligi,
guven_duzeyi, p, istatistik_adi, etki, varsayimlar, yorum, ek`. `varsayimlar` her biri
`ad, saglandi (TRUE / FALSE / NA), aciklama, oneri`. `ek`: `qt, qk, nt, nk, sd1, sd2, kritik_F` ve
yönteme özgü katsayılar. `sonuc_json(s)` JSON'a çevirir. Eksik değer: her işlevde `eksik = "hata"`
(varsayılan) ya da `"dusur"`.

## Testler

```bash
Rscript -e "testthat::test_local()"
Rscript -e "testthat::test_local(filter = 'ornek')"
```

Çözümlü örnekler `tests/testthat/test-ornek-*.R` içinde; ayrıca lm
kullanmadan matris cebiriyle bağımsız hesap (`test-matris-cebiri.R`), hatalı girdi,
benzetim (H0 altında red oranı) ve cli.R testleri.

## Belgeler

- `dokuman/SECIM-REHBERI.md`: hangi durumda hangi model / test, yaygın yanlışlar.
- `ornekler/`: uydurma veriyle çalışan betikler.

## Lisans

PolyForm Noncommercial 1.0.0 + ticari lisans (COMMERCIAL.md).
