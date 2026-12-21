# Seçim rehberi: hangi durumda hangi model

Bu paketteki her test aynı iskeleti kullanır: **tam model** (soruyu en serbest
haliyle anlatan model) ve **kısıtlı model** (H0 doğruysa yeterli olan sade model).
Doğru testi seçmek, doğru tam modeli seçmektir.

## Karar ağacı

```
İlgi değişkeni (y) nicel mi?
├─ Hayır (0/1, sayım, sıra) ── bu paket değil: lojistik / Poisson (glm), kategorik veri yöntemleri.
└─ Evet
   ├─ Kestirici yok, tek grup: iddia edilen değerle karşılaştır ─────── tek_ortalama_testi
   ├─ Tek nitel özellik (gruplar)
   │  ├─ Gruplar sırasız (kanal, marka) ──────────────────────────────── grup_ortalamalari_testi
   │  └─ Gruplar sıralı (sınıf, yaş dilimi, modül) ve en az 3 düzey
   │     ├─ Önce: ortalamalar puanla doğrusal mı? ──────────────────── dogrusallik_testi
   │     │  ├─ Doğrusal (p ≥ α) → eğim var mı? ─────────────────────── egilim_testi
   │     │  └─ Doğrusal değil → grup_ortalamalari_testi (sırayı bırak)
   ├─ İki nitel özellik (cinsiyet × sınıf)
   │  └─ iki_faktor_cozumle
   │     ├─ etkilesimsizlik reddedildi → hücre_ici_esitlik (her B düzeyinde ayrı yorumla)
   │     └─ reddedilmedi → toplamsal_A, toplamsal_B
   ├─ Bir nitel + bir sıralı özellik (şube × deneyim yılı)
   │  └─ gruplu_dogrusallik_cozumle
   │     ├─ dogrusallik reddedildi → iki_faktor_cozumle (hücre modeli)
   │     ├─ paralellik reddedildi → doğrular ayrı, "şube farkı" tek sayı değil
   │     └─ paralel → kesisim_esitligi (şubeler arasında sabit fark var mı)
   └─ Başka bir hipotez (iki katsayı eşit, katsayı belirli değerde, fark sabit)
      └─ tam <- lm(...); dogrusal_kisit(tam, C, d) → model_karsilastir(tam, kisitli)
```

## Varsayımlar ve bozulunca ne yapılır

| Varsayım | Paket nasıl denetler | Bozulursa |
|---|---|---|
| Rasgele seçim, bağımsızlık | Denetleyemez, her zaman "DENETLENEMEDİ" | Tekrarlı ölçüm / aynı birim: birimi blok olarak modele ekle (`y ~ islem + birim`). |
| Tam model doğru | Doğrusallık, etkileşimsizlik, paralellik testlerinin sonucu sonraki testlere varsayım olarak eklenir | Bir üst (daha serbest) tam modele geç. |
| Normal yanılgılar | Shapiro-Wilk, tam modelin yanılgılarında | Küçük n'de Kruskal-Wallis (`kruskal.test`), büyük n'de F dirençli; çarpık y'de log dönüşümü. |
| Eşit varyans | Brown-Forsythe (medyan Levene), gruplar verildiyse | Welch ANOVA (`oneway.test`), ya da varyansı sabitleyen dönüşüm. |
| Yeterli serbestlik | n - nt < 5 ise uyarı | Daha fazla gözlem ya da daha sade tam model. |
| Her grupta / hücrede gözlem | Tek gözlemli grup, boş hücre uyarısı | Düzeyleri birleştir; boş hücreli tasarımda etkileşimi yorumlama. |

## Yaygın yanlışlar

1. **İç içe olmayan modelleri F ile karşılaştırmak.** F yalnız kısıtlı modelin vektörleri tam
   modelin doğrusal bileşeni olarak yazılabiliyorsa geçerli. `model_karsilastir` bunu denetler
   ve reddeder (`ic_ice_mi`). İç içe olmayanlar için AIC / BIC.
2. **"Reddedilemedi" = "eşit".** p ≥ α yalnız verinin farkı göstermeye yetmediğini söyler. Kısmi η²
   ve "kestirimler en çok kaç birim ayrışıyor" satırı pratik büyüklüğü verir.
3. **Etkileşim anlamlıyken ana etkiyi yorumlamak.** Toplamsal modeldeki A etkisi, A farkı her B
   düzeyinde aynıysa anlamlıdır; değilse `toplamsal_A` "Etkileşimsizlik BOZULDU" uyarısı taşır.
4. **Bloklu veriyi bağımsız gruplar gibi çözmek.** Aynı otomobile takılan farklı lastikler, aynı
   müşterinin iki dönemi: gözlemler eşli. Birimi modele kat.
5. **Sıralı kategoride puanı sorgulamamak.** Doğrusallık testi verilen puanlara göredir (0, 1, 2,
   ... ya da 1, 2, 3, ...; ikisi aynı F'yi verir). Düzeyler eşit aralıklı değilse (yaş dilimi orta
   noktaları gibi) gerçek puanı `puanlar` ile ver.
6. **İki noktadan doğru sınamak.** Doğrusallık en az 3 düzey ister; 2 düzeyde paket hata verir.
7. **Kodlamaya göre katsayı yorumlamak.** C (0..k-1) ve G (1..k) kodlaması aynı F'yi ve eğimi,
   farklı kesişimi verir. Kesişimi yorumlamadan önce hangi kodlamayla kurulduğuna bak (`ek$puanlar`).
8. **Kestirilemeyen hipotezi sınamak.** Rank eksik modelde (U + bütün kategori vektörleri) tek bir
   katsayı (ak = 0) sınanamaz, farklar (ak - ae) sınanır. `dogrusal_kisit` bunu reddeder.
9. **σ²'yi YKT / n ile kestirmek.** Yansız kestirim YKT / (n - nt); F'nin paydası da odur.

## Literatürle karşılığı

| Klasik | R / literatür |
|---|---|
| Kategori vektörleri X(1)...X(k), U yok | `lm(y ~ 0 + factor(g))` (hücre ortalamaları kodlaması) |
| Tam / kısıtlı model F testi | `anova(kisitli, tam)`, genel doğrusal hipotez |
| Grup ortalamalarının eşitliği | Tek yönlü ANOVA (`aov`) |
| Doğrusallık testi | Uyum eksikliği (lack-of-fit) testi |
| Eğilim testi | Basit doğrusal regresyonda eğim t² testi |
| Hücre modeli / etkileşimsizlik | İki yönlü ANOVA, `y ~ a * b` ile `y ~ a + b` |
| Ayrı doğrular / paralellik | Kovaryans analizi (ANCOVA), eğim homojenliği testi |
| Denk modeller | Sütun uzaylarının eşitliği (yeniden parametreleme) |
