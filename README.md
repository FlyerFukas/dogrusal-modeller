# dogrusal-modeller

<p align="center">
  <img src=".github/kapak.gif" alt="Four class means rising from 42 to 70; F is 4.56 and p is 0.017" width="100%">
</p>

<p align="center"><b>Linear models in R, reduced to one question: does the full model fit better than the one your hypothesis allows?</b></p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/license-PolyForm%20Noncommercial-0b2545" alt="license: PolyForm Noncommercial"></a>
  <a href="DESCRIPTION"><img src="https://img.shields.io/badge/R-4.1%2B-276DC3" alt="R: 4.1%2B"></a>
  <a href="tests/testthat"><img src="https://img.shields.io/badge/expectations-451%20passing-2e7d32" alt="expectations: 451 passing"></a>
</p>

<p align="center">
  <a href="#install">Install</a> · <a href="#example">Example</a> · <a href="#which-function">Which function?</a> · <a href="README.tr.md">Türkçe</a>
</p>


You write the question as a full model and the hypothesis as a restricted one. The package compares their residual sums of squares with an F test, then returns the result with an effect size, checked assumptions and a short explanation in Turkish.

## Install

```bash
git clone https://github.com/FlyerFukas/dogrusal-modeller.git
R CMD INSTALL dogrusal-modeller
```

It depends on `stats`, `MASS` and `jsonlite`.

## Example

Do four classes have the same average score?

```r
library(dogrusalmodel)
puan  <- c(40, 20, 40, 60, 50, 35, 50, 70, 45, 60, 65, 45, 80, 60, 55, 70, 65, 60, 75, 80)
sinif <- rep(1:4, each = 5)

grup_ortalamalari_testi(puan, sinif)   # F(3, 16) = 4.56, p = 0.017
dogrusallik_testi(puan, sinif)$p       # 0.995: the means rise in a straight line
egilim_testi(puan, sinif)$p            # 0.001: and the slope is not zero
```

## Which function?

| Your question | Function |
|---|---|
| Is the mean equal to a claimed value? | `tek_ortalama_testi` |
| Are the group means equal? | `grup_ortalamalari_testi` |
| Does the mean change linearly over ordered groups? | `dogrusallik_testi`, `egilim_testi` |
| Two factors: is there an interaction? | `iki_faktor_cozumle` |
| Several lines: are they parallel, or the same? | `gruplu_dogrusallik_cozumle` |
| Any pair of nested models | `model_karsilastir`, `dogrusal_kisit` |

You can also call it from Python through a small JSON bridge, see [ornekler/python_kopru.py](ornekler/python_kopru.py).

## How it was checked

451 automated checks. Worked examples are recomputed, every result is computed a second time with matrix algebra without `lm`, and simulations check the rejection rate under the null.

## Licence

Source-available. Free for personal use, study and research under [PolyForm Noncommercial 1.0.0](LICENSE). Commercial use needs a licence, see [COMMERCIAL.md](COMMERCIAL.md).
