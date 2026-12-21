# Benzetim: H0 doğruyken red oranı alfa'ya yakın, H0 yanlışken güç yüksek.

red_orani <- function(uret, test, tekrar = 600) {
  mean(replicate(tekrar, test(uret())$p < 0.05))
}

test_that("grup testi: H0 altında red oranı yaklaşık 0.05, etki varken yüksek", {
  set.seed(29)
  g <- rep(1:4, each = 8)
  o <- red_orani(function() rnorm(32), function(y) grup_ortalamalari_testi(y, g))
  expect_gt(o, 0.025); expect_lt(o, 0.08)
  guc <- red_orani(function() rnorm(32, mean = g), function(y) grup_ortalamalari_testi(y, g), 200)
  expect_gt(guc, 0.9)
})

test_that("doğrusallık testi: gerçekten doğrusal veride red oranı yaklaşık 0.05", {
  set.seed(30)
  g <- rep(1:5, each = 6)
  o <- red_orani(function() 2 + 0.5 * g + rnorm(30), function(y) dogrusallik_testi(y, g))
  expect_gt(o, 0.025); expect_lt(o, 0.08)
  guc <- red_orani(function() (g - 3)^2 + rnorm(30), function(y) dogrusallik_testi(y, g), 200)
  expect_gt(guc, 0.9)
})

test_that("etkileşim testi: toplamsal veride red oranı yaklaşık 0.05", {
  set.seed(31)
  a <- rep(c("k", "e"), 24); b <- rep(1:3, each = 16)
  o <- red_orani(function() (a == "k") + b + rnorm(48),
                 function(y) iki_faktor_cozumle(y, a, b)$etkilesimsizlik, 400)
  expect_gt(o, 0.02); expect_lt(o, 0.09)
})
