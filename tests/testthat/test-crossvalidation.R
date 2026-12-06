test_that("folds stay aligned with rows when missing values are dropped", {
  skip_if_not_installed("gnm")
  suppressPackageStartupMessages(library(gnm))
  d = airquality
  complete = stats::complete.cases(d[, c("Temp", "Wind", "Solar.R")])
  folds = rep(1:3, length.out = nrow(d))
  cv = suppressMessages(crossvalidation(Temp ~ Wind + Solar.R, data = d,
                                        k = 3, folds = folds,
                                        family = poisson()))
  expect_equal(cv$raw$folds, folds[complete])
  expect_equal(nrow(cv$raw$data), sum(complete))
})

test_that("a seed gives reproducible folds without changing the caller's stream", {
  skip_if_not_installed("gnm")
  suppressPackageStartupMessages(library(gnm))
  d = airquality[stats::complete.cases(airquality), ]
  set.seed(42)
  before = .Random.seed
  cv1 = suppressMessages(crossvalidation(Temp ~ Wind, data = d, k = 3,
                                         seed = 7, family = poisson()))
  expect_identical(.Random.seed, before)
  cv2 = suppressMessages(crossvalidation(Temp ~ Wind, data = d, k = 3,
                                         seed = 7, family = poisson()))
  expect_identical(cv1$raw$folds, cv2$raw$folds)
})

test_that("folds given as a list of training rows are supported", {
  skip_if_not_installed("gnm")
  suppressPackageStartupMessages(library(gnm))
  d = airquality[stats::complete.cases(airquality), ]
  n = nrow(d)
  idx = rep(1:3, length.out = n)
  folds = lapply(1:3, function(i) which(idx != i))
  cv = suppressMessages(crossvalidation(Temp ~ Wind, data = d,
                                        folds = folds, family = poisson()))
  expect_equal(nrow(cv$raw$estimators), 3L)
})

test_that("invalid k and folds are rejected", {
  d = airquality[stats::complete.cases(airquality), ]
  expect_error(crossvalidation(Temp ~ Wind, data = d, k = 1))
  expect_error(crossvalidation(Temp ~ Wind, data = d, k = 3,
                               folds = rep(1:2, length.out = nrow(d))))
})

test_that("Kendall's tau is computed on held-out data for Plackett-Luce trees", {
  skip_on_cran()
  suppressPackageStartupMessages(library(PlackettLuce))
  data("beans", package = "PlackettLuce")
  G = rank_tricot(data = beans, items = c(1:3), input = c(4:5),
                  additional.rank = beans[c(6:8)], group = TRUE)
  d = cbind(G, beans)
  folds = as.integer(as.factor(d$season))
  k = max(folds)
  cv = suppressMessages(crossvalidation(G ~ maxTN, data = d, k = k,
                                        folds = folds, minsize = 100))
  kt = cv$raw$estimators$kendallTau
  expect_length(kt, k)
  expect_true(all(is.finite(kt)))
  expect_true(all(kt >= -1 & kt <= 1))
})

test_that("AIC() and deviance() of a gnm on new data do not refit the model (issue #48)", {
  skip_if_not_installed("gnm")
  suppressPackageStartupMessages(library(gnm))
  d = airquality[stats::complete.cases(airquality), ]
  idx = rep(1:3, length.out = nrow(d))
  m = gnm(Temp ~ Wind, family = poisson(), data = d[idx != 1, ])
  test = d[idx == 1, ]
  mu = stats::predict(m, newdata = test, type = "response")
  ll = sum(stats::dpois(test$Temp, mu, log = TRUE))
  expect_equal(AIC(m, newdata = test), -2 * ll + 2 * 2)
  expect_equal(deviance(m, newdata = test), -2 * ll)
  # on the training data the held-out log-likelihood is logLik()
  train = d[idx != 1, ]
  expect_equal(deviance(m, newdata = train), -2 * as.numeric(logLik(m)))
  # families with a dispersion parameter follow logLik.gnm() too
  g = gnm(Temp ~ Wind, family = gaussian(), data = train)
  expect_equal(AIC(g, newdata = train), stats::AIC(g))
})

test_that("Kendall's tau pairs each ranking with its own participant's prediction (issue #48)", {
  skip_on_cran()
  suppressPackageStartupMessages(library(PlackettLuce))
  data("beans", package = "PlackettLuce")
  G = rank_tricot(data = beans, items = c(1:3), input = c(4:5),
                  additional.rank = beans[c(6:8)], group = TRUE)
  d = cbind(G, beans)
  folds = as.integer(as.factor(d$season))
  k = max(folds)
  cv = suppressMessages(crossvalidation(G ~ maxTN, data = d, k = k,
                                        folds = folds, minsize = 100))
  # pair rankings and predictions by hand, fold by fold
  expected = vapply(seq_len(k), function(i) {
    tr = d[folds != i, ]
    te = d[folds == i, ]
    m = pltree(G ~ maxTN, data = tr, minsize = 100)
    g = te$G[seq_along(te$G)]
    r = te$G[seq_along(te$G), , as.grouped_rankings = FALSE]
    p = predict(m, newdata = te)[attr(g, "index"), , drop = FALSE]
    p = p[, colnames(r), drop = FALSE]
    kendallTau(r, p)[[1]]
  }, numeric(1))
  expect_equal(cv$raw$estimators$kendallTau, expected)
  # values reported in issue #48
  expect_equal(round(expected, 4), c(0.0847, 0.1033, 0.1667, -0.0303, 0.0881))
})

test_that("held-out pseudo R-squared of a tree uses the null log-likelihood of newdata (issue #48)", {
  skip_on_cran()
  suppressPackageStartupMessages(library(PlackettLuce))
  data("beans", package = "PlackettLuce")
  G = rank_tricot(data = beans, items = c(1:3), input = c(4:5),
                  additional.rank = beans[c(6:8)], group = TRUE)
  d = cbind(G, beans)
  folds = as.integer(as.factor(d$season))
  tr = d[folds != 1, ]
  te = d[folds == 1, ]
  m = pltree(G ~ maxTN, data = tr, minsize = 100)
  p = pseudoR2(m, newdata = te)
  null_te = PlackettLuce(te$G, npseudo = 0, maxit = 0)$null.loglik
  expect_equal(p$logLikNull, null_te)
  expect_false(isTRUE(all.equal(p$logLikNull,
                                partykit::node_party(m)$info$object$null.loglik)))
  expect_equal(round(p$logLikNull, 2), -685.20)
})

test_that("held-out GLMs keep the dispersion of the training fit (issue #50)", {
  skip_if_not_installed("gnm")
  suppressPackageStartupMessages(library(gnm))
  d = airquality[stats::complete.cases(airquality), ]
  idx = rep(1:3, length.out = nrow(d))
  train = d[idx != 1, ]
  test = d[idx == 1, ]
  
  # gaussian, with the maximum likelihood dispersion of logLik.gnm()
  g = gnm(Temp ~ Wind, family = gaussian(), data = train)
  s2 = g$deviance / nrow(train)
  mu = stats::predict(g, newdata = test, type = "response")
  ll = sum(stats::dnorm(test$Temp, mu, sqrt(s2), log = TRUE))
  expect_equal(deviance(g, newdata = test), -2 * ll)
  expect_equal(AIC(g, newdata = test), -2 * ll + 2 * 3)
  
  # Gamma
  g = gnm(Temp ~ Wind, family = Gamma(link = "log"), data = train)
  disp = g$deviance / nrow(train)
  mu = stats::predict(g, newdata = test, type = "response")
  ll = sum(stats::dgamma(test$Temp, 1 / disp, scale = mu * disp, log = TRUE))
  expect_equal(deviance(g, newdata = test), -2 * ll)
  expect_equal(AIC(g, newdata = train), stats::AIC(g))
  
  # inverse gaussian, checked against its density
  g = gnm(Temp ~ Wind, family = inverse.gaussian(link = "log"), data = train)
  disp = g$deviance / nrow(train)
  mu = stats::predict(g, newdata = test, type = "response")
  y = test$Temp
  ll = sum(-0.5 * log(2 * pi * disp * y^3) - (y - mu)^2 / (2 * disp * y * mu^2))
  expect_equal(deviance(g, newdata = test), -2 * ll)
  expect_equal(AIC(g, newdata = train), stats::AIC(g))
})
