test_that("btpermute() runs when BradleyTerry2 is installed", {
  skip_if_not_installed("BradleyTerry2")
  skip_on_cran()
  data("kenyachoice", package = "gosset")
  # fewer iterations than predictors used to fail with
  # 'subscript out of bounds'
  mod = suppressWarnings(btpermute(contests = kenyachoice$contests,
                                   predictors = kenyachoice$predictors,
                                   n.iterations = 2, seed = 1))
  expect_s3_class(mod, "gosset_btpermute")
})

test_that("btpermute() indexes items by factor level, including items that never play first", {
  skip_if_not_installed("BradleyTerry2")
  skip_on_cran()
  data("kenyachoice", package = "gosset")
  contests = kenyachoice$contests
  # in kenyachoice item J never plays first, and the first appearance of 
  # the items differs from the order of the levels (issue #48)
  expect_false("J" %in% as.character(unique(contests[[2]])))
  fit = function(x) {
    suppressWarnings(btpermute(contests = x,
                               predictors = kenyachoice$predictors,
                               n.iterations = 2, seed = 1))
  }
  m1 = fit(contests)
  # every contest enters the model, those with J included
  expect_equal(length(stats::fitted(m1$model)), nrow(contests))
  # the item table follows the factor levels, so reordering the contests
  # does not change the fit
  set.seed(3)
  m2 = fit(contests[sample(nrow(contests)), ])
  expect_equal(stats::deviance(m2$model), stats::deviance(m1$model))
})

test_that("btpermute() runs with a single predictor (issue #50)", {
  skip_if_not_installed("BradleyTerry2")
  skip_on_cran()
  data("kenyachoice", package = "gosset")
  set.seed(1)
  noise = data.frame(n1 = runif(nrow(kenyachoice$predictors)))
  mod = suppressWarnings(suppressMessages(
    btpermute(kenyachoice$contests, noise, n.iterations = 5, seed = 2)))
  expect_s3_class(mod, "gosset_btpermute")
})
