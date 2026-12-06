test_that("kendallTau_permute tests every pair of groups", {
  set.seed(42)
  x = rnorm(90)
  y = x + rnorm(90)
  split = rep(c("A", "B", "C"), length.out = 90)
  
  res = kendallTau_permute(x, y, split, n.permutations = 20)
  
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 3L)
  expect_named(res, c("group1", "group2", "observed_diff", "p_value"))
  expect_true(all(res$p_value >= 0 & res$p_value <= 1))
  expect_true(all(res$observed_diff >= 0))
})

test_that("kendallTau_permute runs in a single process", {
  # it must not depend on the number of cores, which broke it on Windows
  expect_false("parallel" %in% names(getNamespaceImports("gosset")))
  
  set.seed(1)
  x = rnorm(40)
  y = rnorm(40)
  split = rep(c("A", "B"), each = 20)
  
  res = kendallTau_permute(x, y, split, n.permutations = 10)
  expect_equal(nrow(res), 1L)
})

test_that("kendallTau_permute checks its input", {
  expect_error(kendallTau_permute(1:10, 1:10, rep("A", 10)), 
               "at least two groups")
  expect_error(kendallTau_permute(1:10, 1:9, rep(c("A", "B"), 5)),
               "same length")
})

test_that("kendallTau_permute counts permutations tied with the observed difference (issue #50)", {
  set.seed(42)
  x = round(rnorm(60), 6)
  y = round(rnorm(60), 6)
  split = rep(c("Group1", "Group2", "Group3"), length.out = 60)
  set.seed(7)
  res = kendallTau_permute(x, y, split, n.permutations = 40)
  expect_equal(res$observed_diff[1], 12 / 95)
  expect_equal(res$p_value[1], 0.725)
})
