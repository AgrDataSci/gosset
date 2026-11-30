data("cassava", package = "gosset")

legacy = c("id", "option_a", "option_b", "option_c", "country", "gender",
           "age", "consumption", "consumptionform", "colour_pos",
           "colour_neg", "smoothness_pos", "smoothness_neg",
           "mouldability_pos", "mouldability_neg", "stretchability_pos",
           "stretchability_neg", "taste_pos", "taste_neg", "odour_pos",
           "odour_neg", "firmness_pos", "firmness_neg", "overall_pos",
           "overall_neg", "reason_like", "reason_dislike")

survey = c("latitude", "longitude", "marital_status", "occupation")

test_that("cassava keeps its 27 original columns in place", {
  expect_s3_class(cassava, "data.frame")
  expect_equal(nrow(cassava), 1000L)
  expect_equal(names(cassava)[1:27], legacy)
})

test_that("cassava has the four survey variables after the original ones", {
  expect_equal(names(cassava)[28:31], survey)
  expect_type(cassava$latitude, "double")
  expect_type(cassava$longitude, "double")
  expect_type(cassava$marital_status, "character")
  expect_type(cassava$occupation, "character")
})

test_that("coordinates fall inside the country of each record", {
  expect_false(anyNA(cassava$latitude))
  expect_false(anyNA(cassava$longitude))

  cam = cassava$country == "Cameroon"

  # Cameroon spans about 1.6 to 13.1 N and 8.4 to 16.2 E
  expect_true(all(cassava$latitude[cam] > 1.6 & cassava$latitude[cam] < 13.1))
  expect_true(all(cassava$longitude[cam] > 8.4 & cassava$longitude[cam] < 16.2))

  # the trial took place in the Littoral zone, south of 6 N
  expect_true(all(cassava$latitude[cam] < 6))

  # Nigeria spans about 4.2 to 13.9 N and 2.6 to 14.7 E
  expect_true(all(cassava$latitude[!cam] > 4.2 & cassava$latitude[!cam] < 13.9))
  expect_true(all(cassava$longitude[!cam] > 2.6 & cassava$longitude[!cam] < 14.7))
})

test_that("marital status and occupation hold the documented classes", {
  cam = cassava$country == "Cameroon"

  expect_true(all(is.na(cassava$marital_status[cam])))
  expect_setequal(unique(cassava$marital_status[!cam]),
                  c("Married", "Single", "Widow(er)"))

  expect_false(anyNA(cassava$occupation))
  expect_setequal(unique(cassava$occupation),
                  c("Farming", "Self-employed off farm", "Salaried employment",
                    "Student", "Housewife", "Other"))
})
