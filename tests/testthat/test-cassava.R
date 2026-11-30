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

test_that("coordinates fall inside the country and state of each record", {
  expect_false(anyNA(cassava$latitude))
  expect_false(anyNA(cassava$longitude))
  
  # coordinates are rounded to two decimals, as in the tricot data publication
  expect_equal(cassava$latitude, round(cassava$latitude, 2))
  expect_equal(cassava$longitude, round(cassava$longitude, 2))
  
  cam = cassava$country == "Cameroon"
  
  # the Cameroon trial took place in the Littoral zone
  expect_true(all(cassava$latitude[cam] > 3.5 & cassava$latitude[cam] < 5.2))
  expect_true(all(cassava$longitude[cam] > 9.3 & cassava$longitude[cam] < 10.6))
  
  # ids are tricot-data site ids, trial id then package number
  expect_true(all(grepl("^(8689c5ca397v|1a0d475458cv|5bb32037a69v)-[0-9]+$", 
                        cassava$id)))
  expect_false(anyDuplicated(cassava$id) > 0)
  expect_true(all(grepl("^8689c5ca397v-", cassava$id[cam])))
  
  # Osun State lies west of 6 E and Benue State east of 7.5 E
  osun = grepl("^1a0d475458cv-", cassava$id)
  benue = grepl("^5bb32037a69v-", cassava$id)
  expect_equal(sum(osun), 300L)
  expect_equal(sum(benue), 300L)
  expect_true(all(cassava$longitude[osun] < 6))
  expect_true(all(cassava$longitude[benue] > 7.5))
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
