# Add four survey variables to the cassava data
#
# Adds latitude, longitude, marital_status and occupation to the cassava
# data, taken from the replication data of Olaosebikan et al. (2023)
# https://github.com/AgrDataSci/rtbfoods-consumer-testing
#
# The 27 original columns are not touched. The new columns go after them,
# so code that selects columns by position keeps working.
#
# Run from the package root. The script stops if its result differs from
# the data already in data/cassava.rda.

load("data/cassava.rda")

packaged = cassava

# keep the original columns, so the script can run again on updated data
cassava = cassava[, 1:27]

# replication data of the paper, fixed to one commit
url = paste0("https://raw.githubusercontent.com/AgrDataSci/",
             "rtbfoods-consumer-testing/",
             "f6180d833a984e7e15ce44a19ad37cf45039d2cf/",
             "data/cassava-tricot-data.csv")

src = read.csv(url, stringsAsFactors = FALSE, na.strings = c("NA", ""))

# records are in the same order in both files
stopifnot(identical(as.character(src$id), cassava$id))
stopifnot(identical(src$country, cassava$country))

# .........................................
# .........................................
# Coordinates ####
# they give the place of testing, shared by the participants tested there
# the replication data hold latitude and longitude swapped for Cameroon,
# around 9.6 N and 4.2 E, which falls in Nigeria
cam = src$country == "Cameroon"

latitude = ifelse(cam, src$longitude, src$latitude)

longitude = ifelse(cam, src$latitude, src$longitude)

stopifnot(!anyNA(latitude), !anyNA(longitude))
stopifnot(all(latitude[cam] > 1.6 & latitude[cam] < 13.1))
stopifnot(all(longitude[cam] > 8.4 & longitude[cam] < 16.2))

# .........................................
# .........................................
# Marital status ####
# recorded in Nigeria only
marital_status = src$marital_status

table(marital_status, src$country, useNA = "always")

# .........................................
# .........................................
# Occupation ####
# Nigeria recorded free text and Cameroon closed classes
# both are grouped into the classes of the Cameroon survey, plus "Student"
# participants who farm alongside another activity are in "Farming"
occ = trimws(src$occupation)

# Cameroon answers under "Other" are detailed in a second column
oth = occ == "Other" & !is.na(src$occupation_oth)

occ[oth] = trimws(src$occupation_oth[oth])

occ = tolower(occ)

# the first rule that matches wins
rules = c("Self-employed off farm" = "self[- ]?employed",
          "Farming" = "farm|cattle|poultry",
          "Student" = "student",
          "Housewife" = "house ?wi[fv]e",
          "Salaried employment" = paste0("salaried|teach|civil serv|nurs|",
                                         "police|security|pharmacy|medical|",
                                         "research|social worker|manager|",
                                         "staff|sales"),
          "Other" = "^non$|^other$|unemployed|retired|apprentice|trainee|pastor")

occupation = rep(NA_character_, length(occ))

for (i in seq_along(rules)) {
  hit = is.na(occupation) & grepl(rules[i], occ)
  occupation[hit] = names(rules)[i]
}

# answers that match no rule are trade, business, processing, crafts
# and transport
occupation[is.na(occupation)] = "Self-employed off farm"

table(occupation, src$country)

# .........................................
# .........................................
# Write ####
cassava$latitude = latitude

cassava$longitude = longitude

cassava$marital_status = marital_status

cassava$occupation = occupation

# check against the data in the package before writing
if (ncol(packaged) == 31) {
  stopifnot(isTRUE(all.equal(cassava, packaged)))
}

save(cassava, file = "data/cassava.rda")
