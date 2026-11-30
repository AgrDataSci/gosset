# Add four survey variables to the cassava data and fix the Nigerian ids
#
# Adds latitude, longitude, marital_status and occupation to the cassava
# data, and swaps the Nigerian id prefixes so they give the state of
# testing. Released in gosset 2.0.1.
#
# Sources
# tricot data publication, doi:10.5281/zenodo.17112491, CC0 1.0
#   trials 8689c5ca397v (Cameroon), 1a0d475458cv (Osun State)
#   and 5bb32037a69v (Benue State)
# replication data of Olaosebikan et al. (2023)
#   https://github.com/AgrDataSci/rtbfoods-consumer-testing
#
# The new columns go after the original ones, so code that selects
# columns by position keeps working.
#
# Run from the package root. Needs the jsonlite package. The script stops
# if its result differs from the data already in data/cassava.rda.

load("data/cassava.rda")

packaged = cassava

# keep the original columns, so the script can run again on updated data
cassava = cassava[, 1:27]

# .........................................
# .........................................
# Ids ####
# The Nigerian prefixes were swapped at data collection. tricot-data shows
# the ClimMob project coded "nigeria_benue" ran in Osun State and the one
# coded "nigeria_osun" ran in Benue State. Prefixes now give the state.
# Restore the prefixes of 2.0.0 first, so the script works on either version
swap = function(x) {
  osun = grepl("^Osun-", x)
  benue = grepl("^Benue-", x)
  x[osun] = sub("^Osun-", "Benue-", x[osun])
  x[benue] = sub("^Benue-", "Osun-", x[benue])
  x
}

if (ncol(packaged) == 31) {
  cassava$id = swap(cassava$id)
}

old_id = cassava$id

cassava$id = swap(cassava$id)

# .........................................
# .........................................
# Coordinates ####
# from tricot-data, rounded to two decimals to protect participants
# they give the place of testing, shared by the participants tested there
tricot = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/data/cassava/"

trials = c(Osun = "1a0d475458cv",
           Benue = "5bb32037a69v",
           Cameroon = "8689c5ca397v")

files = c("cassava-NGA-1a0d475458cv.json",
          "cassava-NGA-5bb32037a69v.json",
          "cassava-CMR-8689c5ca397v.json")

sites = lapply(paste0(tricot, files), function(x) {
  jsonlite::fromJSON(x)$site_data[, c("site_id", "latitude", "longitude", "age")]
})

sites = do.call("rbind", sites)

# site id is the trial id plus the package number
nga = cassava$country == "Nigeria"

state = ifelse(nga, sub("-pkg.*", "", cassava$id), "Cameroon")

number = ifelse(nga, sub(".*-pkg", "", cassava$id), cassava$id)

site_id = paste(trials[state], number, sep = "-")

i = match(site_id, sites$site_id)

stopifnot(!anyNA(i), identical(as.integer(sites$age[i]), as.integer(cassava$age)))

latitude = sites$latitude[i]

longitude = sites$longitude[i]

# Osun State lies west of 6 E and Benue State east of 7.5 E
stopifnot(all(longitude[state == "Osun"] < 6),
          all(longitude[state == "Benue"] > 7.5))

# .........................................
# .........................................
# Survey variables ####
# marital status and occupation are not in tricot-data
# they come from the replication data of the study, fixed to one commit
url = paste0("https://raw.githubusercontent.com/AgrDataSci/",
             "rtbfoods-consumer-testing/",
             "f6180d833a984e7e15ce44a19ad37cf45039d2cf/",
             "data/cassava-tricot-data.csv")

src = read.csv(url, stringsAsFactors = FALSE, na.strings = c("NA", ""))

# records are in the same order, with the ids of 2.0.0
stopifnot(identical(as.character(src$id), old_id))
stopifnot(identical(src$country, cassava$country))

# marital status was recorded in Nigeria only
marital_status = src$marital_status

table(marital_status, src$country, useNA = "always")

# Occupation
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

for (r in seq_along(rules)) {
  hit = is.na(occupation) & grepl(rules[r], occ)
  occupation[hit] = names(rules)[r]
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
