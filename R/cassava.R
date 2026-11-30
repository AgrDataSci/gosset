#' Gari-Eba Consumer Acceptability in Cameroon and Nigeria
#'
#' Data from decentralized consumer trials of gari-eba, a sub-product of 
#' cassava (\emph{Manihot esculenta} Crantz). Consumer testing was carried 
#' out in 2022 in Cameroon and Nigeria using the tricot approach. Diverse consumers in villages,
#' towns and cities evaluated the overall acceptability of 
#' gari-eba made from 13 cassava genotypes. Apart from overall preference of the 
#' samples, the following traits were evaluated for eba based on the 
#' triangulated insights obtained by earlier survey and participatory work in 
#' the three areas. Nigeria (Osun and Benue States): colour, smoothness,
#' mouldability, stretchability, and taste. Cameroon (Littoral zone): colour,
#' odour, taste, firmness and stretchability. Traits in common are: colour,
#' taste and stretchability.
#' 
#' The survey variables \code{latitude}, \code{longitude}, 
#' \code{marital_status} and \code{occupation} were added in 2.0.1. 
#' Coordinates come from the tricot data publication, which rounds them to 
#' two decimals (about 1.1 km) to protect participants. They give the place 
#' of testing and are shared by all participants tested there. Marital 
#' status and occupation come from the replication data of the study.
#' 
#' The data are dedicated to the public domain under CC0 1.0, as in the 
#' tricot data publication. Please cite the data publication and the study.
#' 
#' @keywords dataset
#' @format A data frame with 1000 records and 31 variables
#' \describe{
#'     \item{\code{id}}{The site id in the tricot data publication, made of 
#'     the trial id and the package number. Trial 8689c5ca397v was tested in 
#'     Cameroon, 1a0d475458cv in Osun State and 5bb32037a69v in Benue State.}
#'     \item{\code{option_a}}{The name of genotype A in the comparison.}
#'     \item{\code{option_b}}{The name of genotype B in the comparison.}
#'     \item{\code{option_c}}{The name of genotype C in the comparison.}
#'     \item{\code{country}}{The country where the experiment was conducted.}
#'     \item{\code{gender}}{The participant gender.}
#'     \item{\code{age}}{The participant age.}
#'     \item{\code{consumption}}{Indicates how often the participant consumes eba.}
#'     \item{\code{consumptionform}}{Indicates in which meal the participant consumes eba.}
#'     \item{\code{colour_pos}}{The sample ranked as best for colour ("A",
#'     "B" or "C").}
#'     \item{\code{colour_neg}}{The sample ranked as worst for colour ("A",
#'     "B" or "C").}
#'     \item{\code{smoothness_pos}}{The sample ranked as best for smoothness ("A",
#'     "B" or "C").}
#'     \item{\code{smoothness_neg}}{The sample ranked as worst for smoothness ("A",
#'     "B" or "C").}
#'     \item{\code{mouldability_pos}}{The sample ranked as best for mouldability ("A",
#'     "B" or "C").}
#'     \item{\code{mouldability_neg}}{The sample ranked as worst for mouldability ("A",
#'     "B" or "C").}
#'     \item{\code{stretchability_pos}}{The sample ranked as best for stretchability ("A",
#'     "B" or "C").}
#'     \item{\code{stretchability_neg}}{The sample ranked as worst for stretchability ("A",
#'     "B" or "C").}
#'     \item{\code{taste_pos}}{The sample ranked as best for taste ("A",
#'     "B" or "C").}
#'     \item{\code{taste_neg}}{The sample ranked as worst for taste ("A",
#'     "B" or "C").}
#'     \item{\code{odour_pos}}{The sample ranked as best for odour ("A",
#'     "B" or "C").}
#'     \item{\code{odour_neg}}{The sample ranked as worst for odour ("A",
#'     "B" or "C").}
#'     \item{\code{firmness_pos}}{The sample ranked as best for firmness ("A",
#'     "B" or "C").}
#'     \item{\code{firmness_neg}}{The sample ranked as worst for firmness ("A",
#'     "B" or "C").}
#'     \item{\code{overall_pos}}{The sample ranked as best overall ("A",
#'     "B" or "C").}
#'     \item{\code{overall_neg}}{The sample ranked as worst overall ("A",
#'     "B" or "C").}
#'     \item{\code{reason_like}}{Open question for the reason why the participant ranked the best 
#'     sample as "best".}
#'     \item{\code{reason_dislike}}{Open question for the reason why the participant ranked the worst 
#'     sample as "worst".}
#'     \item{\code{latitude}}{Latitude of the place where the participant 
#'     tested the samples, in decimal degrees.}
#'     \item{\code{longitude}}{Longitude of the place where the participant 
#'     tested the samples, in decimal degrees.}
#'     \item{\code{marital_status}}{The participant marital status ("Married",
#'     "Single" or "Widow(er)"). Recorded in Nigeria only.}
#'     \item{\code{occupation}}{The participant occupation in six classes 
#'     ("Farming", "Self-employed off farm", "Salaried employment", "Student",
#'     "Housewife" or "Other"). "Farming" includes participants who farm 
#'     alongside another activity.}
#' }
#' @source
#' de Sousa, K., Laporte, M.-A., et al. (2025). Global multi-crop 
#' agricultural trial data supported by citizen science [Dataset]. Zenodo.
#' \doi{10.5281/zenodo.17112491}. Trials 8689c5ca397v (Cameroon), 
#' 1a0d475458cv (Osun State) and 5bb32037a69v (Benue State).
#' 
#' Olaosebikan, O., et al. (2023). Drivers of consumer acceptability of 
#' cassava gari-eba food products across cultural and environmental settings 
#' using the triadic comparison of technologies approach (tricot). 
#' Journal of the Science of Food and Agriculture. 
#' \doi{10.1002/jsfa.12867}
"cassava"
