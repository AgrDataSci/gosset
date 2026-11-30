## ----starting, message = FALSE, eval = TRUE, echo = TRUE----------------------
library("gosset")
library("PlackettLuce")
library("climatrends")
library("chirps")
library("ggplot2")

data("nicabean", package = "gosset")

dat = nicabean$trial

covar = nicabean$covar

traits = unique(dat$trait)

dat


## ----rankings, message = FALSE, eval = TRUE, echo = TRUE----------------------
R = vector(mode = "list", length = length(traits))

for (i in seq_along(traits)) {

  dat_i = subset(dat, dat$trait == traits[i])

  R[[i]] = rank_tricot2(data = dat_i,
                        items = "item",
                        input = "rank",
                        id = "id")
}


## ----kendall1, message=FALSE, eval=TRUE, echo=TRUE----------------------------
baseline = which(grepl("OverallAppreciation", traits))

kendall = lapply(R[-baseline], function(X){
  kendallTau(x = X, y = R[[baseline]])
})

kendall = do.call("rbind", kendall)

kendall$trait = traits[-baseline]

## ----kendall-top, include=FALSE-----------------------------------------------
top = kendall[order(-kendall$kendallTau), ][1:3, ]
top_txt = paste0(top$trait, " ($\\tau$ = ", round(top$kendallTau, 3), ")")

## ----kendall2, message=FALSE, eval=TRUE, echo=FALSE---------------------------

kendall = kendall[,c(5, 1:4)]
kendall[,2:4] = lapply(kendall[,2:4], function(x) round(x, 3))

kendall[,5] = formatC(kendall[,5], format = "e")

kendall = kendall[order(kendall$kendallTau), ]

kendall


## ----kendall_boost, message = FALSE, eval = TRUE, echo = TRUE-----------------

# lapply the bootstrap function and draw 50 data points
kendall = lapply(R[-baseline], function(x){
  kendallTau_bootstrap(x, 
                       R[[baseline]],
                       nboot = 50,
                       seed = 1206)
})

# put it in a data.frame
kendall = data.frame(trait = rep(traits[-baseline], each = 50),
                     kendallTau = unlist(kendall))

# define levels of traits to sort them out from highest to lowest kendall tau
lvls = unique(kendall$trait[order(kendall$kendallTau)])

kendall$trait = factor(kendall$trait, levels = lvls)

# plot the coefficients 
ggplot(kendall, aes(y = trait, x = kendallTau)) +
  geom_boxplot() +
  labs(y = "", x = "Correlation with the 'Overall appreciation'") +
  theme_minimal()


## ----PLmodel, message=FALSE, eval=TRUE, echo=TRUE-----------------------------

mod = lapply(R, PlackettLuce)


## ----worthmap, message=FALSE, eval=TRUE, echo=TRUE----------------------------
worth_map(mod,
          labels = traits,
          labels.order = rev(traits)) +
  labs(x = "Variety",
       y = "Trait")

## ----chirps, message=FALSE, eval=FALSE, echo=TRUE-----------------------------
# dates = c(min(covar[, "planting_date"]),
#            max(covar[, "planting_date"]) + 70)
# 
# chirps = get_chirps(covar[, c("longitude","latitude")],
#                      dates = as.character(dates),
#                      as.matrix = TRUE,
#                      server = "CHC")

## ----chirps2, message=FALSE, eval=TRUE, echo=FALSE----------------------------

load("nicabean_chirps.rda")


## ----chirps3, message=FALSE, eval=TRUE, echo=TRUE-----------------------------
newnames = dimnames(chirps)[[2]]
newnames = gsub("chirps-v2.0.", "", newnames)
newnames = gsub("[.]", "-", newnames)

dimnames(chirps)[[2]] = newnames

rain = rainfall(chirps, day.one = covar$planting_date, span = 45)

## ----grouped_ranking, message=FALSE, eval=TRUE, echo=TRUE---------------------
yield = which(grepl("Yield", traits))

G = group(R[[yield]], index = 1:length(R[[yield]]))

head(G)


## ----pltree, message=FALSE, eval=TRUE, echo=TRUE------------------------------
pldG = cbind(G, rain)

tree = pltree(G ~ Rtotal, data = pldG, alpha = 0.1)

print(tree)


## ----node_info, message=FALSE, eval=TRUE, echo=TRUE---------------------------
node_labels(tree)

node_rules(tree)

top_items(tree, top = 3)

## ----node_info2, message=FALSE, eval=TRUE,echo=TRUE---------------------------
plot(tree, ref = "Amadeus 77")

## ----rel1, message=FALSE, eval=FALSE, echo=TRUE-------------------------------
# reliability(tree, ref = "Amadeus 77")

## ----rel2, message=FALSE, eval=TRUE, echo=FALSE-------------------------------

rel = reliability(tree, ref = "Amadeus 77")

rel = rel[rel$reliability >= 0.5, ]

rel = rel[c(1:5)]

rel


## ----rel-text, include=FALSE--------------------------------------------------
rules = node_rules(tree)

n_above = sapply(rules$node, function(n) {
  sum(rel$node == n & rel$item != "Amadeus 77")
})

rel_txt = paste0(n_above, 
                 ifelse(n_above == 1, " variety outperforms", " varieties outperform"),
                 " Amadeus 77 where ", rules$rules, 
                 collapse = ", and ")

# the best variety in each node and its rank for yield across all farms
cf = coef(tree, log = FALSE)

best = colnames(cf)[apply(cf, 1, which.max)]

yield_rank = rank(-coef(PlackettLuce(R[[yield]]), log = FALSE))[best]

k = which.max(yield_rank)

if (yield_rank[k] > 1) {
  best_txt = paste0("For instance, ", best[k], " ranks ", yield_rank[k], 
                    " of ", ncol(cf), " varieties for yield across all farms, ",
                    "but it is the best variety where ", 
                    rules$rules[match(rownames(cf)[k], rules$node)], ".")
} else {
  best_txt = paste0(best[k], " is the best variety both across all farms and within the nodes.")
}

## ----regret, message=FALSE, eval=TRUE, echo=TRUE------------------------------
set.seed(1206)

reg = regret(tree)

reg[1:5, ]

## ----compare, message=FALSE, echo=TRUE, eval=TRUE, out.width="50%"------------
Overall = PlackettLuce(R[[baseline]])
Yield = PlackettLuce(R[[yield]])

compare(Overall, Yield) +
  labs(x = "Average log(worth)",
       y = "Difference (Overall appreciation - Yield)")

## ----compare-text, include=FALSE----------------------------------------------
items_ov = names(coef(Overall, log = FALSE))

gain = log(coef(Overall, log = FALSE)) - log(coef(Yield, log = FALSE)[items_ov])

best_gain = names(which.max(gain))

