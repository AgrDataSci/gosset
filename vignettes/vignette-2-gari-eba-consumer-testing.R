## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(warning = FALSE, message = FALSE)

## ----starting, message = FALSE, eval = TRUE, echo = TRUE----------------------
library("gosset")
library("PlackettLuce")
library("ggplot2")
library("patchwork")

data("cassava", package = "gosset")

dat = cassava

# the columns with the three genotypes each consumer tasted
pack = c("option_a", "option_b", "option_c")

# the local check
check = "Obasanjo-2"

markets = c("Nigeria", "Cameroon")

## ----design, message = FALSE, eval = TRUE, echo = TRUE------------------------
design = table(unlist(dat[pack]), rep(dat$country, times = length(pack)))

design

shared = rownames(design)[rowSums(design > 0) == 2]

shared

## ----rank, message = FALSE, eval = TRUE, echo = TRUE--------------------------
traits = list()

R = list()

for (m in markets) {

  dat_m = dat[dat$country == m, ]

  # traits with answers in this market
  tr = sub("_pos$", "", grep("_pos$", names(dat_m), value = TRUE))

  tr = tr[colSums(!is.na(dat_m[paste0(tr, "_pos")])) > 0]

  traits[[m]] = tr

  R[[m]] = lapply(tr, function(t) {
    rank_tricot(dat_m,
                items = pack,
                input = paste0(t, c("_pos", "_neg")),
                validate.rankings = TRUE)
  })

  names(R[[m]]) = tr

}

traits

## ----plfit, message = FALSE, eval = TRUE, echo = TRUE-------------------------
mod = lapply(R, function(r) lapply(r, PlackettLuce))

## ----reliability, message = FALSE, eval = TRUE, echo = TRUE-------------------
rel = lapply(markets, function(m) {
  r = reliability(mod[[m]][["overall"]], ref = check)
  r$market = m
  r
})

rel = do.call("rbind", rel)

rel = rel[rel$item != check, ]

ggplot(rel, aes(x = reliability,
                y = reorder(item, reliability))) +
  geom_vline(xintercept = 0.5,
             colour = "grey40",
             linewidth = 0.8) +
  geom_errorbar(aes(xmin = reliability - reliabilitySE,
                    xmax = reliability + reliabilitySE),
                width = 0.2,
                colour = "grey40") +
  geom_point(size = 2.5, colour = "#2166ac") +
  facet_wrap(~ market, scales = "free_y") +
  theme_bw() +
  theme(panel.grid.minor = element_blank()) +
  labs(x = "Probability of being preferred over Obasanjo-2",
       y = "")

## ----reliability-text, include=FALSE------------------------------------------
above = rel[rel$reliability - rel$reliabilitySE > 0.5, ]

above_txt = sapply(markets, function(m) {
  x = as.character(above$item[above$market == m])
  if (length(x) == 0) return("no genotype")
  paste(x, collapse = ", ")
})

## ----shared, message = FALSE, eval = TRUE, echo = TRUE------------------------
rel_shared = rel[rel$item %in% shared, ]

ggplot(rel_shared, aes(x = reliability, y = market)) +
  geom_vline(xintercept = 0.5,
             colour = "grey40",
             linewidth = 0.8) +
  geom_errorbar(aes(xmin = reliability - reliabilitySE,
                    xmax = reliability + reliabilitySE),
                width = 0.2,
                colour = "grey40") +
  geom_point(size = 2.5, colour = "#2166ac") +
  facet_wrap(~ item, ncol = 1) +
  theme_bw() +
  theme(panel.grid.minor = element_blank()) +
  labs(x = "Probability of being preferred over Obasanjo-2",
       y = "")

## ----shared-text, include=FALSE-----------------------------------------------
# a genotype beats the check when its bar stays above 0.5
shared_txt = sapply(markets, function(m) {
  x = rel_shared[rel_shared$market == m, ]
  above = as.character(x$item[x$reliability - x$reliabilitySE > 0.5])
  if (length(above) == 0) {
    return(paste0("In ", m, ", no shared genotype beats Obasanjo-2."))
  }
  paste0("In ", m, ", ", paste(above, collapse = " and "), 
         ifelse(length(above) == 1, " beats", " beat"), " Obasanjo-2.")
})

# genotypes preferred over the check in one market and not in the other
side = tapply(rel_shared$reliability > 0.5, 
              list(as.character(rel_shared$item), rel_shared$market), 
              identity)

flip = rownames(side)[side[, "Nigeria"] != side[, "Cameroon"]]

if (length(flip) > 0) {
  flip_txt = paste0("The markets disagree on ", paste(flip, collapse = " and "), 
                    ", preferred over the check in one market and not in the other. ",
                    "A breeding programme serving both markets needs separate ",
                    "product profiles, or separate recommendations, for each.")
} else {
  flip_txt = paste0("The shared genotypes stand on the same side of the check in ",
                    "both markets, so the two markets agree on these genotypes.")
}

## ----kendall, message = FALSE, eval = TRUE, echo = TRUE-----------------------
kendall = lapply(markets, function(m) {
  tr = setdiff(traits[[m]], "overall")
  k = lapply(tr, function(t) {
    kendallTau(R[[m]][[t]], R[[m]][["overall"]])
  })
  k = do.call("rbind", k)
  k$trait = tr
  k$market = m
  k
})

kendall = do.call("rbind", kendall)

ggplot(kendall, aes(x = kendallTau,
                    y = reorder(trait, kendallTau))) +
  geom_col(width = 0.6, fill = "#2166ac") +
  facet_wrap(~ market, scales = "free_y") +
  theme_bw() +
  theme(panel.grid.minor = element_blank()) +
  labs(x = "Kendall tau with overall acceptance",
       y = "")

## ----kendall-text, include=FALSE----------------------------------------------
top_trait = sapply(markets, function(m) {
  x = kendall[kendall$market == m, ]
  x$trait[which.max(x$kendallTau)]
})

## ----worth, message = FALSE, eval = TRUE, echo = TRUE, fig.height = 7---------
maps = lapply(markets, function(m) {
  worth_map(mod[[m]], labels = traits[[m]]) +
    labs(title = m, x = "", y = "")
})

maps[[1]] / maps[[2]]

## ----tree, message = FALSE, eval = TRUE, echo = TRUE--------------------------
nga = dat$country == "Nigeria"

G = rank_tricot(dat[nga, ],
                items = pack,
                input = c("overall_pos", "overall_neg"),
                group = TRUE,
                validate.rankings = TRUE)

covar = dat[nga, c("gender", "age", "marital_status", "occupation")]

covar$gender = factor(covar$gender)

covar$marital_status = factor(covar$marital_status)

covar$occupation = factor(covar$occupation)

pld = cbind(G, covar)

tree = pltree(G ~ gender + age + marital_status + occupation,
              data = pld,
              alpha = 0.05,
              minsize = 50)

tree

## ----tree-text, include=FALSE-------------------------------------------------
n_nodes = length(partykit::nodeids(tree, terminal = TRUE))

if (n_nodes > 1) {
  tree_txt = paste0("The tree splits Nigerian consumers into ", n_nodes,
                    " segments, with the rules ",
                    paste(node_rules(tree)$rules, collapse = "; "),
                    ". Each segment ranks the genotypes differently, so a clone can be accepted in one segment and not in another.")
} else {
  tree_txt = "The tree finds no split at the 0.05 level. Nigerian consumers rank the genotypes alike across gender, age, marital status and occupation, so one recommendation serves the whole market."
}

## ----tree-plot, message = FALSE, eval = TRUE, echo = TRUE, fig.height = 6-----
plot(tree, ref = check)

## ----index-weights, message = FALSE, eval = TRUE, echo = TRUE-----------------
breeder = list(
  Nigeria = c(taste = 0.30, stretchability = 0.25, mouldability = 0.15,
              smoothness = 0.15, colour = 0.15),
  Cameroon = c(taste = 0.30, stretchability = 0.25, firmness = 0.15,
               odour = 0.15, colour = 0.15)
)

data_weights = lapply(markets, function(m) {
  k = kendall[kendall$market == m, ]
  w = pmax(k$kendallTau, 0)
  names(w) = k$trait
  w / sum(w)
})

names(data_weights) = markets

data_weights

## ----index, message = FALSE, eval = TRUE, echo = TRUE, fig.height = 6---------
selection_score = function(models, w) {
  items = names(coef(models[["overall"]], log = FALSE))
  worth = sapply(names(w), function(t) {
    coef(models[[t]], log = FALSE)[items]
  })
  score = as.vector(worth %*% w)
  data.frame(item = items, score = score)
}

select = data.frame()

for (m in markets) {

  for (s in c("Breeder weights", "Data weights")) {

    w = if (s == "Breeder weights") breeder[[m]] else data_weights[[m]]

    x = selection_score(mod[[m]], w)

    x$market = m

    x$scheme = s

    select = rbind(select, x)

  }

}

average = data.frame(market = markets,
                     average = sapply(markets, function(m) {
                       1 / length(coef(mod[[m]][["overall"]]))
                     }))

ggplot(select, aes(x = score, y = reorder(item, score))) +
  geom_col(width = 0.6, fill = "#2166ac") +
  geom_vline(data = average,
             aes(xintercept = average),
             linetype = "dashed",
             colour = "grey40") +
  facet_grid(market ~ scheme, scales = "free_y", space = "free_y") +
  theme_bw() +
  theme(panel.grid.minor = element_blank()) +
  labs(x = "Selection score", y = "")

## ----index-text, include=FALSE------------------------------------------------
top_index = function(m, s) {
  x = select[select$market == m & select$scheme == s, ]
  x = x[order(-x$score), ]
  paste(x$item[1:2], collapse = " and ")
}

