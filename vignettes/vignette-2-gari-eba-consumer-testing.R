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

## ----tpp, message = FALSE, eval = TRUE, echo = TRUE---------------------------
# requirement levels of the profile traits, GloMIP, retrieved 30 November 2026
# TPP00599 (Nigeria) and TPP00600 (Cameroon)
tpp = data.frame(
  market = rep(markets, each = 5),
  trait = c("colour", "smoothness", "mouldability", "stretchability", "taste",
            "colour", "firmness", "stretchability", "taste", "odour"),
  tpp_trait = c("Eba Color", "Eba Texture", "Eba Texture", "Eba Texture", "Taste",
                "Eba Color", "Eba Texture", "Eba Texture", "Taste", NA),
  requirement = c(rep("Essential: Maintain", 4), "Nice to Have",
                  rep("Essential: Maintain", 4), NA)
)

## ----gate, message = FALSE, eval = TRUE, echo = TRUE--------------------------
gate = data.frame()

for (m in markets) {
  
  essential = tpp$trait[tpp$market == m & grepl("^Essential", tpp$requirement)]
  
  for (t in essential) {
    
    r = reliability(mod[[m]][[t]], ref = check)
    
    r = r[r$item != check, ]
    
    gate = rbind(gate, data.frame(market = m,
                                  trait = t,
                                  item = as.character(r$item),
                                  reliability = r$reliability,
                                  worse = r$reliability + r$reliabilitySE < 0.5))
    
  }
  
}

gate[gate$worse, ]

## ----gate-text, include=FALSE-------------------------------------------------
gate_txt = sapply(markets, function(m) {
  x = gate[gate$market == m & gate$worse, ]
  if (nrow(x) == 0) return(paste0("In ", m, ", all clones pass the gate."))
  by_item = tapply(x$trait, x$item, paste, collapse = " and ")
  paste0("In ", m, ", ", 
         paste0(names(by_item), " (", by_item, ")", collapse = ", "),
         ifelse(length(by_item) == 1, " falls", " fall"), 
         " below the check and leave the selection.")
})

## ----index-weights, message = FALSE, eval = TRUE, echo = TRUE-----------------
tier = c("Essential: Improve" = 3, "Essential: Maintain" = 2, "Nice to Have" = 1)

tpp$tier = ifelse(is.na(tpp$requirement), 0, tier[tpp$requirement])

# tricot traits that map onto the same profile trait share its weight
key = paste(tpp$market, tpp$tpp_trait)

tpp$weight = tpp$tier / ave(tpp$tier, key, FUN = length)

tpp$weight = ave(tpp$weight, tpp$market, FUN = function(x) x / sum(x))

profile_weights = lapply(markets, function(m) {
  x = tpp[tpp$market == m, ]
  setNames(x$weight, x$trait)
})

data_weights = lapply(markets, function(m) {
  k = kendall[kendall$market == m, ]
  w = pmax(k$kendallTau, 0)
  setNames(w / sum(w), k$trait)
})

names(profile_weights) = names(data_weights) = markets

weights = do.call("rbind", lapply(markets, function(m) {
  data.frame(market = m,
             trait = names(profile_weights[[m]]),
             profile = round(profile_weights[[m]], 2),
             data = round(data_weights[[m]][names(profile_weights[[m]])], 2))
}))

rownames(weights) = NULL

weights

## ----weights-text, include=FALSE----------------------------------------------
gap_txt = sapply(markets, function(m) {
  x = weights[weights$market == m, ]
  x$trait[which.max(x$data - x$profile)]
})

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
  
  for (s in c("Profile weights", "Data weights")) {
    
    w = if (s == "Profile weights") profile_weights[[m]] else data_weights[[m]]
    
    x = selection_score(mod[[m]], w)
    
    x$market = m
    
    x$scheme = s
    
    select = rbind(select, x)
    
  }
  
}

failed = paste(gate$market, gate$item)[gate$worse]

select$gate = ifelse(paste(select$market, select$item) %in% failed, 
                     "Worse than the check", 
                     "Passes the gate")

average = data.frame(market = markets,
                     average = sapply(markets, function(m) {
                       1 / length(coef(mod[[m]][["overall"]]))
                     }))

ggplot(select, aes(x = score, y = reorder(item, score), fill = gate)) +
  geom_col(width = 0.6) +
  geom_vline(data = average, 
             aes(xintercept = average),
             linetype = "dashed",
             colour = "grey40") +
  facet_grid(market ~ scheme, scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c("Passes the gate" = "#2166ac",
                               "Worse than the check" = "grey75")) +
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom") +
  labs(x = "Selection score", y = "", fill = "")

## ----index-text, include=FALSE------------------------------------------------
decide = function(m, s) {
  x = select[select$market == m & select$scheme == s & 
               select$gate == "Passes the gate", ]
  ck = x$score[x$item == check]
  x = x[x$item != check, ]
  x = x[order(-x$score), ]
  above = x$item[x$score > ck]
  if (length(above) == 0) {
    return(paste0("in ", m, " no clone that passes the gate scores above Obasanjo-2"))
  }
  paste0("in ", m, " ", paste(above, collapse = ", "), 
         ifelse(length(above) == 1, " scores", " score"), 
         " above Obasanjo-2")
}

