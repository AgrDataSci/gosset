#' Get node labels and rules used in a party tree
#' 
#' Returns the covariates used to split a recursive
#'  partitioning tree and the rules that were applied 
#'  to build the tree 
#' 
#' 
#' @param x an object of class \code{party} or \code{PlackettLuce}
#' @param log logical, if \code{TRUE} log-worth coefficients are 
#'  displayed instead of worth
#' @param ref optional, character or integer for the reference item when
#'  \var{log} = \code{TRUE}
#' @param ... additional arguments passed to methods. See details
#' @details 
#' multcomp = TRUE adds multi-comparison letters from multcompView
#' ci.level = numeric for the confidence interval levels
#' @return a vector with the node labels, 
#'  a data.frame with node rules, a ggplot object
#' @author Kauê de Sousa
#' @examples 
#' \donttest{
#' library("PlackettLuce")
#' library("ggplot2")
#' 
#' data("beans", package = "PlackettLuce")
#' 
#' G = rank_tricot(data = beans,
#'                 items = c(1:3),
#'                 input = c(4:5),
#'                 group = TRUE,
#'                 additional.rank = beans[c(6:8)])
#'   
#' pld = cbind(G, beans[,c("maxTN", "season", "lon")])
#'
#' tree = pltree(G ~ maxTN + season + lon, data = pld)
#' 
#' node_labels(tree)
#' 
#' node_rules(tree)
#' 
#' top_items(tree)
#' 
#' plot(tree)
#' 
#' plot(tree, log = FALSE)
#' 
#' #################################
#' 
#' # Plot PlackettLuce 
#' R = matrix(c(1, 2, 4, 3,
#'              4, 1, 2, 3,
#'              2, 4, 1, 3,
#'              1, 2, 3, 0,
#'              2, 1, 4, 3,
#'              1, 4, 3, 2), nrow = 6, byrow = TRUE)
#' colnames(R) = c("apple", "banana", "orange", "pear")
#' R = as.rankings(R)
#' 
#' mod = PlackettLuce(R)
#' 
#' plot(mod)
#' 
#' }
#' 
#' @importFrom stats update
#' @importFrom partykit nodeids
#' @importFrom psychotools itempar
#' @importFrom qvcalc qvcalc
#' @importFrom stats coef
#' @importFrom ggplot2 ggplot aes geom_vline geom_point geom_errorbar scale_x_continuous 
#' theme_bw labs theme element_text element_blank element_rect element_line facet_grid
#' @import patchwork
#' @rdname node_labels
#' @method plot pltree
#' @export
plot.pltree = function(x, 
                       log = TRUE, 
                       ref = NULL,
                       ...){
  
  
  if (length(x) == 1) {
    return(NextMethod(x, ...))
  }
  
  # Extract ids from terminal nodes
  node_id = partykit::nodeids(x, terminal = TRUE)
  
  # get number of observations in each inner node
  nobs = integer(0L)
  for (i in seq_along(node_id)) {
    nobs = c(nobs, as.integer(x[[ node_id[i] ]]$node$info$nobs))
  }
  
  # get models from each node
  nodes = list()
  for (i in seq_along(node_id)) {
    nodes[[i]] = x[[ node_id[i] ]]$node$info$object
  }
  
  # make panels
  p = try(build_tree_nodes(nodes, 
                       log = log,
                       ref = ref,
                       node.ids = node_id,
                       n.obs = nobs, 
                       ...), silent = TRUE)
  
  if (isTRUE("try-error" %in% class(p))) {
    warning("Error in generating tree from gosset, using plot.party instead \n")
    return(NextMethod(x))
  }
  
  # get the tree structure
  tree = build_tree_branches(x, ...)
  
  # put branches and nodes together 
  p = (tree / p)
  
  return(p)
  
}

#' @rdname node_labels
#' @method plot PlackettLuce
#' @export
plot.PlackettLuce = function(x,  
                             ...){
  
  build_tree_nodes(list(x), ...) +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   strip.text.x = ggplot2::element_blank())
    
    
}

#' Build tree
#' This function builds the party tree
#' 
#' Draws the branches of a party tree with ggplot2 only. Terminal nodes 
#' are spaced evenly between 0 and 1 so the branches align with the 
#' panels from build_tree_nodes(). Inner nodes show the splitting 
#' variable, the p-value of the split and the node id. Edges show the 
#' split rule.
#' @param x a party object
#' @param ... not used
#' @return a ggplot object
#' @noRd
build_tree_branches = function(x, ...){
  
  data = x$data
  
  # walk the tree once and collect node positions and edge labels
  nodes = data.frame(id = integer(0L), 
                     level = integer(0L), 
                     terminal = logical(0L),
                     x = numeric(0L),
                     splitvar = character(0L),
                     p.value = numeric(0L),
                     stringsAsFactors = FALSE)
  
  edges = data.frame(from = integer(0L), 
                     to = integer(0L), 
                     label = character(0L),
                     stringsAsFactors = FALSE)
  
  n_terminal = length(partykit::nodeids(x, terminal = TRUE))
  
  counter = 0L
  
  walk = function(node, level) {
    
    id = partykit::id_node(node)
    
    if (partykit::is.terminal(node)) {
      counter <<- counter + 1L
      nodes <<- rbind(nodes, 
                      data.frame(id = id,
                                 level = level,
                                 terminal = TRUE,
                                 x = (counter - 0.5) / n_terminal,
                                 splitvar = NA_character_,
                                 p.value = NA_real_,
                                 stringsAsFactors = FALSE))
      return(invisible(NULL))
    }
    
    kids = partykit::kids_node(node)
    
    split = partykit::character_split(partykit::split_node(node), 
                                      data = data)
    
    for (k in seq_along(kids)) {
      edges <<- rbind(edges,
                      data.frame(from = id,
                                 to = partykit::id_node(kids[[k]]),
                                 label = split$levels[k],
                                 stringsAsFactors = FALSE))
      walk(kids[[k]], level + 1L)
    }
    
    kid_ids = vapply(kids, partykit::id_node, integer(1L))
    
    pval = partykit::info_node(node)$p.value
    pval = if (length(pval) == 0L) NA_real_ else min(as.numeric(pval))
    
    nodes <<- rbind(nodes,
                    data.frame(id = id,
                               level = level,
                               terminal = FALSE,
                               x = mean(nodes$x[nodes$id %in% kid_ids]),
                               splitvar = split$name,
                               p.value = pval,
                               stringsAsFactors = FALSE))
    
    invisible(NULL)
    
  }
  
  walk(partykit::node_party(x), 0L)
  
  # inner nodes are spaced by level from 1 (root) downwards
  # terminal nodes sit at 0, the bottom of the panel
  depth = max(nodes$level[!nodes$terminal]) + 1L
  nodes$y = ifelse(nodes$terminal, 0, 1 - nodes$level / depth)
  
  edges$x = nodes$x[match(edges$from, nodes$id)]
  edges$y = nodes$y[match(edges$from, nodes$id)]
  edges$xend = nodes$x[match(edges$to, nodes$id)]
  edges$yend = nodes$y[match(edges$to, nodes$id)]
  edges$xmid = (edges$x + edges$xend) / 2
  edges$ymid = (edges$y + edges$yend) / 2
  
  inner = nodes[!nodes$terminal, ]
  inner$label = paste0(inner$splitvar, "\n",
                       "p = ", formatC(inner$p.value, format = "e", digits = 1),
                       "\n",
                       inner$id)
  
  y = 0L
  xend = 0L
  yend = 0L
  xmid = 0L
  ymid = 0L
  label = 0L
  
  ggplot2::ggplot() +
    ggplot2::geom_segment(data = edges,
                          ggplot2::aes(x = x, y = y, 
                                       xend = xend, yend = yend),
                          colour = "grey30") +
    ggplot2::geom_label(data = edges,
                        ggplot2::aes(x = xmid, y = ymid, label = label),
                        size = 3) +
    ggplot2::geom_label(data = inner,
                        ggplot2::aes(x = x, y = y, label = label),
                        size = 3.5,
                        lineheight = 0.9) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(0.1, 1.1), clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(legend.position = "none")
  
}

#' Build tree nodes
#' This function makes the panels 
#' @param x a list with PlackettLuce objects
#' @param node.ids a vector of integers with node ids
#' @param n.obs a vector of integers with N per node
#' @param multcomp TRUE adds multi-comparison groups
#' @param levels optional, a vector with the order of labels in axis Y
#' @inheritParams plot.pltree
#' @noRd
build_tree_nodes = function(x, 
                            log = TRUE, 
                            ref = NULL, 
                            ci.level = 0.95, 
                            node.ids = NULL,
                            n.obs = NULL,
                            multcomp = FALSE, 
                            levels = NULL,
                            ...){
  
  if (isFALSE(log)) ref = NULL
  
  if (is.null(node.ids)) {
    node.ids = 1:length(x)
  }
  
  estimate = 0L
  bmin = 0L
  bmax = 0L
  
  # get item names
  items = names(coef(x[[1]]))
  
  # get item parameters from model
  coeffs = try(lapply(x, function(y) {
    z = psychotools::itempar(y, log = log, ref = ref)
    # get estimates from item parameters using qvcalc
    z = qvcalc::qvcalc(z, ref = ref)$qvframe
  }), silent = TRUE)
  
  if (isTRUE("try-error" %in% class(coeffs))) {
    
    # is likely that the error id due to missing items in one the nodes
    # so we apply the function pseudo_ranking() to add these missing items
    # extract the original rankings, add pseudo_ranking and refit the model
    coeffs = lapply(x, function(y){
      r = y$rankings
      r = pseudo_rank(r)
      stats::update(y, rankings = r)
    })
    
    coeffs = try(lapply(coeffs, function(y) {
      z = psychotools::itempar(y, log = log, ref = ref)
      # get estimates from item parameters using qvcalc
      z = qvcalc::qvcalc(z)$qvframe
    }), silent = TRUE)
    
  }
  
  # if the error persists then return an error 
  if (isTRUE("try-error" %in% class(coeffs))) {
    stop("Unable to compute worth estimates. Check for errors/warnings in ",
         "your modelparty object. \n You can try log = FALSE \n")
  }
  
  # Add limits in error bars and item names
  coeffs = lapply(coeffs, function(X){
    X = within(X, {
      bmax = X$estimate + stats::qnorm(1-(1-ci.level)/2) * X$quasiSE
      bmin = X$estimate - stats::qnorm(1-(1-ci.level)/2) * X$quasiSE
      items = items
    })
    return(X)
  })
  
  # Add node information and number of observations
  # and if required add multicomp letters
  for (i in seq_along(node.ids)) {
    coeffs[[i]] = within(coeffs[[i]], {
      nobs = n.obs[i]
      node = node.ids[i]}
    )
    
    if(isTRUE(multcomp)) {
      mc = multcompPL(x[[i]])
      coeffs[[i]] = merge(coeffs[[i]], mc[,c("items", "group")], by = "items")
    }else{
      coeffs[[i]]$group = ""
    }
  }
  
  coeffs = do.call("rbind", coeffs)
  
  if (isFALSE(log)) {
    coeffs$bmin = ifelse(coeffs$bmin < 0, 0, coeffs$bmin)
    coeffs$bmax = ifelse(coeffs$bmax > 1, 1, coeffs$bmax)
  }
  
  coeffs$id = paste0(coeffs$node, "_", coeffs$items)
  
  groups = ""
  
  node_lev = unique(paste0("Node ", coeffs$node, " (n=", coeffs$nobs, ")"))
  
  coeffs$id = coeffs$node
  
  coeffs$node = factor(paste0("Node ", coeffs$node, " (n=", coeffs$nobs, ")"),
                        levels = node_lev)
  
  
  if (is.null(levels)) {
    
    levels = rev(sort(items))
    
  }
  
  coeffs$items = factor(coeffs$items, levels = levels)
  
  # Get max and min values for the x axis in the plot
  xmax = round(max(coeffs$bmax, na.rm = TRUE) + 0.01, digits = 4)
  
  if (isFALSE(log)) {
    xmin = 0
    xinter = 1/length(items)
    xbreaks = round(c(mean(c(0, xmax)), xmax), 2)
    xbreaks = c(0, xbreaks)
  }
  
  if (isTRUE(log)) {
    xinter = 0
    xmin = min(coeffs$bmin, na.rm = TRUE)
    xbreaks = round(c(mean(c(xmin, xmax)), xmax), 2)
    xbreaks = c(xmin, xbreaks)
  }
  
  xlabs = as.character(round(xbreaks, 2))
  xmin = xmin + (xmin * 0.15)
  xmax = xmax + (xmax * 0.15)
  
  # Check font size for axis X and Y, and plot title
  ggplot2::ggplot(coeffs, 
                  ggplot2::aes(x = estimate, 
                               y = items,
                               label = group)) +
    ggplot2::geom_vline(xintercept = xinter, 
                        colour = "#E5E7E9", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = group),
                       hjust = 0.5, vjust = -1) +
    ggplot2::geom_point(pch = 21, size = 2, 
                        fill = "black",colour = "black") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = bmin,
                                        xmax = bmax),
                           orientation = "y",
                           colour = "black", width = 0.1) +
    ggplot2::scale_x_continuous(limits = c(xmin, xmax),
                                breaks = xbreaks,
                                labels = xlabs) +
    ggplot2::facet_grid(. ~ node) +
    ggplot2::theme_bw() +
    ggplot2::labs(x = "", y = "") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 13, angle = 0,
                                                       hjust = 0.5, vjust = 0.5, 
                                                       face = "plain",
                                                       colour = "black"),
                   axis.text.y = ggplot2::element_text(size = 13, angle = 0,
                                                       hjust = 1, vjust = 0.5, 
                                                       face = "plain",
                                                       colour = "black"),
                   text = ggplot2::element_text(size = 14),
                   strip.background = ggplot2::element_blank(),
                   plot.background = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.border = ggplot2::element_rect(colour = "black", linewidth = 1),
                   axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.5),
                   axis.ticks.length = ggplot2::unit(0.3, "cm"))
  
  
}



#' @importFrom stats model.frame reorder
#' @importFrom partykit nodeids data_party node_party breaks_split
#'  kids_node id_node split_node varid_split index_split right_split
#' @rdname node_labels
#' @export
node_labels = function(x) {
  
  rules = .list.rules.party(x)
  rules = paste(rules, collapse = "  ")
  
  var = names(model.frame(x))
  
  labels = sapply(var, function(x) {
    grepl(x, rules)
  })
  
  names(labels[labels == TRUE])
  
}

#' Get node rules 
#' @rdname node_labels
#' @importFrom partykit nodeids
#' @export
node_rules = function(x){
  
  node_ids = partykit::nodeids(x, terminal = TRUE)
  
  result = data.frame()
  
  for (i in seq_along(node_ids)) {
    r = data.frame(node = node_ids[i],
                   rules = .list.rules.party(x, node_ids[i]))
    
    result = rbind(result, r)
    
  }
  
  rule = result$rules
  rule = gsub("%in%","@", rule)
  rule = gsub("[(]|[)]| c","", rule)
  rule = gsub("  "," ", rule)
  rule = gsub('"NA",',"", rule)
  rule = gsub(', "NA"',"", rule)
  rule = gsub(",", "COMMA", rule)
  rule = gsub("[.]", "DOT", rule)
  rule = gsub("@", "EQUAL", rule)
  rule = gsub("&", " AND ", rule)
  rule = gsub("<=", " LOWEQUAL ", rule)
  rule = gsub("=>", " HIGHEQUAL ", rule)
  rule = gsub("<", " LOW ", rule)
  rule = gsub(">", " HIGH ", rule)
  
  # remove all other special characters
  rule = gsub("[[:punct:]]", "", rule)
  
  # reposition the key special characters
  rule = gsub("  ", " ", rule)
  rule = gsub("LOWEQUAL", "<=", rule)
  rule = gsub("HIGHEQUAL", "=>", rule)
  rule = gsub("LOW", "<", rule)
  rule = gsub("HIGH", ">", rule)
  rule = gsub("EQUAL", "= ", rule)
  rule = gsub("AND", "&", rule)
  rule = gsub("COMMA", ",", rule)
  rule = gsub("DOT", ".", rule)
  rule = gsub(", NA", "", rule)
  rule = gsub("NA,", "", rule)
  
  result$rules = rule
  
  return(result)
  
}

#' Get the top items out of a decision tree
#' @param top an integer for the number of items to return
#' @rdname node_labels
#' @export 
top_items = function(x, top = 5) {
  
  if (length(x) > 1) {
    
    coef_x = coef(x, log = FALSE)
    
    bestitems = apply(coef_x, 1 , function(y) {
      names(rev(sort(y)))[1:top]
    })
    
    bestitems = as.data.frame(bestitems)
    
    names(bestitems) = paste0("Node", 
                              nodeids(x, terminal = TRUE))
    
    return(bestitems)
    
  }
  
  if (length(x) == 1){
    
    coef_x = coef(x, log = FALSE)
    
    bestitems = names(rev(sort(coef_x)))[1:top]
    
    return(bestitems)
    
  }
  
}

#' Imported from partykit
#' @param i node ids
#' @noRd
.list.rules.party = function (x, i = NULL, ...) 
{
  if (is.null(i)) 
    i = partykit::nodeids(x, terminal = TRUE)
  if (length(i) > 1) {
    ret = sapply(i, .list.rules.party, x = x)
    names(ret) = if (is.character(i)) 
      i
    else names(x)[i]
    return(ret)
  }
  if (is.character(i) && !is.null(names(x))) 
    i = which(names(x) %in% i)
  stopifnot(length(i) == 1 & is.numeric(i))
  stopifnot(i <= length(x) & i >= 1)
  i = as.integer(i)
  dat = partykit::data_party(x, i)
  if (!is.null(x$fitted)) {
    findx = which("(fitted)" == names(dat))[1]
    fit = dat[, findx:ncol(dat), drop = FALSE]
    dat = dat[, -(findx:ncol(dat)), drop = FALSE]
    if (ncol(dat) == 0) 
      dat = x$data
  }
  else {
    fit = NULL
    dat = x$data
  }
  rule = c()
  recFun = function(node) {
    if (partykit::id_node(node) == i) 
      return(NULL)
    kid = sapply(partykit::kids_node(node), partykit::id_node)
    whichkid = max(which(kid <= i))
    split = partykit::split_node(node)
    ivar = partykit::varid_split(split)
    svar = names(dat)[ivar]
    index = partykit::index_split(split)
    if (is.factor(dat[, svar])) {
      if (is.null(index)) 
        index = ((1:nlevels(dat[, svar])) > partykit::breaks_split(split)) + 
          1
      slevels = levels(dat[, svar])[index == whichkid]
      srule = paste(svar, " %in% c(\"", paste(slevels, 
                                              collapse = "\", \"", sep = ""), "\")", sep = "")
    }
    else {
      if (is.null(index)) 
        index = 1:length(kid)
      breaks = cbind(c(-Inf, partykit::breaks_split(split)), 
                     c(partykit::breaks_split(split), Inf))
      sbreak = breaks[index == whichkid, ]
      right = partykit::right_split(split)
      srule = c()
      if (is.finite(sbreak[1])) 
        srule = c(srule, paste(svar, ifelse(right, ">", 
                                            ">="), sbreak[1]))
      if (is.finite(sbreak[2])) 
        srule = c(srule, paste(svar, ifelse(right, "<=", 
                                            "<"), sbreak[2]))
      srule = paste(srule, collapse = " & ")
    }
    rule <<- c(rule, srule)
    return(recFun(node[[whichkid]]))
  }
  node = recFun(partykit::node_party(x))
  paste(rule, collapse = " & ")
}


# Multiple comparisons of Plackett-Luce estimates with quasi-variances and
# group letters. Original code by Sam Dumble (Stats4SD), written in 2019
# for the first automated ClimMob reports.
#' @rdname multcompPL
#' @noRd
multcompPL = function(mod,
                      items = NULL,
                      threshold = 0.05,
                      adjust = "none",
                      ...){

  #get estimates with quasi-SEs
  qv1 = qvcalc::qvcalc(mod, ...)$qvframe

  #reduce frame to only selected items if not all comparisons are desired
  if (!is.null(items)) {
    qv1 = subset(qv1, rownames(qv1) %in% items)
    # give error if less than 2 items can be identified
    if (nrow(qv1) < 3) {
      stop("Less than 2 items selected")
    }
  }

  #set up matrices for all differences and pooled errors
  diffs = mat.or.vec(nrow(qv1),nrow(qv1))
  ses = mat.or.vec(nrow(qv1),nrow(qv1))

  for(i in 1:nrow(qv1)){
    for(j in 1:nrow(qv1)){
      #get differences and pooled ses
      diffs[i,j] = qv1$estimate[i] - qv1$estimate[j]
      ses[i,j] = sqrt(qv1$quasiVar[i] + qv1$quasiVar[j])
    }
  }

  #calculate z scores
  z = diffs/ses
  #TO DO: What DF to use to use here? Is it just the resid DF?
  p = 2 * (1 - stats::pt(abs(z), mod$df.residual))

  #adjust p-value if you want to adjust. make sure to only take each p once for adjustment
  p[upper.tri(p)] = stats::p.adjust(p[upper.tri(p)], method = adjust)

  #make sure lower triangular is mirror of upper
  p[lower.tri(p)] = t(p)[lower.tri(p)]

  #set rownames
  rownames(p) = colnames(p) = rownames(qv1)

  #re-order qv output to ensure letters are produced in a sensible order
  qv1$items = stats::reorder(factor(rownames(qv1)), qv1$estimate, mean)
  qv1 = qv1[order(qv1$estimate, decreasing = TRUE), ]

  #get mean seperation letter groupings
  args = list(formula = estimate ~ items,
               x = p,
               data = qv1,
               compare = "<",
               threshold =  threshold,
               Letters = letters,
               reversed = FALSE)

  let = do.call("multcompLetters2", args)

  qv1$group = let$Letters

  qv1 = qv1[, union("items", names(qv1))]

  row.names(qv1) = seq_along(qv1$group)

  class(qv1) = union("multcompPL", class(qv1))

  return(qv1)

}

