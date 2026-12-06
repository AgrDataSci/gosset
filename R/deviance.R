# Analysis of deviance against the null model. Original code by Sam Dumble
# (Stats4SD), written in 2019 for the first automated ClimMob reports.
#' @method anova PlackettLuce
#' @importFrom stats anova pchisq
#' @rdname likelihood_ratio
#' @export
anova.PlackettLuce = function(object, ...) {
  
  model = object
  
  LLs = c(model$null.loglik, model$loglik)
  dfs = c(model$df.null, model$df.residual)
  df_diff = (-1) * diff(dfs)
  df_LL = (-1) * diff(LLs)
  p = stats::pchisq(-2 * df_LL, df_diff, lower.tail = FALSE)
  stars = .stars_pval(p)[1]
  stat = -2 * df_LL
  
  x = data.frame(model = c("NULL", "Model"),
                 logLik = LLs,
                 DF = dfs,
                 Statistic = c(NA, stat),
                 PrChisq = c(NA, p),
                 star = c("", stars),
                 check.names = FALSE,
                 stringsAsFactors = FALSE)
  
  names(x) = c("", "logLik", "DF", "Statistic", "Pr(>Chisq)", " ")
  
  class(x) = union("gosset_df", class(x))
  
  return(x)
}


#' @method AIC bttree
#' @importFrom stats AIC coef formula logLik model.response model.weights
#' @importFrom partykit nodeids predict.modelparty
#' @importFrom psychotools btmodel estfun.btmodel itempar
#' @rdname crossvalidation
#' @export
AIC.bttree = function(object, newdata = NULL, ...) {
  
  if (is.null(newdata)) {
    return(NextMethod(object, ...))
  }
  
  # create model.frame from newdata
  response = as.character(stats::formula(object)[[2]])
  
  if (!response %in% colnames(newdata)) {
    stop("'newdata' must include response")
  }
  
  f = stats::formula(object)
  
  environment(f) = parent.frame()
  
  newdata = stats::model.frame(f, data = newdata, ...)
  
  # predict node for each grouped ranking
  node = partykit::predict.modelparty(object,
                                      newdata = newdata,
                                      type = "node")
  
  # set up to refit models based on newdata
  cf = psychotools::itempar(object)
  
  if (is.null(dim(cf))) { 
    cf = t(as.matrix(cf))
  }
  
  nodes = partykit::nodeids(object, terminal = TRUE)
  
  dots = object$info$dots
  
  G = stats::model.response(newdata)
  
  w = stats::model.weights(newdata)
  
  if (is.null(w)) {
    w = rep.int(1, length(G))
  }
  
  LL = df = numeric(length(nodes))
  
  for (i in seq_along(nodes)) {
    # fit model with coef fixed to get logLik
    # suppress warning due to fixing maxit
    id = node == nodes[i]
    if (sum(id)) {
      fit = suppressWarnings(
        do.call(".btfit",
                c(list(y = G[id,],
                       start = cf[i,],
                       weights = w[id]),
                  dots)))
      LL[i] = -fit$objfun
    }
  }
  # compute AIC based on total log likelihood of data
  # and df of original model fit
  -2 * sum(LL) + 2 * attr(stats::logLik(object), "df")
}

# formula logLik model.frame model.response model.weights 
# deviance from a Bradley-Terry model
# code adapted from PlackettLuce repository
# Turner et al (2020)
# https://github.com/hturner/PlackettLuce/blob/master/R/pltree.R
#' @method deviance bttree
#' @rdname crossvalidation
#' @export
deviance.bttree = function(object, newdata = NULL, ...) {
  
  if (is.null(newdata)) {
    return(NextMethod(object, ...))
  }
  
  # create model.frame from newdata
  
  response = as.character(formula(object)[[2]])
  
  if (!response %in% colnames(newdata)) {
    stop("`newdata` must include response")
  }
  
  f = stats::formula(object)
  
  environment(f) = parent.frame()
  
  newdata = stats::model.frame(f, data = newdata, ...)
  
  # predict node for each grouped ranking
  node = partykit::predict.modelparty(object,
                                      newdata = newdata,
                                      type = "node")
  
  # set up to refit models based on newdata
  cf = psychotools::itempar(object)
  
  if (is.null(dim(cf))) { 
    cf = t(as.matrix(cf))
  }
  
  nodes = partykit::nodeids(object, terminal = TRUE)
  
  dots = object$info$dots
  
  G = stats::model.response(newdata)
  
  w = stats::model.weights(newdata)
  
  if (is.null(w)) {
    w = rep.int(1, length(G))
  }
  
  LL = df = numeric(length(nodes))
  
  for (i in seq_along(nodes)){
    # fit model with coef fixed to get logLik
    # suppress warning due to fixing maxit
    id = node == nodes[i]
    if (sum(id)) {
      fit = suppressWarnings(
        do.call(".btfit",
                c(list(y = G[id,],
                       start = cf[i,],
                       weights = w[id]),
                  dots)))
      LL[i] = -fit$objfun
    }
  }
  # compute deviance based on total log likelihood of data
  -2 * sum(LL)
}

# Compute deviance on a validation sample
#
# Glue code for calling btmodel()
# code from psychotree repository
# https://github.com/cran/psychotree/blob/master/R/bttree.R
# Strobl et al (2011)
.btfit = function(y, x = NULL, start = NULL, weights = NULL, offset = NULL,
                  cluster = NULL, ..., estfun = FALSE, object = FALSE)
{
  
  if (!(is.null(x) || NCOL(x) == 0L)) {
    warning("x not used")
  }
  
  if(!is.null(offset)) {
    warning("offset not used")
  }
  
  rval = psychotools::btmodel(y, weights = weights, ..., vcov = object)
  
  rval = list(
    coefficients = rval$coefficients,
    objfun = -rval$loglik,
    estfun = if (estfun) psychotools::estfun.btmodel(rval) else NULL,
    object = if (object) rval else NULL
  )
  
  return(rval)
}

# deviance from a PlackettLuce model
# compute AIC in a validation sample and remove the degrees of freedom
# https://github.com/hturner/PlackettLuce/issues/32
#' @method deviance pltree
#' @rdname crossvalidation
#' @export
deviance.pltree = function(object, newdata = NULL, ...) {
  
  if (is.null(newdata)) {
    return(NextMethod(object, ...))
  }
  
  # get AIC from model object 
  aic = stats::AIC(object, newdata = newdata, ...)
  
  # get degrees of freedom
  df = attr(stats::logLik(object), "df")
  
  #get the deviance
  pltree_deviance = aic - (2 * df)
  
  return(pltree_deviance)
  
}

# compute AIC with a validation sample
# code from https://freakonometrics.hypotheses.org/20158
#' @method AIC gnm
#' @rdname crossvalidation
#' @export
AIC.gnm = function(object, newdata = NULL, ...) {
  
  if (is.null(newdata)) {
    return(NextMethod(object, ...))
  }
  
  ll = .loglik_newdata(object = object, newdata = newdata)
  
  # penalise by the parameters estimated on the training data
  -2 * as.numeric(ll) + 2 * attr(ll, "df")
  
}

# code from https://freakonometrics.hypotheses.org/20158
#' @method deviance gnm
#' @rdname crossvalidation
#' @export
deviance.gnm = function(object, newdata = NULL, ...) {
  
  if (is.null(newdata)) {
    return(NextMethod(object, ...))
  }
  
  ll = .loglik_newdata(object = object, newdata = newdata)
  
  # AIC without the penalty, as for the other models in crossvalidation()
  -2 * as.numeric(ll)
  
}

# Log-likelihood of new data under a fitted gnm model
# 
# The model is not refitted. The fitted coefficients predict the mean of 
# each new observation and the family of the model gives the 
# log-likelihood, with the same convention as logLik.gnm(). For families 
# with a dispersion parameter (gaussian, Gamma, inverse gaussian) the 
# dispersion of the training fit is kept, as logLik.gnm() estimates it, so 
# the result is a held-out predictive log-likelihood.
# The attribute "df" holds the degrees of freedom of the fitted model.
# @noRd
.loglik_newdata = function(object, newdata) {
  
  fam = stats::family(object)
  
  # response of the new data, dropping incomplete rows as the model does
  mf = stats::model.frame(stats::formula(object), data = newdata)
  y = stats::model.response(mf)
  newdata = newdata[row.names(mf), , drop = FALSE]
  
  mu = as.vector(stats::predict(object, newdata = newdata, type = "response"))
  
  n = rep(1, length(mu))
  wt = rep(1, length(mu))
  
  # binomial responses given as a two-column matrix of successes and failures
  if (is.matrix(y)) {
    n = rowSums(y)
    y = ifelse(n > 0, y[, 1] / n, 0)
    wt = n
  }
  
  if (is.factor(y)) {
    y = as.numeric(y != levels(y)[1L])
  }
  
  y = as.vector(y)
  
  dev = sum(fam$dev.resids(y, mu, wt))
  
  # degrees of freedom of the fitted model, which include the dispersion 
  # parameter for families that estimate it
  df = attr(stats::logLik(object), "df")
  
  # dispersion of the training fit, as the family's aic() estimates it in 
  # logLik.gnm()
  pw = object$prior.weights
  
  if (fam$family == "gaussian") {
    
    disp = object$deviance / sum(pw > 0)
    
    ll = sum(stats::dnorm(y, mu, sqrt(disp / wt), log = TRUE))
    
  } else if (fam$family == "Gamma") {
    
    disp = object$deviance / sum(pw)
    
    ll = sum(stats::dgamma(y, 1 / disp, scale = mu * disp, log = TRUE) * wt)
    
  } else if (fam$family == "inverse.gaussian") {
    
    disp = object$deviance / sum(pw)
    
    ll = -0.5 * (sum(wt) * log(disp * 2 * pi) + dev / disp + 
                   3 * sum(log(y) * wt))
    
  } else {
    
    aic = fam$aic(y, n, mu, wt, dev)
    
    # logLik.gnm() is (df - rank) - aic / 2, where df - rank is 1 for 
    # families with a dispersion parameter and 0 otherwise
    ll = (df - object$rank) - aic / 2
    
  }
  
  attr(ll, "df") = df
  
  ll
  
}
