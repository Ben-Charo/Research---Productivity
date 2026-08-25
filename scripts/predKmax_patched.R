# Patched version of rfishprod::predKmax (rfishprod 0.0.4)
#
# Bug: predKmax() calls set.seed(i) before each bootstrap iteration, but the
# modern xgboost::xgboost(x=, y=, ...) interface uses its own internal `seed`
# argument (default seed = 0L) to drive stochastic operations like
# `subsample`. R's global set.seed() has no effect on that internal RNG, so
# every "bootstrap" iteration trains on the same subsample and produces an
# identical model -- Kmax_lowq and Kmax_uppq collapse to the point estimate.
#
# Fix: pass seed = i explicitly into xgboost::xgboost() so each bootstrap
# iteration actually draws a different subsample.
#
# Everything else is unchanged from rfishprod::predKmax (verified against
# rfishprod 0.0.4's source via print(predKmax)).

predKmax_patched <- function(traits, dataset, fmod, params = NULL, niter,
                              nrounds = 150, verbosity = 0,
                              print_every_n = 1000,
                              return = c("pred", "relimp", "models"),
                              lowq = 0.25, uppq = 0.75) {

  if (missing(dataset)) {
    dataset <- db
  }

  if (identical(dataset, db) & is.null(params)) {
    params <- rfishprod:::xgboostparams
  } else {
    params <- list()
    warning("Consider optimising xgboost parameters with xgb.train")
  }

  modmatnd <- stats::model.matrix(fmod, data = traits)[, -1]
  modmat <- stats::model.matrix(fmod, dataset)[, -1]

  xgbmod <- list()
  rel_imp <- list()
  pred.grid <- as.data.frame(matrix(
    ncol = niter, nrow = nrow(traits),
    dimnames = list(NULL, paste0("Boot", 1:niter))
  ))

  for (i in seq_len(niter)) {
    set.seed(i)
    xgbmod[[i]] <- xgboost::xgboost(
      x = modmat,
      y = dataset[, "Kmax"],
      objective = params[["objective"]],
      max_depth = params[["max_depth"]],
      learning_rate = params[["eta"]],
      min_split_loss = params[["gamma"]],
      booster = params[["booster"]],
      subsample = params[["subsample"]],
      nrounds = nrounds,
      verbosity = verbosity,
      print_every_n = print_every_n,
      seed = i #<< the fix: drive xgboost's internal RNG (subsample draw) explicitly
    )
    rel_imp[[i]] <- xgboost::xgb.importance(colnames(modmat), model = xgbmod[[i]])
    pred.grid[, i] <- stats::predict(xgbmod[[i]], newdata = modmatnd)
    cat(paste("Bootstrapping the model, round", i), "\n")
  }

  df <- cbind(
    traits,
    Kmax = apply(pred.grid, 1, stats::median),
    Kmax_lowq = apply(pred.grid, 1, stats::quantile, probs = lowq),
    Kmax_uppq = apply(pred.grid, 1, stats::quantile, probs = uppq)
  )

  ret <- list(pred = df, relimp = rel_imp, models = xgbmod)[return]
  return(ret)
}
