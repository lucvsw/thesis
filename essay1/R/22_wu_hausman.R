# =============================================================================
# 22_wu_hausman.R — Wu-Hausman tests with the variance matrix of each model
#
# Control-function version of the Wu-Hausman test: the first-stage residual(s)
# are added to the second-stage regression (same outcome, endogenous and
# exogenous regressors, and fixed effects), and their coefficients are tested
# jointly with the same variance matrix as the standard errors of the IV model
# (clustered by RA in the tables). The null is that subway exposure is
# exogenous. The conventional test of fixest ("wh"), which assumes independent
# and homoskedastic errors, is kept for comparison.
# =============================================================================

wu_hausman_robust <- function(x) {
  # estimation data, as stored in the environment where the model was estimated (geometry dropped)
  dat <- eval(x$call$data, x$call_env)
  if (inherits(dat, "sf")) dat <- sf::st_drop_geometry(dat)
  dat <- as.data.frame(dat)[obs(x), , drop = FALSE]
  y <- model.matrix(x, data = dat, type = "lhs")
  endo <- model.matrix(x, data = dat, type = "iv.endo")
  exo <- model.matrix(x, data = dat, type = "iv.exo")
  fe <- model.matrix(x, data = dat, type = "fixef")
  stopifnot(NROW(y) == nobs(x))
  fs <- x$iv_first_stage
  v <- sapply(fs, resid)
  if (is.null(dim(v))) v <- matrix(v, ncol = 1)
  X <- cbind(endo, if (!is.null(exo)) exo, v)
  colnames(X) <- c(paste0("endo", seq_len(ncol(endo))),
                   if (!is.null(exo)) paste0("exo", seq_len(ncol(exo))),
                   paste0("v", seq_len(ncol(v))))
  d <- data.frame(y = as.numeric(y), X, fe)
  fml <- as.formula(paste("y ~", paste(colnames(X), collapse = " + "), "|", paste(names(fe), collapse = " + ")))
  vc <- attr(x$cov.scaled, "type")
  if (!grepl("^Clustered \\(ra_id\\)", vc)) stop("variance matrix not handled: ", vc)
  cf <- feols(fml, data = d, cluster = ~ ra_id)
  w <- wald(cf, keep = "^v[0-9]+$", print = FALSE)
  # same reference distribution as the t-tests of the tables: G - 1 degrees of freedom (G = number of RAs)
  G <- length(unique(d$ra_id))
  list(stat = w$stat, p = pf(w$stat, w$df1, G - 1, lower.tail = FALSE), vcov = vc)
}

wu_hausman_table <- function(...) {
  results <- list(...)
  rows <- list()
  walk <- function(x, path) {
    if (inherits(x, "fixest")) {
      if (isTRUE(x$iv)) {
        rob <- wu_hausman_robust(x)
        rows[[length(rows) + 1]] <<- data.frame(
          model = path, vcov = rob$vcov,
          p_conventional = signif(fitstat(x, ~ wh)$wh$p, 3),
          p_same_vcov = signif(rob$p, 3)
        )
      }
    } else if (is.list(x)) {
      for (n in names(x)) walk(x[[n]], if (path == "") n else paste0(path, "$", n))
    }
  }
  for (n in names(results)) walk(results[[n]], n)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
