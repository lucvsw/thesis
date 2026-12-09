# =============================================================================
# 21_first_stage_f.R — first-stage F-statistics for every IV model
#
# The tables report the F-statistic computed with the same variance matrix as
# the standard errors of each model (clustered by RA in most tables; tract-level
# clustering and Conley in the two inference checks). With one instrument, this
# is the Wald test of the excluded instrument in the first stage (fixest
# "ivwald"); it is the version that accounts for the correlation of residuals
# within RAs. The conventional F ("ivf"), which assumes independent and
# homoskedastic errors, is kept for comparison.
# =============================================================================

first_stage_f_table <- function(..., smpl = NULL) {
  results <- list(...)
  rows <- list()
  walk <- function(x, path) {
    if (inherits(x, "fixest")) {
      if (isTRUE(x$iv)) {
        f <- fitstat(x, ~ ivf + ivwald)
        conv <- f[grep("^ivf", names(f))]
        rob <- f[grep("^ivwald", names(f))]
        for (k in seq_along(conv)) {
          rows[[length(rows) + 1]] <<- data.frame(
            model = path,
            endogenous = sub("^ivf[0-9]+::", "", names(conv)[k]),
            vcov = attr(x$cov.scaled, "type"),
            f_conventional = round(conv[[k]]$stat, 1),
            f_same_vcov = round(rob[[k]]$stat, 1)
          )
        }
      }
    } else if (is.list(x)) {
      for (n in names(x)) walk(x[[n]], if (path == "") n else paste0(path, "$", n))
    }
  }
  for (n in names(results)) walk(results[[n]], n)
  # Bivariate first stage (exposure on the instrument only, all 1,887 tracts of the 10 km sample),
  # cited in the text of Section 4
  if (!is.null(smpl)) {
    dat <- smpl %>% filter(dummy_subway_10km == 1)
    fs <- feols(dummy_1000m ~ dummyp_1000m, data = dat, se = "cluster", cluster = ~ra_id)
    rows[[length(rows) + 1]] <- data.frame(
      model = "bivariate", endogenous = "dummy_1000m", vcov = attr(fs$cov.scaled, "type"),
      f_conventional = round(fitstat(summary(fs, vcov = "iid"), ~ wald)$wald$stat, 1),
      f_same_vcov = round(fitstat(fs, ~ wald)$wald$stat, 1)
    )
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
