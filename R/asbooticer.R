#' Use Bootstrap Replicates From Any Model
#'
#' Wraps incremental cost and effect replicates computed outside 'CEACT' so
#' that [computenmbceac()], [plotceac()] and [plotceplane()] can be used on
#' them. Typical replicates come from a bootstrap that refits adjusted models,
#' for example a survival model for life-years and a regression model for costs.
#'
#' @param dc,de Numeric vectors of equal length: replicates of the incremental
#'   cost and of the incremental effect. Element `i` of both must come from the
#'   same bootstrap sample, which keeps their correlation.
#' @param observed Numeric vector of length two: the incremental cost and the
#'   incremental effect estimated on the original data.
#' @param conf Confidence level of the percentile intervals.
#'
#' @return An object of class `boot_icer`, as returned by [booticer()], with
#'   percentile intervals. The `boot`, `formula` and `ref` elements are `NULL`.
#'
#' @examples
#' set.seed(1)
#' de <- rnorm(500, 0.10, 0.03)
#' dc <- 1000 + 2000 * de + rnorm(500, 0, 200)
#' res <- asbooticer(dc, de, observed = c(1200, 0.10))
#' summary(res)
#' head(computenmbceac(res, wtp_range = seq(0, 50000, 10000)))
#'
#' @seealso [booticer()]
#' @export
asbooticer <- function(dc, de, observed, conf = 0.95) {
  if (length(dc) != length(de) || anyNA(dc) || anyNA(de)) {
    stop("`dc` and `de` must have the same length and no missing values.",
         call. = FALSE)
  }
  if (!is.numeric(observed) || length(observed) != 2L || anyNA(observed)) {
    stop("`observed` must hold the incremental cost and the incremental effect.",
         call. = FALSE)
  }
  probs <- c((1 - conf) / 2, 1 - (1 - conf) / 2)
  pci <- function(x) stats::quantile(x, probs, names = FALSE)
  dist <- cbind(DeltaCost = dc, DeltaEffect = de, ICER = dc / de)
  obs <- c(DeltaCost = observed[[1]], DeltaEffect = observed[[2]],
           ICER = observed[[1]] / observed[[2]])
  quadrants <- ce_quadrants(dc, de)
  icer <- icer_interval(dc, de, quadrants, conf)
  structure(
    list(
      summary = .as_bt(boot_summary_table(obs, dist, pci(dc), pci(de), icer$ci)),
      boot_dist = dist, observed = obs, quadrants = quadrants, note = icer$note,
      boot = NULL, formula = NULL, ref = NULL, call = match.call()
    ),
    class = "boot_icer"
  )
}
