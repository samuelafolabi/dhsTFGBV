#' Compare TFGBV prevalence across surveys on their shared domains
#'
#' Harmonizes several DHS surveys and reports survey-weighted prevalence of each
#' TFGBV domain they measure in common. This is the cross-country workflow: the
#' comparison panel is the intersection of the surveys' domains
#' (\code{\link{shared_tfgbv_domains}}), so only like-for-like constructs are
#' compared. Any number of surveys (and hence DHS countries) can be passed.
#'
#' @param datasets A named list of inputs, one per survey. Each element is
#'   either a path to a women's recode (\code{.dta}) or a data frame already in
#'   memory. The names label the surveys in the output (for example
#'   \code{"Kenya 2025"}).
#' @param presets A character vector of preset names (recycled if length 1), or
#'   a list of preset/var_map objects, parallel to \code{datasets}.
#' @param domains Optional explicit set of domains to compare; defaults to the
#'   shared domains across all surveys.
#' @param weighted Logical; weight prevalence by the DHS sampling weight
#'   (default \code{TRUE}).
#'
#' @return A data frame with one row per domain and one column per survey giving
#'   the (weighted) prevalence, plus a \code{domain} column. The shared-domain
#'   set used is attached as attribute \code{"shared_domains"}, and the
#'   per-survey domains dropped from the comparison as \code{"dropped"}.
#'
#' @examples
#' \dontrun{
#' tab <- compare_tfgbv(
#'   datasets = list("Kenya 2025" = "KEIR91FL.DTA",
#'                   "Nigeria 2024" = "NGIR8BFL.DTA"),
#'   presets  = c("KE_2025", "NG_2024")
#' )
#' tab
#' }
#' @seealso \code{\link{shared_tfgbv_domains}}, \code{\link{harmonize_tfgbv}}
#' @export
compare_tfgbv <- function(datasets, presets, domains = NULL, weighted = TRUE) {
  if (is.null(names(datasets))) {
    names(datasets) <- paste0("survey", seq_along(datasets))
  }
  n <- length(datasets)
  if (is.character(presets) && length(presets) == 1) {
    presets <- rep(presets, n)
  }
  if (length(presets) != n) {
    stop("`presets` must have one entry per dataset (or length 1).",
         call. = FALSE)
  }

  # Harmonize each survey to its full domain set first.
  harm <- vector("list", n)
  for (i in seq_len(n)) {
    pi <- presets[[i]]
    if (is.character(pi)) {
      d <- load_dhs_tfgbv(datasets[[i]], country_preset = pi)
      harm[[i]] <- harmonize_tfgbv(d, country_preset = pi)
    } else {
      d <- load_dhs_tfgbv(datasets[[i]], country_preset = "custom", var_map = pi)
      harm[[i]] <- harmonize_tfgbv(d, country_preset = "custom", var_map = pi)
    }
  }

  # Shared comparison panel.
  if (is.null(domains)) {
    domains <- Reduce(intersect, lapply(harm, function(x) attr(x, "tfgbv_domains")))
    domains <- intersect(names(tfgbv_domains_canonical), domains)
  }
  if (!length(domains)) {
    stop("These surveys share no TFGBV domains to compare.", call. = FALSE)
  }

  # Prevalence of each shared domain, per survey.
  out <- data.frame(domain = domains, stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    h <- harm[[i]]
    w <- if (weighted && ".weight" %in% names(h)) h$.weight else rep(1, nrow(h))
    out[[names(datasets)[i]]] <- vapply(domains, function(d) {
      x <- h[[d]]; ok <- !is.na(x)
      if (!any(ok)) return(NA_real_)
      round(sum(x[ok] * w[ok]) / sum(w[ok]), 4)
    }, numeric(1))
  }

  dropped <- lapply(harm, function(x) setdiff(attr(x, "tfgbv_domains"), domains))
  names(dropped) <- names(datasets)
  attr(out, "shared_domains") <- domains
  attr(out, "dropped") <- dropped
  class(out) <- c("tfgbv_comparison", "data.frame")
  out
}

#' @export
print.tfgbv_comparison <- function(x, ...) {
  cat("<tfgbv_comparison> shared domains:",
      paste(attr(x, "shared_domains"), collapse = ", "), "\n\n")
  print.data.frame(x, row.names = FALSE)
  dropped <- attr(x, "dropped")
  if (!is.null(dropped)) {
    cat("\nDomains measured but NOT shared (excluded from comparison):\n")
    for (nm in names(dropped)) {
      d <- dropped[[nm]]
      cat("  ", nm, ": ", if (length(d)) paste(d, collapse = ", ") else "(none)",
          "\n", sep = "")
    }
  }
  invisible(x)
}
