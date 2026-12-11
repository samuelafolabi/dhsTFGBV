#' Harmonize DHS TFGBV items onto the shared domain panel
#'
#' Collapses a survey's technology-facilitated gender-based violence (TFGBV)
#' items into the shared set of binary domain indicators defined by the preset,
#' and attaches the complex-survey design variables (weight, cluster, stratum)
#' in standardized columns. The result is ready for \code{\link{fit_tfgbv_lca}}.
#'
#' Each domain is coded by applying the preset's item coding (by default
#' \code{\link{dhs_dv}}: 0 = never, 1:4 = experienced, else missing) to every
#' item listed for that domain and taking the logical OR: a woman is coded 1 if
#' she reports any contributing item, 0 if she reports none and at least one
#' item is observed, and \code{NA} if every contributing item is missing.
#'
#' @param data A data frame from \code{\link{load_dhs_tfgbv}}, or any data frame
#'   containing the preset's variables. If it carries a \code{"tfgbv_preset"}
#'   attribute, that preset is used unless \code{country_preset}/\code{var_map}
#'   override it.
#' @param country_preset,var_map Preset selectors, as in
#'   \code{\link{load_dhs_tfgbv}}. Optional when \code{data} already carries a
#'   preset attribute.
#' @param restrict_to Optional character vector of canonical domain keys to keep
#'   (for example the output of \code{\link{shared_tfgbv_domains}}). By default
#'   (\code{NULL}) the survey is harmonized to \emph{all} of its own domains;
#'   supply \code{restrict_to} to narrow to a cross-survey comparison panel.
#'   Keys not measured by this survey are ignored with a warning.
#' @param subsample If \code{TRUE} (default), keep only women with a positive
#'   survey weight, i.e. those actually administered the TFGBV module. With the
#'   DV/TFGBV subsample weight (\code{d005}) this restricts to the module
#'   subsample (matching the published analytic sample); with an all-women
#'   weight (\code{v005}, never zero) it keeps everyone. Applied before
#'   \code{na_to_zero} so non-respondents cannot be coerced to 0. Set
#'   \code{FALSE} to keep all rows.
#' @param na_to_zero Controls structural-missing coding. \code{NULL} (default)
#'   keeps domain missingness as \code{NA}. \code{TRUE} recodes \code{NA} to 0
#'   ("not experienced") on \emph{all} domains. A character vector of domain
#'   keys recodes \code{NA} to 0 on only those domains. Use this to reproduce
#'   the DHS convention of treating partner-only items (for example
#'   \code{monitoring_control}, asked only of ever-partnered women) as 0 for
#'   never-partnered women, instead of dropping them by listwise deletion in
#'   \code{\link{fit_tfgbv_lca}}. Applied before \code{drop_all_missing}.
#' @param drop_all_missing If \code{TRUE} (default), rows for which every
#'   harmonized domain is \code{NA} are dropped (these contribute nothing to the
#'   latent class model).
#'
#' @return A data frame with one binary column per harmonized domain, plus
#'   \code{.weight}, \code{.psu}, and \code{.strata} design columns. Attributes:
#'   \code{"tfgbv_domains"} (the domain names), \code{"tfgbv_preset"}, and
#'   \code{"tfgbv_survey_only"} (a data frame summarising reported-but-excluded
#'   survey-specific items, if any: \code{item}; \code{n_answered}, the number
#'   of women with a non-missing answer; \code{prevalence}, the survey-weighted
#'   share reporting the item among those women; and a \code{note}). The
#'   denominator is women who answered, which can differ from a survey report
#'   that counts women not asked the item as "no".
#'
#' @examples
#' data(tfgbv_synthetic)
#' h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
#' colSums(h[, attr(h, "tfgbv_domains")], na.rm = TRUE)
#' @seealso \code{\link{fit_tfgbv_lca}}
#' @export
harmonize_tfgbv <- function(data,
                            country_preset = NULL,
                            var_map = NULL,
                            restrict_to = NULL,
                            subsample = TRUE,
                            na_to_zero = NULL,
                            drop_all_missing = TRUE) {

  preset <- attr(data, "tfgbv_preset")
  if (!is.null(country_preset) || !is.null(var_map) || is.null(preset)) {
    if (is.null(country_preset)) country_preset <- "custom"
    preset <- .get_preset(country_preset, var_map)
  }

  code_fn <- .resolve_coding(preset$coding)
  domains <- names(preset$domains)

  # Optional restriction to a cross-survey comparison panel.
  if (!is.null(restrict_to)) {
    missing_req <- setdiff(restrict_to, domains)
    if (length(missing_req)) {
      warning("restrict_to asks for domain(s) this survey does not measure: ",
              paste(missing_req, collapse = ", "), "; ignored.", call. = FALSE)
    }
    domains <- intersect(domains, restrict_to)
    if (!length(domains)) {
      stop("No requested domains are measured by this survey.", call. = FALSE)
    }
  }

  # Restrict to the module subsample: keep only women with a positive survey
  # weight, i.e. those actually administered the TFGBV questions. With the
  # DV/TFGBV subsample weight (d005) this drops women not selected for the
  # module; with an all-women weight (v005, never 0) it keeps everyone. Done
  # before domain coding so that na_to_zero cannot turn a non-respondent into
  # an apparent "experienced nothing" case.
  if (isTRUE(subsample)) {
    w0 <- .pick_weight(data, preset$weight)
    keep0 <- !is.na(w0) & w0 > 0
    if (any(!keep0)) data <- data[keep0, , drop = FALSE]
    if (!nrow(data)) {
      stop("Subsample filter removed all rows (no positive weights found). ",
           "Set subsample = FALSE if this survey has no module subsample.",
           call. = FALSE)
    }
  }

  # Build one binary column per domain as the OR across its items.
  out <- vector("list", length(domains))
  names(out) <- domains
  for (d in domains) {
    items <- intersect(preset$domains[[d]], names(data))
    if (!length(items)) {
      warning("No items for domain '", d, "' were found; set to NA.",
              call. = FALSE)
      out[[d]] <- rep(NA_integer_, nrow(data))
      next
    }
    coded <- vapply(items, function(v) code_fn(data[[v]]),
                    numeric(nrow(data)))
    coded <- matrix(coded, nrow = nrow(data))
    any1  <- apply(coded, 1, function(r) any(r == 1, na.rm = TRUE))
    allna <- apply(coded, 1, function(r) all(is.na(r)))
    val <- as.integer(any1)
    val[allna] <- NA_integer_
    out[[d]] <- val
  }
  res <- as.data.frame(out)

  # Optional structural-zero coding: treat remaining NA on selected domains as
  # 0 ("not experienced"). This reproduces the common DHS convention of coding
  # partner-only items as 0 for never-partnered women (whose partner items are
  # missing by design), rather than dropping them by listwise deletion.
  if (!is.null(na_to_zero) && !isFALSE(na_to_zero)) {
    zero_doms <- if (isTRUE(na_to_zero)) domains else intersect(na_to_zero, domains)
    bad <- setdiff(if (isTRUE(na_to_zero)) character(0) else na_to_zero, domains)
    if (length(bad)) {
      warning("na_to_zero names domain(s) not in this harmonization: ",
              paste(bad, collapse = ", "), "; ignored.", call. = FALSE)
    }
    for (d in zero_doms) res[[d]][is.na(res[[d]])] <- 0L
  }

  # Standardized design columns.
  res$.weight <- .pick_weight(data, preset$weight)
  res$.psu    <- .pick_first(data, preset$psu)
  res$.strata <- .pick_first(data, preset$strata)

  # Summarise reported-but-excluded survey-only items: survey-weighted share
  # among women who answered, with the number who answered as the base.
  so <- intersect(preset$survey_only, names(data))
  survey_only_tbl <- NULL
  if (length(so)) {
    w_all <- res$.weight
    survey_only_tbl <- do.call(rbind, lapply(so, function(v) {
      cv <- code_fn(data[[v]])
      ok <- !is.na(cv) & !is.na(w_all)
      data.frame(
        item = v,
        n_answered = sum(ok),
        prevalence = if (any(ok)) round(.wmean(cv[ok], w_all[ok]), 4) else NA_real_,
        note = "weighted, among women who answered; excluded from domains",
        stringsAsFactors = FALSE
      )
    }))
    rownames(survey_only_tbl) <- NULL
  }

  if (isTRUE(drop_all_missing)) {
    keep <- rowSums(!is.na(res[, domains, drop = FALSE])) > 0
    res <- res[keep, , drop = FALSE]
  }

  attr(res, "tfgbv_domains")     <- domains
  attr(res, "tfgbv_preset")      <- preset
  attr(res, "tfgbv_survey_only") <- survey_only_tbl
  class(res) <- c("tfgbv_harmonized", "data.frame")
  res
}

#' @keywords internal
.wmean <- function(x, w) sum(x * w) / sum(w)

#' @keywords internal
.pick_weight <- function(data, candidates) {
  v <- .pick_first_name(data, candidates)
  if (is.null(v)) return(rep(1, nrow(data)))
  w <- suppressWarnings(as.numeric(data[[v]]))
  # DHS weights are stored x 1e6.
  if (stats::median(w, na.rm = TRUE) > 1000) w <- w / 1e6
  w
}

#' @keywords internal
.pick_first <- function(data, candidates) {
  v <- .pick_first_name(data, candidates)
  if (is.null(v)) return(rep(1L, nrow(data)))
  as.integer(as.numeric(data[[v]]))
}

#' @keywords internal
.pick_first_name <- function(data, candidates) {
  candidates <- candidates[candidates %in% names(data)]
  if (!length(candidates)) return(NULL)
  candidates[1]
}

#' @export
print.tfgbv_harmonized <- function(x, ...) {
  dom <- attr(x, "tfgbv_domains")
  preset <- attr(x, "tfgbv_preset")
  cat("<tfgbv_harmonized>\n")
  cat("Survey:", preset$label, "\n")
  cat("Rows:", nrow(x), "  Domains:", length(dom), "\n")
  w <- if (".weight" %in% names(x)) x$.weight else rep(1, nrow(x))
  prev <- vapply(dom, function(d) {
    ok <- !is.na(x[[d]]) & !is.na(w)
    if (any(ok)) round(.wmean(x[[d]][ok], w[ok]), 3) else NA_real_
  }, numeric(1))
  cat("Weighted domain prevalence:\n")
  print(data.frame(domain = dom, prevalence = prev, row.names = NULL))
  so <- attr(x, "tfgbv_survey_only")
  if (!is.null(so)) {
    cat("\nSurvey-only items (excluded from shared panel):\n")
    print(so)
  }
  invisible(x)
}
