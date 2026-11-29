#' Load the TFGBV and survey-design variables from a DHS women's recode
#'
#' Reads a DHS individual (women's) recode file and keeps only the variables
#' needed to study technology-facilitated gender-based violence (TFGBV): the
#' TFGBV items and survey-only items named in the preset, the candidate weight
#' variables, the primary sampling unit, and the stratum variable(s). Reading
#' only the needed columns keeps memory use modest, since full IR recode files
#' are large.
#'
#' All reading is local: the file you pass is read from your own disk with
#' \code{haven::read_dta} and nothing is transmitted anywhere.
#'
#' @param path Path to a DHS women's recode in Stata format (\code{.dta}), or a
#'   data frame already in memory (in which case it is used as-is).
#' @param country_preset Name of a built-in preset in
#'   \code{\link{tfgbv_presets}} (for example \code{"KE_2025"} or
#'   \code{"NG_2024"}), or \code{"custom"} to supply \code{var_map}.
#' @param var_map A custom preset list (see \code{\link{tfgbv_presets}} for the
#'   structure). Required when \code{country_preset = "custom"}; ignored
#'   otherwise.
#' @param keep_extra Optional character vector of additional variable names to
#'   read (for example covariates for later modelling).
#'
#' @return A data frame (tibble) of the selected columns, with an attribute
#'   \code{"tfgbv_preset"} holding the resolved preset. Variables named in the
#'   preset but absent from the file are reported with a warning and skipped.
#'
#' @examples
#' \dontrun{
#' ke <- load_dhs_tfgbv("KEIR91FL.DTA", country_preset = "KE_2025")
#' ng <- load_dhs_tfgbv("NGIR8BFL.DTA", country_preset = "NG_2024")
#' }
#' @seealso \code{\link{harmonize_tfgbv}}
#' @importFrom haven read_dta
#' @export
load_dhs_tfgbv <- function(path,
                           country_preset = c("KE_2025", "NG_2024", "custom"),
                           var_map = NULL,
                           keep_extra = NULL) {

  preset <- .get_preset(country_preset, var_map)

  wanted <- unique(c(
    unlist(preset$domains, use.names = FALSE),
    preset$survey_only,
    preset$weight,
    preset$psu,
    preset$strata,
    keep_extra
  ))
  wanted <- wanted[!is.na(wanted) & nzchar(wanted)]

  if (is.data.frame(path)) {
    dat <- path
  } else {
    if (!file.exists(path)) {
      stop("File not found: ", path, call. = FALSE)
    }
    # read_dta reads the whole file; select afterwards. col_select keeps only
    # the requested columns in memory for large recodes.
    present_cols <- names(haven::read_dta(path, n_max = 0))
    read_cols <- intersect(wanted, present_cols)
    dat <- haven::read_dta(path, col_select = dplyr::all_of(read_cols))
  }

  have <- intersect(wanted, names(dat))
  missing <- setdiff(wanted, names(dat))
  if (length(missing)) {
    warning("Preset variables not found in the file and skipped: ",
            paste(missing, collapse = ", "), call. = FALSE)
  }

  dat <- dat[, intersect(names(dat), wanted), drop = FALSE]
  attr(dat, "tfgbv_preset") <- preset
  dat
}

#' Resolve a preset argument to a preset list
#' @keywords internal
.get_preset <- function(country_preset, var_map) {
  country_preset <- match.arg(country_preset,
                              c("KE_2025", "NG_2024", "custom"))
  if (country_preset == "custom") {
    if (is.null(var_map)) {
      stop("country_preset = \"custom\" requires a var_map.", call. = FALSE)
    }
    return(.validate_preset(var_map))
  }
  tfgbv_presets[[country_preset]]
}

#' Minimal structural check on a custom preset
#' @keywords internal
.validate_preset <- function(p) {
  needed <- c("domains", "coding", "weight", "psu")
  miss <- setdiff(needed, names(p))
  if (length(miss)) {
    stop("Custom preset is missing: ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  if (!is.list(p$domains) || is.null(names(p$domains))) {
    stop("Custom preset `domains` must be a named list.", call. = FALSE)
  }
  non_canon <- setdiff(names(p$domains), names(tfgbv_domains_canonical))
  if (length(non_canon)) {
    warning("Preset uses domain key(s) not in the canonical vocabulary: ",
            paste(non_canon, collapse = ", "),
            ". These can never be shared with another survey; add them to ",
            "tfgbv_domains_canonical if they are genuine new domains.",
            call. = FALSE)
  }
  if (is.null(p$label)) p$label <- "Custom survey"
  if (is.null(p$strata)) p$strata <- character(0)
  if (is.null(p$survey_only)) p$survey_only <- character(0)
  p
}
