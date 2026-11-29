#' dhsTFGBV: Harmonize and Analyse TFGBV Items in DHS Data
#'
#' Tools to read the technology-facilitated gender-based violence (TFGBV) items
#' from Demographic and Health Survey (DHS) women's recode files, harmonise them
#' across surveys that use different variable names and structures, and fit
#' survey-weighted latent class models. All processing is local, so microdata
#' never leave the user's machine, in keeping with the DHS Program data-use
#' agreement.
#'
#' @section Main functions:
#' \describe{
#'   \item{\code{\link{load_dhs_tfgbv}}}{Read the relevant columns from a DHS
#'     women's recode.}
#'   \item{\code{\link{harmonize_tfgbv}}}{Collapse survey items onto the shared
#'     TFGBV domain panel.}
#'   \item{\code{\link{fit_tfgbv_lca}}}{Fit survey-weighted latent class
#'     models.}
#'   \item{\code{\link{plot_tfgbv_profiles}}}{Plot class item-response
#'     profiles.}
#'   \item{\code{\link{run_tfgbv_app}}}{Launch the local Shiny app.}
#' }
#'
#' @section Presets:
#' \code{\link{tfgbv_presets}} holds the built-in survey maps (\code{"KE_2025"},
#' \code{"NG_2024"}); supply your own via \code{var_map} with
#' \code{country_preset = "custom"}.
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom rlang .data
NULL
