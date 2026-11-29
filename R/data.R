#' Synthetic DHS-style women's recode for demonstration
#'
#' A small simulated dataset that mimics the structure of a DHS women's
#' (individual) recode carrying a technology-facilitated gender-based violence
#' (TFGBV) module. It exists so that the full \code{dhsTFGBV} pipeline can be
#' run, demonstrated, and tested without DHS credentials. It is **not** real DHS
#' data and must not be interpreted as survey results.
#'
#' The variables are named to match the Kenya 2025-26 Mini DHS preset
#' (\code{"KE_2025"}): partner items \code{stv07a}-\code{stv07g}, non-partner
#' items \code{stv09a}-\code{stv09h}, digital-control items \code{d101g}-
#' \code{d101i}, and the survey-design variables \code{d005}, \code{v005},
#' \code{v021}, \code{v022}. Item values follow DHS DV coding (0 = never,
#' 1:4 = experienced). Responses were drawn from a known three-class latent
#' structure (minimal / harassment-and-control / poly-victimization) over the
#' nine canonical TFGBV domains, so a multi-class model should recover
#' interpretable profiles.
#'
#' @format A data frame with 2000 rows and 22 variables.
#' @source Simulated by \code{data-raw/make_synthetic.R}.
#' @examples
#' data(tfgbv_synthetic)
#' str(tfgbv_synthetic)
"tfgbv_synthetic"
