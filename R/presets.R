#' Built-in TFGBV harmonization presets
#'
#' A named list of survey presets. Each preset describes, for one DHS women's
#' (individual) recode, how that survey's technology-facilitated gender-based
#' violence (TFGBV) items and complex-survey design variables map onto the
#' canonical TFGBV domain vocabulary (\code{\link{tfgbv_domains_canonical}}).
#'
#' @details
#' Crucially, each preset declares the \emph{full} set of domains that its
#' survey measures, not a lowest-common-denominator subset. A survey is
#' harmonized to all of its own domains by default; the shared panel for a
#' cross-country comparison is computed separately, at comparison time, by
#' intersecting domain keys (see \code{\link{shared_tfgbv_domains}} and the
#' \code{restrict_to} argument of \code{\link{harmonize_tfgbv}}). This keeps the
#' package useful for a single rich survey while still supporting strict
#' cross-survey comparison.
#'
#' A preset is a list with these elements:
#' \describe{
#'   \item{label}{Human-readable survey name.}
#'   \item{domains}{Named list. Each name is a canonical domain key (from
#'     \code{\link{tfgbv_domains_canonical}}); each value is a character vector
#'     of the survey variables that, taken together (logical OR), indicate that
#'     domain. A woman is coded 1 on the domain if she reports any listed item,
#'     0 if she reports none and at least one item is non-missing, and
#'     \code{NA} if all listed items are missing.}
#'   \item{coding}{A function (or string naming one) mapping a raw item value to
#'     experienced / not-experienced. The DHS DV-style coding treats 0 as
#'     "never", 1:4 as "experienced", and everything else as missing.}
#'   \item{weight}{Candidate weight variables, in order of preference (DV/TFGBV
#'     subsample weight \code{d005} first, then all-women \code{v005}); divided
#'     by 1e6 per DHS convention.}
#'   \item{psu}{Primary sampling unit (cluster) variable.}
#'   \item{strata}{Sampling stratum variable(s), in order of preference.}
#'   \item{survey_only}{Variables that do not map to any canonical domain (for
#'     example a perpetrator roster). They are read and reported for context but
#'     never pooled into a domain.}
#' }
#'
#' Domain keys are validated against the canonical vocabulary; a preset that
#' invents a new key triggers a warning, because an unrecognised key can never
#' intersect with another survey's domains.
#'
#' @section Adding a country:
#' To support a new DHS survey, write a preset that maps its variables to the
#' canonical keys (adding a new key to \code{\link{tfgbv_domains_canonical}}
#' first if the survey measures something genuinely new), and either add it here
#' or pass it as \code{var_map} with \code{country_preset = "custom"}.
#'
#' @format A named list of preset definitions.
#' @seealso \code{\link{tfgbv_domains_canonical}},
#'   \code{\link{harmonize_tfgbv}}, \code{\link{shared_tfgbv_domains}}
#' @export
tfgbv_presets <- list(

  ## ---- Kenya 2025-26 Mini DHS (KEIR91) -----------------------------------
  ## Mappings verified against the KEIR91FL variable labels. Partner items
  ## (stv07*) and non-partner items (stv09*) are OR-ed into any-perpetrator
  ## domains; note the item ORDER differs between the two blocks.
  ## stv08 is a single combined question about any PREVIOUS husband/partner
  ## (shared sexual images OR personal information OR spread false information
  ## OR gained access to devices). It spans four domains at once, so it cannot be
  ## assigned to any one of them; it is kept as a survey-only item (read and
  ## reported, never pooled). The KMDHS report tabulates it separately as
  ## "TFGBV from previous partner" (Table 14.2).
  KE_2025 = list(
    label = "Kenya 2025-26 Mini DHS (women's recode)",
    domains = list(
      image_based_abuse  = c("stv07a", "stv09a"), # shared explicit images
      doxxing            = c("stv07b", "stv09c"), # shared private information
      sextortion         = c("stv07c", "stv09d"), # threat to share unless demands
      hacking            = c("stv07d", "stv09e"), # gained access to devices/accounts
      defamation         = c("stv07e", "stv09f"), # spread false/distorted information
      threats            = c("stv07f", "stv09b"), # threatening messages
      harassment         = c("stv07g", "stv09g"), # repeated harassment
      unwanted_sexual    = c("stv09h"),           # unwanted sexual content (non-partner)
      monitoring_control = c("d101g", "d101h", "d101i") # digital coercive control
    ),
    coding = "dhs_dv",
    weight = c("d005", "v005"),
    psu    = "v021",
    strata = c("v022", "v023"),
    survey_only = c("stv08")
  ),

  ## ---- Nigeria 2024 DHS (NGIR8B) -----------------------------------------
  ## DHS Stata recodes store names in lower case (sd21a, not SD21A). Mappings
  ## verified against the NGIR8BFL variable labels. Nigeria measures only four
  ## any-perpetrator forms; it does NOT measure doxxing, sextortion, hacking,
  ## defamation, harassment or monitoring/control, and its perpetrator roster
  ## (sd21ca-sd21cx) does not map to a violence domain.
  NG_2024 = list(
    label = "Nigeria 2024 DHS (women's recode)",
    domains = list(
      humiliation       = c("sd21a"), # humiliated with technology
      threats           = c("sd21b"), # threatened via technology
      image_based_abuse = c("sd21c"), # shared sexual photos/videos
      unwanted_sexual   = c("sd21d")  # sent sexual photos/videos/messages
    ),
    coding = "dhs_dv",
    weight = c("d005", "v005"),
    psu    = "v021",
    strata = c("v022", "v023"),
    survey_only = c("sd21ca", "sd21cb", "sd21cc", "sd21cd", "sd21ce",
                    "sd21cf", "sd21cg", "sd21ch", "sd21ci", "sd21cj",
                    "sd21ck", "sd21cl", "sd21cm", "sd21cn", "sd21co",
                    "sd21cp", "sd21cq", "sd21cr", "sd21cs", "sd21cx")
  )
)

#' DHS domestic-violence style item coding
#'
#' Turns a raw DHS DV / TFGBV item into a 0/1/NA experienced indicator: value 0
#' is "never" (0), values 1 through 4 are "experienced" (1), and any other value
#' (including DHS missing codes) becomes \code{NA}.
#'
#' @param x A numeric or labelled vector of raw item values.
#' @return An integer vector of 0, 1, or \code{NA}.
#' @export
dhs_dv <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  out <- rep(NA_integer_, length(x))
  out[x == 0]     <- 0L
  out[x %in% 1:4] <- 1L
  out
}

#' Resolve a coding function from a preset's \code{coding} field
#' @keywords internal
.resolve_coding <- function(coding) {
  if (is.function(coding)) return(coding)
  if (identical(coding, "dhs_dv")) return(dhs_dv)
  get(coding, mode = "function")
}
