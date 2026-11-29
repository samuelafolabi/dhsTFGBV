#' Canonical TFGBV domain vocabulary
#'
#' A controlled vocabulary of technology-facilitated gender-based violence
#' (TFGBV) domains. Every survey preset maps that survey's own items onto these
#' shared domain keys, by MEANING rather than by variable name or position.
#' Because all presets speak the same vocabulary, surveys from any number of DHS
#' countries can be compared simply by intersecting the domain keys each one
#' populates (see \code{\link{shared_tfgbv_domains}}).
#'
#' Adding a new country is therefore a matter of writing one preset that maps
#' its variables to these keys; no change to the modelling code is needed. If a
#' survey measures a construct not listed here, add a new key here first (and
#' document it) so that it can be shared with future surveys, rather than
#' inventing an ad hoc name inside a single preset.
#'
#' @format A named character vector: names are domain keys, values are
#'   one-line definitions.
#' @seealso \code{\link{tfgbv_domain_dictionary}}, \code{\link{tfgbv_presets}},
#'   \code{\link{shared_tfgbv_domains}}
#' @export
tfgbv_domains_canonical <- c(
  image_based_abuse  = "Non-consensual sharing of one's sexual or explicit images, videos or messages.",
  sextortion         = "Threats to share sensitive images or information unless demands are met.",
  doxxing            = "Sharing one's private or personal information with malicious intent.",
  hacking            = "Unauthorised access to one's devices, accounts or email to track, control or harm.",
  defamation         = "Using digital tools to spread false, distorted or exaggerated information about someone.",
  threats            = "Sending threatening messages via digital channels.",
  harassment         = "Repeated unwanted digital messaging, calls or contact.",
  humiliation        = "Using technology to humiliate or degrade someone (cyberbullying).",
  unwanted_sexual    = "Being sent unwanted sexual or explicit content.",
  monitoring_control = "Partner insistence on access to one's phone or credentials, or use of tracking software (digital coercive control)."
)

#' TFGBV domain dictionary as a data frame
#'
#' The same information as \code{\link{tfgbv_domains_canonical}}, as a two-column
#' data frame (\code{domain}, \code{definition}) for printing and documentation.
#'
#' @return A data frame.
#' @examples
#' tfgbv_domain_dictionary()
#' @export
tfgbv_domain_dictionary <- function() {
  data.frame(
    domain     = names(tfgbv_domains_canonical),
    definition = unname(tfgbv_domains_canonical),
    stringsAsFactors = FALSE
  )
}

#' Domains shared across two or more surveys
#'
#' Returns the TFGBV domains that are measured in common by all the supplied
#' surveys, i.e. the intersection of their domain keys. Use it to build the
#' comparison panel for a cross-country analysis: a domain can only be compared
#' across surveys that all measured it.
#'
#' @param ... Two or more surveys, each given as a preset name (for example
#'   \code{"KE_2025"}), a preset list, or a \code{tfgbv_harmonized} /
#'   \code{tfgbv} object produced by \code{\link{harmonize_tfgbv}}.
#' @return A character vector of shared domain keys (possibly empty), in
#'   canonical order.
#' @examples
#' shared_tfgbv_domains("KE_2025", "NG_2024")
#' @seealso \code{\link{harmonize_tfgbv}}, \code{\link{compare_tfgbv}}
#' @export
shared_tfgbv_domains <- function(...) {
  args <- list(...)
  if (length(args) < 2) {
    stop("Supply at least two surveys to intersect.", call. = FALSE)
  }
  dom_lists <- lapply(args, .domains_of)
  common <- Reduce(intersect, dom_lists)
  # Return in canonical order for stable output.
  intersect(names(tfgbv_domains_canonical), common)
}

#' Extract the domain keys of a survey argument
#' @keywords internal
.domains_of <- function(x) {
  if (is.character(x) && length(x) == 1) {
    p <- tfgbv_presets[[x]]
    if (is.null(p)) stop("Unknown preset: ", x, call. = FALSE)
    return(names(p$domains))
  }
  if (inherits(x, c("tfgbv_harmonized", "tfgbv"))) {
    d <- attr(x, "tfgbv_domains")
    if (!is.null(d)) return(d)
  }
  if (is.list(x) && !is.null(x$domains)) return(names(x$domains))
  stop("Cannot determine domains from argument of class ",
       paste(class(x), collapse = "/"), ".", call. = FALSE)
}
