#' Fit latent class models to harmonized TFGBV domains
#'
#' Fits a sequence of latent class analysis (LCA) models to the binary
#' harmonized TFGBV domain indicators with \code{poLCA}, and returns fit
#' statistics for class enumeration. Because \code{poLCA} fits an unweighted
#' measurement model, the DHS sampling weight is applied in a second step: when
#' \code{weights = TRUE}, survey-weighted class prevalences are obtained by
#' applying the weight to each woman's posterior class-membership probabilities
#' (a standard two-step pseudo-weighting for survey LCA). When \code{glca} is
#' installed, a bootstrap likelihood-ratio test (BLRT) for class enumeration can
#' also be requested.
#'
#' @param data A \code{tfgbv_harmonized} data frame from
#'   \code{\link{harmonize_tfgbv}} (or a data frame with the domain columns and
#'   a \code{.weight} column).
#' @param classes Integer vector of class counts to fit (default \code{1:5}).
#' @param weights Logical; if \code{TRUE} (default) also report survey-weighted
#'   class prevalences using the \code{.weight} column. The measurement model
#'   itself is fit unweighted by \code{poLCA}.
#' @param nrep Number of random starts per model to avoid local maxima
#'   (default 10). Increase for a final analysis if the solution is unstable.
#' @param maxiter Maximum EM iterations per start (default 1000, as in
#'   \code{poLCA}). Sparse TFGBV items can converge slowly; raise it if models
#'   report non-convergence.
#' @param blrt Logical; if \code{TRUE} and \code{glca} is installed, also
#'   compute a bootstrap LRT for class enumeration. Default \code{FALSE}.
#' @param nboot Bootstrap samples for the BLRT (default 100).
#' @param seed Optional integer seed for reproducible starts/bootstrap. The
#'   caller's random-number state is restored when the function returns.
#'
#' @return A list of class \code{tfgbv_lca} with elements:
#'   \describe{
#'     \item{models}{Named list of fitted \code{poLCA} objects, keyed by class
#'       count.}
#'     \item{fit}{Data frame of enumeration statistics (log-likelihood, number
#'       of parameters, AIC, BIC, sample-size-adjusted BIC, entropy, smallest
#'       class share).}
#'     \item{prevalence}{Named list, per class count, of unweighted and (when
#'       requested) survey-weighted class prevalences.}
#'     \item{blrt}{BLRT results from \code{glca}, or \code{NULL}.}
#'     \item{domains}{The domain names modelled.}
#'     \item{weighted}{Logical, whether weighted prevalences were computed.}
#'   }
#'
#' @details
#' The BLRT does not, on its own, select a model: in TFGBV data it often keeps
#' favouring more classes. Choose the number of classes on the balance of BIC,
#' interpretability, class size, and entropy, not on any single index.
#'
#' @examples
#' data(tfgbv_synthetic)
#' h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
#' fits <- fit_tfgbv_lca(h, classes = 1:3, nrep = 1, seed = 1)
#' fits$fit
#' @seealso \code{\link{plot_tfgbv_profiles}}
#' @importFrom stats as.formula
#' @export
fit_tfgbv_lca <- function(data,
                          classes = 1:5,
                          weights = TRUE,
                          nrep = 10,
                          maxiter = 1000,
                          blrt = FALSE,
                          nboot = 100,
                          seed = NULL) {

  if (!requireNamespace("poLCA", quietly = TRUE)) {
    stop("fit_tfgbv_lca() requires the 'poLCA' package.", call. = FALSE)
  }
  if (!is.null(seed)) {
    # Restore the caller's random-number state on exit, so that supplying
    # `seed` does not change the user's global RNG stream.
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
      on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
    } else {
      on.exit(if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
        rm(".Random.seed", envir = globalenv()), add = TRUE)
    }
    set.seed(seed)
  }

  domains <- attr(data, "tfgbv_domains")
  if (is.null(domains)) {
    domains <- setdiff(names(data), c(".weight", ".psu", ".strata"))
  }

  # poLCA needs factors coded 1..K with no NA in the manifest matrix; it uses
  # listwise-complete rows. Recode 0/1 -> 1/2.
  mf <- data[, domains, drop = FALSE]
  mf[] <- lapply(mf, function(x) as.integer(x) + 1L)
  complete <- stats::complete.cases(mf)
  mf <- mf[complete, , drop = FALSE]

  w <- NULL
  use_w <- isTRUE(weights) && ".weight" %in% names(data)
  if (use_w) w <- data$.weight[complete]

  f <- stats::as.formula(
    paste0("cbind(", paste(domains, collapse = ", "), ") ~ 1")
  )

  models <- list()
  fit_rows <- list()
  prevalence <- list()
  for (k in classes) {
    m <- poLCA::poLCA(f, data = mf, nclass = k, nrep = nrep,
                      maxiter = maxiter, verbose = FALSE, calc.se = FALSE)
    models[[as.character(k)]] <- m

    p_unw <- m$P
    p_w <- if (use_w) .weighted_prevalence(m, w) else NULL
    prevalence[[as.character(k)]] <- list(unweighted = p_unw, weighted = p_w)

    min_share <- if (k == 1) 1 else min(if (use_w) p_w else p_unw)
    fit_rows[[as.character(k)]] <- data.frame(
      classes      = k,
      log_lik      = m$llik,
      n_params     = m$npar,
      AIC          = m$aic,
      BIC          = m$bic,
      aBIC         = .sabic(m),
      entropy      = .entropy(m),
      min_class    = min_share,
      stringsAsFactors = FALSE
    )
  }
  fit <- do.call(rbind, fit_rows)
  rownames(fit) <- NULL

  blrt_res <- NULL
  if (isTRUE(blrt)) {
    blrt_res <- .run_blrt(mf, domains, classes, nboot, seed)
  }

  structure(
    list(models = models, fit = fit, prevalence = prevalence,
         blrt = blrt_res, domains = domains, weighted = use_w),
    class = "tfgbv_lca"
  )
}

#' Survey-weighted class prevalence from posterior membership
#' @keywords internal
.weighted_prevalence <- function(m, w) {
  post <- m$posterior
  if (is.null(post)) return(m$P)
  w <- w[seq_len(nrow(post))]
  cs <- colSums(post * w) / sum(w)
  cs / sum(cs)
}

#' Sample-size-adjusted BIC for a poLCA fit
#' @keywords internal
.sabic <- function(m) {
  n <- m$Nobs
  -2 * m$llik + m$npar * log((n + 2) / 24)
}

#' Normalized entropy (class separation) for a poLCA fit
#' @keywords internal
.entropy <- function(m) {
  post <- m$posterior
  if (is.null(post) || ncol(post) < 2) return(NA_real_)
  n <- nrow(post); K <- ncol(post)
  e <- -sum(post * log(post + 1e-12))
  1 - e / (n * log(K))
}

#' Bootstrap LRT via glca (k vs k-1), if available. Unweighted.
#' @keywords internal
.run_blrt <- function(mf, domains, classes, nboot, seed) {
  if (!requireNamespace("glca", quietly = TRUE)) {
    warning("blrt = TRUE needs the 'glca' package; skipping BLRT.",
            call. = FALSE)
    return(NULL)
  }
  # glca cannot fit a 1-class model, so BLRT is defined for k >= 2.
  ks <- classes[classes >= 2]
  gf <- stats::as.formula(
    paste0("glca::item(", paste(domains, collapse = ", "), ") ~ 1")
  )
  fits <- lapply(ks, function(k) {
    glca::glca(gf, data = mf, nclass = k, verbose = FALSE, seed = seed)
  })
  names(fits) <- as.character(ks)
  do.call(glca::gofglca, c(fits, list(test = "boot", nboot = nboot,
                                       seed = seed)))
}

#' @export
print.tfgbv_lca <- function(x, ...) {
  cat("<tfgbv_lca> latent class models for domains:",
      paste(x$domains, collapse = ", "), "\n")
  cat("Class prevalences:", if (x$weighted) "survey-weighted" else "unweighted",
      "\n\n")
  print(x$fit, row.names = FALSE)
  if (!is.null(x$blrt)) {
    cat("\nBootstrap LRT (glca, unweighted):\n")
    print(x$blrt)
  }
  invisible(x)
}
