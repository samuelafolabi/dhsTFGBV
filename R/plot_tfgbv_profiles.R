#' Plot latent class item-response profiles
#'
#' Draws the conditional probability of reporting each harmonized TFGBV domain,
#' given latent class membership — the standard way to read an LCA solution.
#' The output is a \code{ggplot} object, so it can be themed or saved further.
#'
#' @param model Either a \code{tfgbv_lca} object (in which case \code{k} selects
#'   the model) or a single fitted \code{poLCA} object.
#' @param k When \code{model} is a \code{tfgbv_lca} object, the class count to
#'   plot. Defaults to the largest fitted model.
#' @param style One of \code{"heatmap"} (default) or \code{"line"}. The heatmap
#'   uses a greyscale fill, suitable for monochrome print.
#' @param facet_by Reserved for future grouped (multi-survey) plots; currently
#'   ignored with a note if supplied.
#' @param class_labels Optional character vector of labels for the classes, in
#'   order.
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' data(tfgbv_synthetic)
#' h <- harmonize_tfgbv(tfgbv_synthetic, country_preset = "KE_2025")
#' fits <- fit_tfgbv_lca(h, classes = 1:4, nrep = 5, seed = 1)
#' plot_tfgbv_profiles(fits, k = 4)
#' @seealso \code{\link{fit_tfgbv_lca}}
#' @export
plot_tfgbv_profiles <- function(model,
                                k = NULL,
                                style = c("heatmap", "line"),
                                facet_by = NULL,
                                class_labels = NULL) {

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("plot_tfgbv_profiles() requires the 'ggplot2' package.",
         call. = FALSE)
  }
  if (!is.null(facet_by)) {
    message("facet_by is reserved for grouped plots and is ignored here.")
  }
  style <- match.arg(style)

  fit <- .extract_polca(model, k)
  probs <- fit$probs      # list: one matrix per item, rows = classes
  domains <- names(probs)
  shares <- .class_shares(model, fit, k)

  # Probability of "experienced" (level 2) for each item x class.
  long <- do.call(rbind, lapply(domains, function(d) {
    p <- probs[[d]]
    data.frame(
      domain = d,
      class  = factor(seq_len(nrow(p))),
      prob   = p[, ncol(p)],
      stringsAsFactors = FALSE
    )
  }))

  lab <- if (!is.null(class_labels)) class_labels else
    paste0("Class ", seq_along(shares),
           " (", sprintf("%.0f%%", 100 * shares), ")")
  levels(long$class) <- lab

  long$domain <- factor(long$domain, levels = rev(domains))

  if (style == "heatmap") {
    p <- ggplot2::ggplot(
      long, ggplot2::aes(x = .data$class, y = .data$domain, fill = .data$prob)
    ) +
      ggplot2::geom_tile(color = "grey40") +
      ggplot2::geom_text(
        ggplot2::aes(label = sprintf("%.2f", .data$prob)), size = 3) +
      ggplot2::scale_fill_gradient(
        low = "white", high = "grey25", limits = c(0, 1),
        name = "P(report)") +
      ggplot2::labs(x = NULL, y = NULL,
                    title = "TFGBV latent class item-response profiles") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
  } else {
    p <- ggplot2::ggplot(
      long, ggplot2::aes(x = .data$domain, y = .data$prob,
                         group = .data$class, linetype = .data$class)
    ) +
      ggplot2::geom_line() +
      ggplot2::geom_point() +
      ggplot2::ylim(0, 1) +
      ggplot2::labs(x = NULL, y = "P(report)", linetype = NULL,
                    title = "TFGBV latent class item-response profiles") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(axis.text.x =
                       ggplot2::element_text(angle = 30, hjust = 1))
  }
  p
}

#' Pull a poLCA fit out of either input type
#' @keywords internal
.extract_polca <- function(model, k) {
  if (inherits(model, "tfgbv_lca")) {
    if (is.null(k)) {
      k <- max(as.integer(names(model$models)))
    }
    fit <- model$models[[as.character(k)]]
    if (is.null(fit)) {
      stop("No fitted model for k = ", k, ".", call. = FALSE)
    }
    return(fit)
  }
  if (inherits(model, "poLCA")) return(model)
  stop("`model` must be a tfgbv_lca or poLCA object.", call. = FALSE)
}

#' Class shares, preferring survey-weighted prevalence when available
#' @keywords internal
.class_shares <- function(model, fit, k) {
  if (inherits(model, "tfgbv_lca")) {
    if (is.null(k)) k <- max(as.integer(names(model$models)))
    pr <- model$prevalence[[as.character(k)]]
    if (!is.null(pr)) {
      s <- if (!is.null(pr$weighted)) pr$weighted else pr$unweighted
      if (!is.null(s)) return(s)
    }
  }
  fit$P
}
