studio_write_pdf <- function(file, draw, width = 8, height = 6, unicode = FALSE) {
  tmp <- tempfile("studio-plot-", tmpdir = dirname(file), fileext = ".pdf")
  on.exit(unlink(tmp), add = TRUE)
  if (unicode) {
    pages_dir <- tempfile("studio-plot-pages-")
    if (!dir.create(pages_dir)) stop("Could not create a temporary folder for the plot.", call. = FALSE)
    on.exit(unlink(pages_dir, recursive = TRUE), add = TRUE)
    # Use the same shaping and font fallback as the PNG device; base PDF fonts cannot do this.
    ragg::agg_png(file.path(pages_dir, "page-%04d.png"), width = width, height = height,
                  units = "in", res = 300, background = "white")
    image_device <- grDevices::dev.cur()
    on.exit(if (image_device %in% grDevices::dev.list()) grDevices::dev.off(image_device), add = TRUE, after = FALSE)
    draw()
    grDevices::dev.off(image_device)
    pages <- sort(list.files(pages_dir, pattern = "^page-[0-9]+[.]png$", full.names = TRUE))
    if (!length(pages)) stop("No plot pages were produced.", call. = FALSE)
  }
  grDevices::pdf(tmp, width = width, height = height)
  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE, after = FALSE)
  if (unicode) {
    graphics::par(mar = rep(0, 4))
    for (page in pages) {
      graphics::plot.new()
      graphics::plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
      graphics::rasterImage(png::readPNG(page, native = TRUE), 0, 0, 1, 1, interpolate = FALSE)
    }
  } else {
    draw()
  }
  grDevices::dev.off(device)
  if (!file.copy(tmp, file, overwrite = TRUE)) stop("Could not save plot: ", file, call. = FALSE)
  invisible(file)
}

studio_plot_labels <- function(pack) {
  keys <- c("In-sample model fit", "Cross-validated predictive performance",
    "Hmsc model fit and cross-validation", "No paired in-sample and cross-validation metrics were available.",
    "Dunn-Smyth residuals", "Values on the linear predictor scale", "Row index", "Column index",
    "Normal Q-Q plot", "Theoretical quantiles", "Sample quantiles",
    "Biotic association", "Environmental predictor importance", "Spatial predictor importance", "Biotic importance")
  as.list(pack[intersect(keys, names(pack))])
}

studio_plot_label <- function(labels, key) {
  text <- labels[[key]]
  if (is.character(text) && length(text) == 1L && nzchar(text)) text else key
}

studio_plot_has_unicode <- function(...) {
  text <- as.character(unlist(list(...), use.names = FALSE))
  any(nchar(text, type = "bytes") != nchar(text, type = "chars"), na.rm = TRUE)
}

studio_plot_fit_text <- function(text, space, cex = 1) {
  measured <- graphics::strwidth(text, units = "inches", cex = cex)
  if (length(measured) == 1L && is.finite(measured) && measured > space) cex * space / measured else cex
}

studio_plot_source <- function(helpers, labels) {
  helpers <- c(list(studio_write_pdf = studio_write_pdf, studio_plot_label = studio_plot_label,
    studio_plot_fit_text = studio_plot_fit_text, studio_plot_has_unicode = studio_plot_has_unicode), helpers)
  definitions <- unlist(lapply(names(helpers), function(name) {
    definition <- deparse(helpers[[name]])
    c(paste0(name, " <- ", definition[1L]), definition[-1L])
  }), use.names = FALSE)
  # Encode UTF-8 labels as bytes so replay source stays portable under different OS locales.
  keys <- as.character(names(labels))
  entries <- vapply(labels, function(label) {
    paste0("rawToChar(as.raw(c(", paste(as.integer(charToRaw(enc2utf8(label))), collapse = ","), ")))")
  }, character(1))
  c(definitions, "studio_replay_plot_labels <- list(",
    paste0(paste(sprintf("%s = %s", encodeString(keys, quote = "\""), entries), collapse = ",\n"), ")"),
    'for (key in names(studio_replay_plot_labels)) Encoding(studio_replay_plot_labels[[key]]) <- "UTF-8"')
}

studio_hmsc_fit_pdf <- function(file, training, validation, labels = list()) {
  caption <- function(key) studio_plot_label(labels, key)
  wrote <- FALSE
  studio_write_pdf(file, function() {
    graphics::par(mar = c(5.4, 5.6, 4.1, 2.1))
    for (j in seq_along(training)) {
      name <- names(training)[j]
      if (is.null(name) || is.na(name) || !nzchar(name)) name <- as.character(j)
      valid <- if (!is.null(names(validation))) validation[[name]] else
        if (length(validation) >= j) validation[[j]]
      for (metric in c("TjurR2", "R2", "AUC", "SR2")) {
        x <- training[[j]][[metric]]
        y <- valid[[metric]]
        if (!is.numeric(x) || !is.numeric(y)) next
        if (!is.null(names(x)) && !is.null(names(y))) {
          shared <- intersect(names(x), names(y))
          x <- x[shared]
          y <- y[shared]
        }
        if (length(x) != length(y)) next
        ok <- is.finite(x) & is.finite(y)
        if (!any(ok)) next
        limits <- if (identical(metric, "AUC")) c(0, 1) else c(-1, 1)
        title <- if (identical(metric, "TjurR2")) "Tjur R2" else metric
        graphics::plot(x[ok], y[ok], xlim = limits, ylim = limits, xlab = "", ylab = "")
        main <- paste(name, title, sep = ": ")
        xlab <- caption("In-sample model fit")
        ylab <- caption("Cross-validated predictive performance")
        space <- graphics::par("pin")
        graphics::title(main = main, cex.main = studio_plot_fit_text(main, space[1], 1.2))
        graphics::title(xlab = xlab, cex.lab = studio_plot_fit_text(xlab, space[1]))
        graphics::title(ylab = ylab, cex.lab = studio_plot_fit_text(ylab, space[2]))
        graphics::abline(0, 1)
        if (identical(metric, "AUC")) {
          graphics::abline(v = 0.5, h = 0.5)
        }
        wrote <<- TRUE
      }
    }
    if (!wrote) {
      graphics::plot.new()
      main <- caption("Hmsc model fit and cross-validation")
      message <- caption("No paired in-sample and cross-validation metrics were available.")
      space <- graphics::par("pin")[1]
      graphics::title(main = main, cex.main = studio_plot_fit_text(main, space, 1.2))
      graphics::text(0.5, 0.5, message, cex = studio_plot_fit_text(message, space * 0.95))
    }
  }, unicode = studio_plot_has_unicode(labels, names(training)))
  invisible(wrote)
}

studio_boral_residual_pdf <- function(file, fit, labels = list()) {
  # boral 2.0.3 looks up unused row IDs even for a fit without row effects.
  display_fit <- fit
  if (identical(display_fit$row.eff, "none") && is.null(display_fit$row.coefs)) display_fit$row.ids <- NULL
  caption <- function(key) studio_plot_label(labels, key)
  studio_write_pdf(file, function() {
    graphics::par(mar = c(5.4, 5.6, 4.1, 2.1))
    # The same fitted values and randomized quantile residuals used by plot.boral.
    surface <- boral::fitted.boral(display_fit, est = "median", include.ranef = TRUE, linear.predictor = TRUE)
    ds <- boral::ds.residuals(object = display_fit, est = "median", include.ranef = TRUE)
    print(ds$agree.ordinal)
    residuals <- ds$residuals
    cols <- grDevices::rainbow(ncol(residuals))
    ylab <- caption("Dunn-Smyth residuals")
    graphics::matplot(surface, residuals, pch = 1, col = cols,
      ylab = ylab, xlab = caption("Values on the linear predictor scale"))
    graphics::abline(h = 0, lty = 2)
    graphics::matplot(residuals, pch = 1, col = cols, xaxt = "n",
      ylab = ylab, xlab = caption("Row index"))
    graphics::axis(1, at = seq_len(nrow(residuals)), labels = rownames(fit$lv.mean), las = 2, cex.axis = 0.7)
    graphics::abline(h = 0, lty = 2)
    graphics::matplot(t(residuals), pch = 1, col = "black", xaxt = "n",
      ylab = ylab, xlab = caption("Column index"))
    graphics::axis(1, at = seq_len(ncol(residuals)), labels = rownames(fit$coefs.mean), las = 2, cex.axis = 0.7)
    graphics::abline(h = 0, lty = 2)
    stats::qqnorm(residuals[is.finite(residuals)], main = caption("Normal Q-Q plot"),
      xlab = caption("Theoretical quantiles"), ylab = caption("Sample quantiles"))
  }, unicode = studio_plot_has_unicode(labels, rownames(fit$lv.mean), rownames(fit$coefs.mean)))
}

studio_boral_coefficient_pdf <- function(file, fit) {
  covariates <- intersect(colnames(fit$X), colnames(fit$X.coefs.median))
  if (!length(covariates)) stop("No covariate coefficient estimates are available to plot.", call. = FALSE)
  studio_write_pdf(file, function() {
    for (name in covariates) boral::coefsplot(covname = name, object = fit)
  }, unicode = studio_plot_has_unicode(covariates, rownames(fit$X.coefs.mean)))
}

studio_sjsdm_importance_pdf <- function(file, importance, environmental = NULL, spatial = NULL, labels = list()) {
  caption <- function(key) studio_plot_label(labels, key)
  identifiers <- list(env = environmental, spatial = spatial, biotic = caption("Biotic association"))
  titles <- c(env = caption("Environmental predictor importance"), spatial = caption("Spatial predictor importance"),
              biotic = caption("Biotic importance"))
  components <- list()
  for (component in names(titles)) {
    values <- importance[[component]]
    if (is.null(values) || !is.numeric(values) || !length(values) || !any(is.finite(values))) next
    mat <- as.matrix(values)
    if (is.null(rownames(mat))) rownames(mat) <- as.character(seq_len(nrow(mat)))
    if (is.null(colnames(mat))) colnames(mat) <- if (length(identifiers[[component]]) == ncol(mat))
      identifiers[[component]] else as.character(seq_len(ncol(mat)))
    components[[component]] <- mat
  }
  if (!length(components)) stop("No finite sjSDM importance values are available to plot.", call. = FALSE)
  limits <- range(unlist(components, use.names = FALSE), finite = TRUE)
  if (diff(limits) == 0) limits <- limits + c(-1, 1) * max(abs(limits[1]), 1) * 0.01
  colors <- grDevices::hcl.colors(64, "Viridis")
  graphics_blocks <- function(n, size) split(seq_len(n), (seq_len(n) - 1L) %/% size)
  studio_write_pdf(file, function() {
    for (component in names(components)) {
      full <- components[[component]]
      for (rows in graphics_blocks(nrow(full), 30L)) {
        for (cols in graphics_blocks(ncol(full), 15L)) {
          mat <- full[rev(rows), cols, drop = FALSE]
          graphics::layout(matrix(c(1L, 2L), nrow = 1L), widths = c(8, 1))
          graphics::par(mar = c(8, 6, 3, 1))
          graphics::image(seq_len(ncol(mat)), seq_len(nrow(mat)), t(mat), col = colors,
                          zlim = limits, axes = FALSE, xlab = "", ylab = "")
          main <- titles[[component]]
          graphics::title(main = main, cex.main = studio_plot_fit_text(main, graphics::par("pin")[1], 1.2))
          graphics::axis(1, seq_len(ncol(mat)), colnames(mat), las = if (ncol(mat) == 1L) 1 else 2, cex.axis = 0.8)
          graphics::axis(2, seq_len(nrow(mat)), rownames(mat), las = 2, cex.axis = 0.8)
          graphics::box()
          graphics::par(mar = c(8, 0, 3, 4))
          scale <- seq(limits[1], limits[2], length.out = length(colors))
          graphics::image(1, scale, matrix(scale, nrow = 1), col = colors, zlim = limits,
                          xlab = "", ylab = "", axes = FALSE)
          graphics::axis(4, las = 1, cex.axis = 0.8)
        }
      }
    }
  }, width = 9, height = 7, unicode = studio_plot_has_unicode(labels, lapply(components, dimnames)))
}
