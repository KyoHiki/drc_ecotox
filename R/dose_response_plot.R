# Use the fitted drc objects for both observations and predictions: no refitting
# or changes to the response normalization are made by the plotting controls.
ecotox_plot_data <- function(fit, test_type, show_ci = TRUE, level = 0.95) {
  labels <- switch(test_type,
    TG201 = "Growth rate (/d)", TG221 = "Growth rate (/d)",
    TG202 = c("24 h", "48 h"), TG235 = c("24 h", "48 h"),
    TG203 = c("24 h", "48 h", "72 h", "96 h"),
    TG236 = c("24 h", "48 h", "72 h", "96 h"),
    TG218 = c("Mortality", "Emergence ratio", "Development rate"),
    TG249 = c("alamarBlue", "CFDA-AM", "Neutral Red"),
    cerio = c("Survival rate", "Number of neonates"),
    stop("Unsupported test type"))
  models <- if (inherits(fit, "drc")) list(fit) else fit
  stopifnot(length(models) == length(labels))
  observations <- predictions <- vector("list", length(models))
  notes <- character()
  for (i in seq_along(models)) {
    model <- models[[i]]
    x <- as.numeric(model$dataList$dose)
    y <- as.numeric(model$dataList$origResp)
    keep <- is.finite(x) & is.finite(y) & x >= 0
    observations[[i]] <- data.frame(concentration = x[keep], response = y[keep], series = labels[i])
    positive <- x[keep & x > 0]
    if (!length(positive)) stop("At least one positive concentration is required.")
    grid <- sort(unique(c(exp(seq(log(min(positive)), log(max(positive)), length.out = 300)), positive)))
    newdata <- data.frame(CONC = grid)
    estimate <- as.numeric(stats::predict(model, newdata = newdata))
    lower <- upper <- rep(NA_real_, length(grid))
    if (show_ci) {
      ci <- tryCatch(stats::predict(model, newdata = newdata,
        interval = "confidence", level = level), error = function(e) NULL)
      if (!is.null(ci) && is.matrix(ci) && ncol(ci) == 3L) {
        lower <- ci[, 2]
        upper <- ci[, 3]
      }
      if (any(!is.finite(lower) | !is.finite(upper))) {
        notes <- c(notes, paste("Confidence interval unavailable at some/all concentrations:", labels[i]))
      }
    }
    predictions[[i]] <- data.frame(concentration = grid, response = estimate,
      lower = lower, upper = upper, series = labels[i])
  }
  observations <- do.call(rbind, observations)
  predictions <- do.call(rbind, predictions)
  observations$series <- factor(observations$series, levels = labels)
  predictions$series <- factor(predictions$series, levels = labels)
  list(observations = observations, predictions = predictions, notes = notes,
    test_type = test_type, level = level)
}

ecotox_ggplot <- function(data, unit = "mg/L", text_size = 14,
                          point_size = 2.5, line_width = 0.8,
                          show_ci = TRUE, ci_alpha = 0.2,
                          show_points = TRUE, log_x = TRUE,
                          legend_position = "bottom") {
  obs <- data$observations
  pred <- data$predictions
  positive <- obs$concentration[obs$concentration > 0]
  control_position <- min(positive) / 10
  has_control <- any(obs$concentration == 0)
  # Only the display coordinate is shifted. Controls stay at zero in the fit.
  obs$x <- if (log_x) ifelse(obs$concentration == 0, control_position, obs$concentration) else obs$concentration
  pred$x <- pred$concentration
  p <- ggplot2::ggplot()
  if (show_ci) {
    valid <- is.finite(pred$lower) & is.finite(pred$upper)
    p <- p + ggplot2::geom_ribbon(data = pred[valid, ],
      ggplot2::aes(x = x, ymin = lower, ymax = upper, fill = series, group = series),
      alpha = ci_alpha, colour = NA, show.legend = FALSE)
  }
  p <- p + ggplot2::geom_line(data = pred,
    ggplot2::aes(x = x, y = response, colour = series, linetype = series), linewidth = line_width)
  if (show_points) p <- p + ggplot2::geom_point(data = obs,
    ggplot2::aes(x = x, y = response, colour = series, shape = series), size = point_size)
  caption <- character()
  if (log_x) {
    ticks <- scales::log_breaks()(range(positive))
    ticks <- ticks[ticks >= min(positive) & ticks <= max(positive)]
    if (!length(ticks)) ticks <- sort(unique(positive))
    breaks <- c(if (has_control) control_position, ticks)
    tick_labels <- c(if (has_control) "0 (control)", scales::label_number()(ticks))
    p <- p + ggplot2::scale_x_log10(breaks = breaks, labels = tick_labels)
    if (has_control) caption <- c(caption,
      "Control (0) displayed one decade below the lowest positive concentration.")
  }
  if (show_ci) caption <- c(caption, sprintf("Shading: %.0f%% pointwise confidence interval for the fitted mean.", 100 * data$level), data$notes)
  ylab <- switch(data$test_type, TG201 = "Growth rate (/d)", TG221 = "Growth rate (/d)",
    TG202 = "Immobility", TG235 = "Immobility", TG249 = "Cell viability",
    TG218 = "Response", cerio = "Response", "Mortality")
  palette <- c("#0072B2", "#009E73", "#D55E00", "#CC79A7")
  p <- p + ggplot2::scale_colour_manual(values = palette) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(x = paste0("Concentration (", unit, ")"), y = ylab,
      colour = NULL, fill = NULL, shape = NULL, linetype = NULL,
      caption = paste(unlist(lapply(caption, strwrap, width = 90)), collapse = "\n")) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(legend.position = legend_position,
      plot.caption = ggplot2::element_text(size = text_size * 0.7, hjust = 0))
  if (data$test_type %in% c("TG218", "cerio")) {
    p <- p + ggplot2::facet_wrap(~series, ncol = 1, scales = "free_y") +
      ggplot2::theme(legend.position = "none")
  } else if (nlevels(obs$series) == 1) {
    p <- p + ggplot2::theme(legend.position = "none")
  }
  p
}
