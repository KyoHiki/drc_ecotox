# Run from the repository root: Rscript tests/plot-smoke.R
library(shiny)
source("ui.R")
source("server.R")
files <- c(TG201 = "AlgaeTG201", TG202 = "DaphniaTG202", TG203 = "FishTG203",
  TG218 = "ChironomusTG218", TG221 = "LemnaTG221", TG235 = "ChironomusTG235",
  TG236 = "FishEmbryoTG236", TG249 = "FishCellTG249", cerio = "Ceriodaphnia")
for (type in names(files)) {
  testServer(server, {
    settings <- list(test_type = type, conc_unit = "mg/L", chemical = "Example",
      ecx_TG201 = 50, test_method_TG201 = "Dunnett", format = "Word", plot_ci = TRUE,
      plot_ci_level = "0.95", plot_log_x = TRUE, plot_points = TRUE,
      model_TG201 = "ll2", model_TG202 = "ll2", model_TG203 = "ll2",
      model_TG218_mortality = "ll2", model_TG218_emergence = "ll2",
      model_TG218_development = "ll3", model_TG221 = "ll2", model_TG235 = "ll2",
      model_TG236 = "ll2", model_TG249 = "ll2", model_cerio_mortality = "ll2",
      model_cerio_reproduction = "ll3")
    path <- normalizePath(paste0("www/", files[[type]], "Data_sample.csv"))
    settings[[paste0("datafile_", type)]] <- list(datapath = path, name = basename(path), size = file.info(path)$size)
    do.call(session$setInputs, settings)
    session$setInputs(buttonRunStep1 = 1)
    fitted <- fitmodel()
    data <- plot_data()
    p <- dose_response_plot()
    stopifnot(inherits(p, "ggplot"), any(data$observations$concentration == 0))
    models <- if (inherits(fitted, "drc")) list(fitted) else fitted
    for (i in seq_along(models)) {
      rows <- data$predictions$series == levels(data$predictions$series)[i]
      expected <- predict(models[[i]], data.frame(CONC = data$predictions$concentration[rows]), interval = "confidence")
      stopifnot(isTRUE(all.equal(data$predictions$response[rows], as.numeric(expected[, 1]))),
        isTRUE(all.equal(data$predictions$lower[rows], as.numeric(expected[, 2]))))
    }
    ggplot2::ggplot_build(p)
    ggplot2::ggsave(tempfile(fileext = ".png"), p, width = 10, height = 8, dpi = 96)
    preview_dir <- Sys.getenv("ECOTOX_PREVIEW_DIR")
    if (nzchar(preview_dir)) ggplot2::ggsave(file.path(preview_dir, paste0(type, ".png")),
      p, width = 900/96, height = 700/96, dpi = 96)
    if (type == "TG201") {
      report_path <- output$DownloadReport
      stopifnot(file.exists(report_path), file.info(report_path)$size > 0)
    }
    session$setInputs(plot_ci = FALSE, plot_text_size = 20, plot_points = FALSE, plot_log_x = FALSE,
      plot_width = 1200, plot_height = 900)
    changed <- dose_response_plot()
    stopifnot(length(changed$layers) == 1L, changed$theme$text$size == 20,
      identical(plot_dimensions(), list(width = 1200, height = 900)), identical(fitmodel(), fitted))
    ggplot2::ggplot_build(changed)
    for (device in c("pdf", "svg")) ggplot2::ggsave(tempfile(fileext = paste0(".", device)),
      changed, device = if (device == "svg") grDevices::svg else grDevices::pdf,
      width = 10, height = 8)
    # Test type changes must not relabel an already fitted model.
    session$setInputs(test_type = "other")
    stopifnot(identical(plot_data()$test_type, type))
  })
  cat("PASS:", type, "\n")
}
cat("All nine test types passed.\n")
