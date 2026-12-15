test_that("score_citius_careernet_onnx forecasts next-race marks and PB breakthrough probability", {
  model_path <- .resolve_citius_onnx_path()
  skip_if_not(file.exists(model_path), "CitiusCareerNet ONNX model not cached locally")
  py_ok <- tryCatch({
    res <- system2("python", c("-c", shQuote("import onnxruntime, numpy, pandas")), stdout = TRUE, stderr = TRUE)
    is.null(attr(res, "status"))
  }, error = function(e) FALSE)
  skip_if_not(py_ok, "Python onnxruntime/numpy/pandas not available")

  meta <- jsonlite::fromJSON(sub("\\.onnx$", "_meta.json", model_path))
  first_key <- names(meta$z_stats)[1L]
  parts <- strsplit(first_key, "\\|")[[1L]]
  disc <- parts[1L]
  sx <- parts[2L]
  mu <- meta$z_stats[[first_key]]$mean
  sdv <- meta$z_stats[[first_key]]$std

  hist_df <- data.frame(
    athlete_id = rep("ATH_TEST_1", 5),
    discipline = rep(disc, 5),
    sex = rep(sx, 5),
    date = as.character(as.Date("2025-05-01") + c(0L, 14L, 28L, 42L, 56L)),
    adj_perf = c(mu - 0.3 * sdv, mu - 0.1 * sdv, mu + 0.1 * sdv, mu + 0.25 * sdv, NA_real_),
    indoor = c(0, 0, 0, 0, 0),
    alt_m = c(100, 100, 100, 100, 100),
    race_shock = c(0, 0, 0, 0, 0),
    place = c(4, 3, 2, 1, 1),
    stringsAsFactors = FALSE
  )

  scored <- score_citius_careernet_onnx(hist_df, model_path = model_path)
  expect_equal(nrow(scored), 5L)
  expect_true(is.na(scored$careernet_pred_adj_perf[1L]))
  expect_true(all(is.finite(scored$careernet_pred_adj_perf[2:5])))
  expect_true(all(scored$careernet_pb_prob[2:5] > 0 & scored$careernet_pb_prob[2:5] < 1))
})
