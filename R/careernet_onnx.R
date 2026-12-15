#' Forecast Next-Race Athletics Performance & PB Breakthrough With CitiusCareerNet (ONNX)
#'
#' Scores irregular-time athlete career trajectories using the exported 4-layer
#' \code{CitiusCareerNet v1} causal Transformer (\code{citius_careernet_v1.onnx})
#' via Python \code{onnxruntime} (zero PyTorch or \code{reticulate} dependency).
#' On frozen 2025-26 athletics (\code{647,487} races across 12 Olympic events),
#' \code{CitiusCareerNet} achieved \code{0.40580} standardized \code{adj_perf}
#' RMSE solo vs \code{0.41068} for tuned LightGBM (\code{0.40490} 50/50 blend)
#' and \code{0.7903} ROC-AUC on Personal Best breakthroughs.
#'
#' @param history Data frame / \code{data.table} of athlete career marks with
#'   columns \code{athlete_id}, \code{discipline}, \code{sex} (\code{"M"} or
#'   \code{"W"}), \code{date}, \code{adj_perf}, and optionally \code{indoor},
#'   \code{alt_m}, \code{race_shock}, \code{place}. To forecast an upcoming
#'   unobserved race, append a row for the target meet with \code{adj_perf = NA}.
#' @param model_path Path to \code{citius_careernet_v1.onnx}. Defaults to
#'   \code{Sys.getenv("CITIUS_ONNX_MODEL_PATH")} or the standard local model cache.
#' @param meta_path Path to \code{citius_careernet_v1_meta.json}. Defaults to
#'   \code{sub("\\.onnx$", "_meta.json", model_path)}.
#' @param python Python executable with \code{onnxruntime}, \code{numpy}, and
#'   \code{pandas} installed (default \code{"python"}).
#'
#' @return A \code{data.table} aligned row-for-row with \code{history} containing
#'   \code{careernet_pred_z}, \code{careernet_pred_adj_perf}, and
#'   \code{careernet_pb_prob} (\code{NA} on each athlete-discipline's first mark).
#' @export
score_citius_careernet_onnx <- function(history,
                                        model_path = NULL,
                                        meta_path = NULL,
                                        python = "python") {
  model_path <- .resolve_citius_onnx_path(model_path)
  if (is.null(meta_path)) {
    meta_path <- sub("\\.onnx$", "_meta.json", model_path)
  }
  if (!file.exists(model_path)) {
    cli::cli_abort("CitiusCareerNet ONNX model not found: {.path {model_path}}")
  }
  if (!file.exists(meta_path)) {
    cli::cli_abort("CitiusCareerNet metadata JSON not found: {.path {meta_path}}")
  }

  script <- system.file("python", "citius_careernet_onnx.py", package = "citius")
  if (!nzchar(script) || !file.exists(script)) {
    script <- file.path("inst", "python", "citius_careernet_onnx.py")
  }
  if (!file.exists(script)) {
    cli::cli_abort("Cannot locate {.file inst/python/citius_careernet_onnx.py}.")
  }

  in_csv <- tempfile(pattern = "citius_onnx_in_", fileext = ".csv")
  out_csv <- tempfile(pattern = "citius_onnx_out_", fileext = ".csv")
  on.exit(unlink(c(in_csv, out_csv), force = TRUE), add = TRUE)

  data.table::fwrite(data.table::as.data.table(history), in_csv)
  args <- c(
    shQuote(script),
    "--input", shQuote(in_csv),
    "--output", shQuote(out_csv),
    "--model", shQuote(model_path),
    "--meta", shQuote(meta_path)
  )
  out_msg <- system2(python, args = args, stdout = TRUE, stderr = TRUE)
  status <- attr(out_msg, "status")
  if (!is.null(status) && status != 0L) {
    err_txt <- paste(utils::tail(out_msg, 10), collapse = "\n")
    cli::cli_abort(c(
      "CitiusCareerNet ONNX scorer failed (exit {status}).",
      "{err_txt}"
    ))
  }
  data.table::fread(out_csv)
}

#' @keywords internal
.resolve_citius_onnx_path <- function(model_path = NULL) {
  if (!is.null(model_path) && nzchar(model_path)) return(model_path)
  env_p <- Sys.getenv("CITIUS_ONNX_MODEL_PATH", unset = "")
  if (nzchar(env_p)) return(env_p)
  candidates <- c(
    file.path("..", "citiusmodels", "onnx", "citius_careernet_v1.onnx"),
    file.path("C:/dev/citiusverse/citiusmodels/onnx/citius_careernet_v1.onnx"),
    file.path("C:/dev/impactverse/data-raw/wave9-transformers/onnx/citius_careernet_v1.onnx")
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) > 0L) return(hit[1L])
  candidates[1L]
}
