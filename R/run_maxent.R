#' Fit a Maxent species distribution model
#'
#' @description
#' Fits a Maximum Entropy (Maxent) model using presence and background
#' environmental data. Uses `maxnet` if available, otherwise falls back to
#' `dismo::maxent`.
#'
#' @param presence A `data.frame` from [extract_presence()].
#' @param background A `data.frame` from [extract_background()].
#' @param features Character vector of Maxent feature classes to enable. Any
#'   subset of `"linear"`, `"quadratic"`, `"product"`, `"threshold"`, and
#'   `"hinge"`.
#' @param regularization Regularization multiplier (beta). Higher values
#'   produce smoother, less over-fitted models. Default is `1`.
#' @param ... Additional arguments forwarded to `maxnet::maxnet()` or
#'   `dismo::maxent()`.
#'
#' @return An `sdm_model` S3 object containing:
#'   - `model`: the fitted model object
#'   - `engine`: `"maxnet"` or `"dismo"`
#'   - `features`, `regularization`: settings used during fitting
#'   - `band_names`: character vector of predictor column names
#'   - `presence_scores`, `background_scores`: fitted cloglog values on
#'     training data (used by [binarize_habitat()] to derive a ROC threshold)
#'
#' @examples
#' \dontrun{
#' mod <- run_maxent(presence_df, background_df)
#' print(mod)
#' }
#'
#' @export
run_maxent <- function(presence,
                       background,
                       features       = c("linear", "quadratic", "hinge"),
                       regularization = 1,
                       ...) {
  band_names <- setdiff(names(presence), "presence")

  if (!all(band_names %in% names(background))) {
    stop(
      "'presence' and 'background' must share the same band columns.",
      call. = FALSE
    )
  }

  p_flag   <- c(rep(1L, nrow(presence)), rep(0L, nrow(background)))
  env_data <- rbind(
    presence[,   band_names, drop = FALSE],
    background[, band_names, drop = FALSE]
  )

  if (anyNA(env_data)) {
    n_before <- nrow(env_data)
    keep     <- stats::complete.cases(env_data)
    env_data <- env_data[keep, , drop = FALSE]
    p_flag   <- p_flag[keep]
    warning(
      sprintf("Removed %d row(s) with NA predictor values.", n_before - sum(keep)),
      call. = FALSE
    )
  }

  if (sum(p_flag) == 0L) {
    stop("No presence records remain after removing NAs.", call. = FALSE)
  }

  if (requireNamespace("maxnet", quietly = TRUE)) {
    fc_str <- paste(substr(features, 1L, 1L), collapse = "")
    fitted <- maxnet::maxnet(
      p       = p_flag,
      data    = env_data,
      f       = maxnet::maxnet.formula(p_flag, env_data, classes = fc_str),
      regmult = regularization,
      ...
    )
    engine <- "maxnet"
    preds  <- as.numeric(stats::predict(fitted, env_data, type = "cloglog"))

  } else if (requireNamespace("dismo", quietly = TRUE)) {
    message("'maxnet' not found — falling back to dismo::maxent.")
    pres_env <- env_data[p_flag == 1L, , drop = FALSE]
    bg_env   <- env_data[p_flag == 0L, , drop = FALSE]

    feat_args <- c(
      sprintf("betamultiplier=%g", regularization),
      sprintf("linear=%s",    tolower("linear"    %in% features)),
      sprintf("quadratic=%s", tolower("quadratic" %in% features)),
      sprintf("hinge=%s",     tolower("hinge"     %in% features)),
      sprintf("product=%s",   tolower("product"   %in% features)),
      sprintf("threshold=%s", tolower("threshold" %in% features))
    )
    fitted <- dismo::maxent(pres_env, bg_env, args = feat_args, ...)
    engine <- "dismo"
    preds  <- as.numeric(dismo::predict(fitted, env_data))

  } else {
    stop(
      "No Maxent engine is available. ",
      "Install 'maxnet' with: install.packages('maxnet')",
      call. = FALSE
    )
  }

  structure(
    list(
      model             = fitted,
      engine            = engine,
      features          = features,
      regularization    = regularization,
      band_names        = band_names,
      presence_scores   = preds[p_flag == 1L],
      background_scores = preds[p_flag == 0L]
    ),
    class = "sdm_model"
  )
}

#' @export
print.sdm_model <- function(x, ...) {
  cat("sdm_model\n")
  cat(sprintf("  Engine         : %s\n", x$engine))
  cat(sprintf("  Features       : %s\n", paste(x$features, collapse = ", ")))
  cat(sprintf("  Regularization : %.2f\n", x$regularization))
  cat(sprintf("  Predictors     : %s\n",   paste(x$band_names, collapse = ", ")))
  cat(sprintf(
    "  Training data  : %d presence, %d background\n",
    length(x$presence_scores), length(x$background_scores)
  ))
  invisible(x)
}
