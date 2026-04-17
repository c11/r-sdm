#' Fit a GLM linking presence/pseudo-absence to landscape metrics
#'
#' @description
#' Fits a binomial generalized linear model (GLM) with landscape context
#' metrics as predictors of species presence or absence.
#'
#' @param occurrences An `sf` POINT data frame of presence locations, or the
#'   `data.frame` returned by [extract_presence()] (which has a `presence`
#'   column). Row indices must align with `point_id` values in
#'   `landscape_metrics`.
#' @param background A `data.frame` from [extract_background()] used as
#'   pseudo-absences. Background points are included in the GLM with a
#'   `presence = 0` response but without landscape metric values (i.e. they
#'   contribute to the intercept via the response, not as metric predictors).
#' @param landscape_metrics A `data.frame` from [calc_landscape_metrics()]
#'   with columns `point_id`, `radius`, and one column per metric.
#' @param formula A `formula` object for the GLM. The response must be named
#'   `presence`. `NULL` (default) uses:
#'   `presence ~ patch_size * habitat_amount + patch_number + edge_density`,
#'   dropping any terms whose columns are absent.
#' @param radius Single numeric radius to subset `landscape_metrics` before
#'   fitting. `NULL` uses all rows (appropriate when only one radius was
#'   computed).
#' @param family GLM family object. Defaults to `binomial(link = "logit")`.
#' @param ... Additional arguments passed to [stats::glm()].
#'
#' @return An `sdm_landscape_glm` list with elements:
#'   - `model`: the fitted `glm` object
#'   - `formula`: the formula used
#'   - `radius`: the radius value(s) used
#'   - `data`: the `data.frame` passed to `glm()`
#'
#' @examples
#' \dontrun{
#' glm_result <- run_landscape_glm(occ_points, bg_df, lm_df, radius = 1000)
#' summary(glm_result$model)
#' }
#'
#' @export
run_landscape_glm <- function(occurrences,
                              background,
                              landscape_metrics,
                              formula  = NULL,
                              radius   = NULL,
                              family   = stats::binomial(link = "logit"),
                              ...) {
  # ── build presence rows ───────────────────────────────────────────────────
  if (inherits(occurrences, "sf")) {
    pres_df <- data.frame(point_id = seq_len(nrow(occurrences)), presence = 1L)
  } else if (is.data.frame(occurrences) && "presence" %in% names(occurrences)) {
    pres_df <- data.frame(
      point_id = seq_len(nrow(occurrences)),
      presence = occurrences$presence
    )
  } else {
    stop(
      "'occurrences' must be an sf object or a data frame with a 'presence' column.",
      call. = FALSE
    )
  }

  # ── filter landscape metrics to a single radius ───────────────────────────
  lm <- landscape_metrics
  if (!is.null(radius)) {
    lm <- lm[lm$radius == radius, , drop = FALSE]
    if (nrow(lm) == 0L) {
      stop(
        sprintf("No rows in 'landscape_metrics' with radius = %g.", radius),
        call. = FALSE
      )
    }
  }
  metric_cols <- setdiff(names(lm), c("point_id", "radius"))

  # ── join presence rows with their landscape metrics ───────────────────────
  pres_lm <- merge(pres_df, lm[, c("point_id", metric_cols), drop = FALSE],
                   by = "point_id", all.x = TRUE)

  # ── background rows (pseudo-absences; metrics set to NA then omitted) ─────
  bg_df            <- background[, character(0), drop = FALSE]
  bg_df$presence   <- 0L
  for (mc in metric_cols) bg_df[[mc]] <- NA_real_

  fit_data <- rbind(
    pres_lm[, c("presence", metric_cols), drop = FALSE],
    bg_df[,   c("presence", metric_cols), drop = FALSE]
  )
  fit_data <- stats::na.omit(fit_data)

  if (nrow(fit_data) == 0L) {
    stop("No complete cases remain after joining presence and landscape metrics.",
         call. = FALSE)
  }

  # ── construct default formula if needed ──────────────────────────────────
  if (is.null(formula)) {
    avail <- intersect(
      metric_cols,
      c("patch_size", "habitat_amount", "patch_number", "edge_density")
    )
    if (length(avail) == 0L) {
      stop("No recognised metric columns found in 'landscape_metrics'.", call. = FALSE)
    }
    rhs <- if (all(c("patch_size", "habitat_amount") %in% avail)) {
      others <- setdiff(avail, c("patch_size", "habitat_amount"))
      paste(c("patch_size * habitat_amount", others), collapse = " + ")
    } else {
      paste(avail, collapse = " + ")
    }
    formula <- stats::as.formula(paste("presence ~", rhs))
  }

  fitted_glm <- stats::glm(formula, data = fit_data, family = family, ...)

  structure(
    list(
      model   = fitted_glm,
      formula = formula,
      radius  = radius %||% unique(landscape_metrics$radius),
      data    = fit_data
    ),
    class = "sdm_landscape_glm"
  )
}

#' @export
print.sdm_landscape_glm <- function(x, ...) {
  cat("sdm_landscape_glm\n")
  cat(sprintf("  Formula : %s\n", deparse(x$formula)))
  cat(sprintf("  Radius  : %s\n", paste(x$radius, collapse = ", ")))
  cat(sprintf(
    "  n       : %d  (presence = %d, absence = %d)\n",
    nrow(x$data),
    sum(x$data$presence == 1L),
    sum(x$data$presence == 0L)
  ))
  invisible(x)
}
