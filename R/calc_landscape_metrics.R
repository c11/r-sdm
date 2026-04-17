#' Calculate landscape metrics around occurrence points
#'
#' @description
#' Computes patch- and landscape-level metrics within circular windows centred
#' on each occurrence point at one or more spatial scales, using the
#' `landscapemetrics` package.
#'
#' @param habitat A binary `SpatRaster` (1 = habitat, 0 = non-habitat)
#'   returned by [binarize_habitat()].
#' @param occurrences Presence locations in any format accepted by
#'   [extract_presence()].
#' @param radii Numeric vector of one or more window radii in the raster's map
#'   units (e.g. metres for a projected CRS).
#' @param metrics Character vector of metrics to compute. Any subset of:
#'   \describe{
#'     \item{`"patch_size"`}{Area (map units²) of the habitat patch
#'       containing each occurrence point. Points not inside a habitat patch
#'       receive `0`.}
#'     \item{`"patch_number"`}{Count of distinct habitat patches within the
#'       window.}
#'     \item{`"habitat_amount"`}{Proportion of the window covered by habitat
#'       (0–1).}
#'     \item{`"edge_density"`}{Total habitat/non-habitat edge length divided
#'       by window area (metres per hectare).}
#'   }
#'
#' @return A `data.frame` with columns `point_id`, `radius`, and one column
#'   per requested metric. One row per occurrence × radius combination.
#'
#' @details
#' Radii should be at least 3× the pixel resolution of `habitat` to produce
#' reliable patch counts and edge estimates.
#'
#' `landscapemetrics::sample_lsm()` is used for `patch_number`,
#' `habitat_amount`, and `edge_density`. Focal `patch_size` is computed via
#' `landscapemetrics::get_patches()` and a point-in-patch lookup.
#'
#' @examples
#' \dontrun{
#' lm_df <- calc_landscape_metrics(
#'   habitat, occ_points,
#'   radii   = c(500, 1000, 2000),
#'   metrics = c("patch_size", "habitat_amount", "edge_density")
#' )
#' head(lm_df)
#' }
#'
#' @export
calc_landscape_metrics <- function(habitat,
                                   occurrences,
                                   radii,
                                   metrics = c("patch_size", "patch_number",
                                               "habitat_amount", "edge_density")) {
  if (!requireNamespace("landscapemetrics", quietly = TRUE)) {
    stop(
      "Package 'landscapemetrics' is required. ",
      "Install it with: install.packages('landscapemetrics')",
      call. = FALSE
    )
  }
  if (!inherits(habitat, "SpatRaster")) {
    stop("'habitat' must be a binary SpatRaster from binarize_habitat().", call. = FALSE)
  }
  if (!is.numeric(radii) || any(radii <= 0)) {
    stop("'radii' must be a positive numeric vector.", call. = FALSE)
  }
  metrics <- match.arg(metrics, several.ok = TRUE)

  pts    <- .validate_occurrences(occurrences)
  pts    <- sf::st_transform(pts, sf::st_crs(terra::crs(habitat)))
  n_pts  <- nrow(pts)

  # Metrics addressable via sample_lsm
  lsm_what <- character(0)
  if ("patch_number"   %in% metrics) lsm_what <- c(lsm_what, "lsm_c_np")
  if ("habitat_amount" %in% metrics) lsm_what <- c(lsm_what, "lsm_c_pland")
  if ("edge_density"   %in% metrics) lsm_what <- c(lsm_what, "lsm_l_ed")

  results <- vector("list", length(radii))

  for (ri in seq_along(radii)) {
    r       <- radii[ri]
    out     <- data.frame(point_id = seq_len(n_pts), radius = r)

    # ── sample_lsm for non-focal metrics ─────────────────────────────────────
    if (length(lsm_what) > 0L) {
      sampled <- landscapemetrics::sample_lsm(
        landscape = habitat,
        y         = pts,
        shape     = "circle",
        size      = r,
        what      = lsm_what,
        progress  = FALSE
      )

      if ("patch_number" %in% metrics) {
        np <- sampled[sampled$metric == "np" & sampled$class == 1, ]
        out$patch_number <- np$value[match(seq_len(n_pts), np$plot_id)]
        out$patch_number[is.na(out$patch_number)] <- 0L
      }

      if ("habitat_amount" %in% metrics) {
        pl <- sampled[sampled$metric == "pland" & sampled$class == 1, ]
        out$habitat_amount <- pl$value[match(seq_len(n_pts), pl$plot_id)] / 100
        out$habitat_amount[is.na(out$habitat_amount)] <- 0
      }

      if ("edge_density" %in% metrics) {
        ed <- sampled[sampled$metric == "ed", ]
        out$edge_density <- ed$value[match(seq_len(n_pts), ed$plot_id)]
      }
    }

    # ── focal patch size (per-point via get_patches) ─────────────────────────
    if ("patch_size" %in% metrics) {
      cell_area    <- prod(terra::res(habitat))
      patch_sizes  <- vapply(seq_len(n_pts), function(i) {
        win        <- .window_mask(habitat, pts[i, ], r)
        pt_vect    <- terra::vect(pts[i, ])
        pt_class   <- as.integer(terra::extract(win, pt_vect, ID = FALSE)[1L, 1L])
        if (is.na(pt_class) || pt_class != 1L) return(0)
        patches    <- landscapemetrics::get_patches(win, class = 1L,
                                                    directions = 8L)[[1L]][[1L]]
        focal_id   <- as.integer(terra::extract(patches, pt_vect, ID = FALSE)[1L, 1L])
        if (is.na(focal_id)) return(0)
        sum(terra::values(patches) == focal_id, na.rm = TRUE) * cell_area
      }, numeric(1L))
      out$patch_size <- patch_sizes
    }

    results[[ri]] <- out
  }

  do.call(rbind, results)
}
