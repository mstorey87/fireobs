#' Build fire progression polygons from a series of Himawari hotspots
#'
#' @description
#' **Note** this function is a mixture of a previous function code and Claude code. The results from this have not been verified the polygons are merging correctly, or verified that the times are translated correctly.
#' The polygon times should be compared to hotspots from other sources to make sure that times are being captured correctly.
#'
#' Turns a time series of Himawari hotspot detections (e.g. from
#' \code{fire_hotspots_search_dea(..., sensors = "AHI")}) into fire progression polygons that accumulate over time:
#' \enumerate{
#'   \item the hotspots are placed on the \strong{pixel grid of the Himawari images}: the 2 km thermal (band 7) pixels,
#'     a regular grid in the satellite's geostationary projection with pixel edges at multiples of
#'     \code{pixel_size_m} (the same grid as the band 7 GeoTIFFs from \code{fire_himawari_download()}). On the ground
#'     each pixel is a slightly slanted shape whose size depends on where it is (about 2.1 x 3.0 km over Bass Strait,
#'     smaller further north). A pixel is \strong{burning if a hotspot falls in it}. WFABBA and BRIGHT AHI give their
#'     hotspots at the pixel centres; SRSS / Landgate AHI give points on their own 0.02 degree lon/lat grid, which are
#'     assigned to whichever image pixel they fall in;
#'   \item each pixel is counted once, at the first time a hotspot fell in it;
#'   \item at each time step (\code{time_step}), all pixels that have had a hotspot up to that time are merged into one
#'     polygon (pixels side by side or corner to corner join up), so each step has the area burning or burnt so far
#'     (\code{cumulative}), which can only grow. The part that is new since the previous step is returned as well
#'     (\code{new}).
#' }
#'
#' Because it is built from 2 km pixels, the progression is blocky and overestimates the true burnt area: treat it as
#' the area detected by Himawari. A pixel with only one hotspot is still included. If the hotspots mix algorithms,
#' their pixels are merged together, so it is usually best to use one algorithm
#' (e.g. \code{fire_hotspots_search_dea(..., algorithms = "BRIGHT AHI")}). The grid is the Himawari grid, so the
#' function is meant for Himawari (AHI) hotspots, not other sensors.
#'
#' @param hotspots An `sf` POINT object of Himawari hotspots, e.g. from \code{fire_hotspots_search_dea()}. Any CRS.
#' @param time_col Name of the POSIXct column with the detection time. Default `"datetimeutc"`.
#' @param time_step Time between progression steps, as accepted by \code{seq()} and
#'   \code{lubridate::floor_date()}, e.g. `"1 hour"` (default), `"10 mins"`, `"6 hours"`, `"1 day"`.
#'   Steps follow local time at the fire, so `"1 day"` steps fall on local midnight. Each step has the area
#'   detected up to (and including) its time.
#' @param pixel_size_m Size of the Himawari image pixels, in metres on the satellite's geostationary grid.
#'   Default 2000, the band 7 thermal pixels the hotspots are detected from.
#' @param clip_to Optional `sf`/`sfc` polygon (e.g. your search box). The progression is clipped to it, so the area is
#'   the area inside it, and pixels outside it are not counted.
#' @param dest_file Optional path to a GeoPackage (`.gpkg`) to save the result, with layers
#'   `progression_cumulative` and `progression_new`. An existing file is replaced.
#'
#' @return A list of two `sf` objects in EPSG:4326 (one row per time step), or `NULL` (invisibly, with a message)
#'   if there are no hotspots:
#'   \describe{
#'     \item{cumulative}{The area detected up to each step: `datetimeutc`, `datetimelocal`, `n_cells`
#'       (number of burning pixels so far), `area_km2` and `area_ha`.}
#'     \item{new}{The part added since the previous step: `datetimeutc`, `datetimelocal`, `n_cells_added`,
#'       `area_km2` and `area_ha`. Steps that added nothing are left out.}
#'   }
#'   Use `sf::st_cast(result$cumulative, "POLYGON")` to get each separate fire area as its own row.
#'   Areas are calculated in Australian Albers (EPSG:3577).
#' @export
#'
#' @examples
#' \dontrun{
#' library(sf)
#' bbox <- st_as_sfc(st_bbox(c(xmin = 149.5, ymin = -36.0, xmax = 151.0, ymax = -33.0), crs = 4326))
#'
#' # Himawari hotspots from one algorithm
#' hs <- fire_hotspots_search_dea(bbox, "2019-12-30", "2019-12-31", sensors = "AHI", algorithms = "SRSS AHI")
#'
#' # hourly progression, clipped to the search box and saved
#' prog <- fire_hotspots_progression(hs, time_step = "1 hour", clip_to = bbox,
#'                                   dest_file = "C:/temp/progression.gpkg")
#'
#' plot(prog$cumulative$datetimelocal, prog$cumulative$area_ha, type = "l",
#'      xlab = "Local time", ylab = "Area detected (ha)")
#' plot(st_geometry(prog$cumulative[nrow(prog$cumulative), ]))
#' }
fire_hotspots_progression <- function(hotspots,
                                      time_col = "datetimeutc",
                                      time_step = "1 hour",
                                      pixel_size_m = 2000,
                                      clip_to = NULL,
                                      dest_file = NULL) {

  # ---- check inputs ----
  if (is.null(hotspots) || nrow(hotspots) == 0) {
    message("No hotspots, so there is no progression to build.")
    return(invisible(NULL))
  }
  checkmate::assert_class(hotspots, "sf")
  if (is.na(sf::st_crs(hotspots))) stop("hotspots has no CRS", call. = FALSE)
  if (!all(sf::st_geometry_type(hotspots) == "POINT")) stop("hotspots must be POINT geometries", call. = FALSE)
  checkmate::assert_string(time_col)
  if (!time_col %in% names(hotspots)) stop("Column '", time_col, "' not found in hotspots", call. = FALSE)
  checkmate::assert_posixct(hotspots[[time_col]], .var.name = time_col)
  checkmate::assert_string(time_step)
  checkmate::assert_number(pixel_size_m, lower = 1, finite = TRUE)
  if (!is.null(clip_to)) {
    checkmate::assert_multi_class(clip_to, c("sf", "sfc"))
    if (is.na(sf::st_crs(clip_to))) stop("clip_to has no CRS", call. = FALSE)
  }
  checkmate::assert_string(dest_file, null.ok = TRUE)

  # local time zone, for the datetimelocal column and the time steps
  my_tz <- fire_get_timezone(hotspots)
  if (is.na(my_tz)) stop("Could not determine a time zone for the hotspots", call. = FALSE)

  # ---- the Himawari image pixel grid ----
  # The 2 km thermal (band 7) pixels, which the hotspots are detected from, are a regular grid in the satellite's own
  # projection with pixel edges at multiples of 2000 m (the same grid as the band 7 GeoTIFFs)
  geos_crs <- "+proj=geos +lon_0=140.7 +h=35785863 +x_0=0 +y_0=0 +a=6378137 +b=6356752.3 +units=m +no_defs"
  hs_xy <- sf::st_coordinates(sf::st_transform(hotspots, geos_crs))

  # the pixel each hotspot falls in -> one row per burning pixel, stamped with the first time it was hit
  cells <- data.frame(time_utc = lubridate::with_tz(hotspots[[time_col]], "UTC"),
                      col = floor(hs_xy[, 1] / pixel_size_m),
                      row = floor(hs_xy[, 2] / pixel_size_m))
  cells <- cells[!is.na(cells$time_utc) & !is.na(cells$col) & !is.na(cells$row), ]
  cells <- cells[order(cells$time_utc), ]
  cells <- cells[!duplicated(cells[c("col", "row")]), ]

  # the square of each burning pixel (1 m bigger all round, so pixels that only touch at a corner still join up)
  pixel_centres <- sf::st_as_sf(data.frame(x = (cells$col + 0.5) * pixel_size_m,
                                           y = (cells$row + 0.5) * pixel_size_m),
                                coords = c("x", "y"), crs = geos_crs)
  pixels <- sf::st_buffer(sf::st_geometry(pixel_centres), dist = pixel_size_m / 2 + 1, endCapStyle = "SQUARE")

  # the clipping to clip_to is done in plain lon/lat (planar)
  s2_old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_old)), add = TRUE)

  # with clip_to, keep only the pixels that overlap it
  clip_geom <- NULL
  if (!is.null(clip_to)) {
    clip_geom <- suppressMessages(sf::st_union(sf::st_geometry(sf::st_transform(clip_to, 4326))))
    keep <- lengths(suppressMessages(sf::st_intersects(sf::st_transform(pixels, 4326), clip_geom))) > 0
    cells <- cells[keep, ]
    pixels <- pixels[keep]
    if (nrow(cells) == 0) {
      message("None of the hotspots fall inside clip_to, so there is no progression to build.")
      return(invisible(NULL))
    }
  }

  # ---- time steps, in local time (so e.g. "1 day" steps fall on local midnight), from the step containing
  # the first hotspot to the step containing the last ----
  step_times <- seq(lubridate::floor_date(lubridate::with_tz(min(cells$time_utc), my_tz), time_step),
                    lubridate::ceiling_date(lubridate::with_tz(max(cells$time_utc), my_tz), time_step,
                                            change_on_boundary = FALSE),
                    by = time_step)
  step_times <- lubridate::with_tz(step_times, "UTC")

  # ---- merge the burning pixels, step by step ----
  # the unions are done on the satellite grid; the result is then turned into lon/lat (and clipped)
  prev_geom <- NULL      # all burning pixels so far, merged (satellite projection)
  geom_ll <- NULL        # the same in lon/lat (clipped)
  prev_t <- step_times[1] - 1
  n_so_far <- 0
  cum_rows <- list()
  new_rows <- list()

  for (k in seq_along(step_times)) {
    # the pixels first hit since the previous step
    added <- which(cells$time_utc > prev_t & cells$time_utc <= step_times[k])
    prev_t <- step_times[k]
    if (length(added) == 0 && is.null(prev_geom)) next      # nothing seen yet
    n_so_far <- n_so_far + length(added)
    step_utc <- step_times[k]

    if (length(added) > 0) {
      geom <- if (is.null(prev_geom)) sf::st_union(pixels[added]) else sf::st_union(c(prev_geom, pixels[added]))
      geom <- sf::st_make_valid(geom)
      geom_ll <- suppressMessages(sf::st_make_valid(sf::st_transform(geom, 4326)))
      if (!is.null(clip_geom)) geom_ll <- suppressMessages(suppressWarnings(sf::st_intersection(geom_ll, clip_geom)))

      # the part that is new since the previous step (everything, for the first step with hotspots)
      new_geom <- if (is.null(prev_geom)) geom else sf::st_difference(geom, prev_geom)
      if (length(new_geom) > 0 && !all(sf::st_is_empty(new_geom))) {
        new_ll <- suppressMessages(sf::st_make_valid(sf::st_transform(new_geom, 4326)))
        if (!is.null(clip_geom)) new_ll <- suppressMessages(suppressWarnings(sf::st_intersection(new_ll, clip_geom)))
        if (length(new_ll) > 0 && !all(sf::st_is_empty(new_ll))) {
          new_rows[[length(new_rows) + 1]] <- sf::st_sf(datetimeutc = step_utc,
                                                        datetimelocal = lubridate::with_tz(step_utc, my_tz),
                                                        n_cells_added = length(added),
                                                        geometry = new_ll)
        }
      }
      prev_geom <- geom
    }

    cum_rows[[length(cum_rows) + 1]] <- sf::st_sf(datetimeutc = step_utc,
                                                  datetimelocal = lubridate::with_tz(step_utc, my_tz),
                                                  n_cells = n_so_far, geometry = geom_ll)
  }

  # ---- combine and add areas (Australian Albers, EPSG:3577) ----
  prog_cumulative <- do.call(rbind, cum_rows)
  prog_cumulative$area_km2 <- round(as.numeric(sf::st_area(sf::st_transform(prog_cumulative, 3577))) / 1e6, 2)
  prog_cumulative$area_ha <- round(prog_cumulative$area_km2 * 100)

  prog_new <- NULL
  if (length(new_rows) > 0) {
    prog_new <- do.call(rbind, new_rows)
    prog_new$area_km2 <- round(as.numeric(sf::st_area(sf::st_transform(prog_new, 3577))) / 1e6, 2)
    prog_new$area_ha <- round(prog_new$area_km2 * 100)
  }

  message(sprintf("Progression: %d time steps of %s, %d burning Himawari pixels, final area %s ha",
                  nrow(prog_cumulative), time_step, n_so_far,
                  format(max(prog_cumulative$area_ha), big.mark = ",")))

  # ---- save ----
  if (!is.null(dest_file)) {
    if (!dir.exists(dirname(dest_file))) stop("The folder for dest_file does not exist: ", dirname(dest_file), call. = FALSE)
    sf::st_write(prog_cumulative, dest_file, layer = "progression_cumulative", delete_dsn = TRUE, quiet = TRUE)
    if (!is.null(prog_new)) sf::st_write(prog_new, dest_file, layer = "progression_new", quiet = TRUE)
    message("Saved ", dest_file)
  }

  return(list(cumulative = prog_cumulative, new = prog_new))
}
