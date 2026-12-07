#' Build fire progression polygons from a series of hotspots
#'
#' @description
#' Turns a time series of hotspot detections (e.g. Himawari hotspots from
#' \code{\link{fire_hotspots_search_dea}()}) into fire progression polygons that accumulate over time:
#' \enumerate{
#'   \item every hotspot is turned into a square cell (\code{cell_size_deg}) centred on its position. The default,
#'     0.024 degrees (about 2.2 x 2.7 km), is the size of a Himawari pixel over south-eastern Australia and slightly
#'     bigger than the spacing between pixels, so neighbouring pixels always join up, whichever algorithm made them;
#'   \item each position is counted once, at the first time it was seen;
#'   \item at each time step (\code{time_step}), all cells seen up to that time are merged into one polygon, so each
#'     step has the area burning or burnt so far (\code{cumulative}), which can only grow. The part that is new since
#'     the previous step is returned as well (\code{new}).
#' }
#'
#' Because it is built from coarse pixels, the progression is blocky and overestimates the true burnt area: treat it
#' as the area detected by the satellite. A position seen only once is still included. If the hotspots mix
#' algorithms or satellites, their cells are merged together, so it is usually best to use one algorithm
#' (e.g. \code{fire_hotspots_search_dea(..., algorithms = "BRIGHT AHI")}).
#'
#' @param hotspots An `sf` POINT object of hotspots, e.g. from \code{fire_hotspots_search_dea()} or
#'   \code{fire_hotspots_search()}. Any CRS.
#' @param time_col Name of the POSIXct column with the detection time. Default `"datetimeutc"`.
#' @param time_step Time between progression steps, as accepted by \code{seq()} and
#'   \code{lubridate::floor_date()}, e.g. `"1 hour"` (default), `"10 mins"`, `"6 hours"`, `"1 day"`.
#'   Steps follow local time at the fire, so `"1 day"` steps fall on local midnight.
#' @param cell_size_deg Width of the square cell made around each hotspot, in degrees. Default 0.024 (Himawari).
#'   Use a smaller value for finer sensors, e.g. about 0.004 for VIIRS 375 m.
#' @param clip_to Optional `sf`/`sfc` polygon (e.g. your search box). The progression is clipped to it, so the area is
#'   the area inside it.
#' @param dest_file Optional path to a GeoPackage (`.gpkg`) to save the result, with layers
#'   `progression_cumulative` and `progression_new`. An existing file is replaced.
#'
#' @return A list of two `sf` objects in EPSG:4326 (one row per time step), or `NULL` (invisibly, with a message)
#'   if there are no hotspots:
#'   \describe{
#'     \item{cumulative}{The area detected up to each step: `datetimeutc`, `datetimelocal`, `n_cells`
#'       (number of hotspot positions so far), `area_km2` and `area_ha`.}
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
                                      cell_size_deg = 0.024,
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
  checkmate::assert_number(cell_size_deg, lower = 0, finite = TRUE)
  if (cell_size_deg == 0) stop("cell_size_deg must be greater than 0", call. = FALSE)
  if (!is.null(clip_to)) {
    checkmate::assert_multi_class(clip_to, c("sf", "sfc"))
    if (is.na(sf::st_crs(clip_to))) stop("clip_to has no CRS", call. = FALSE)
  }
  checkmate::assert_string(dest_file, null.ok = TRUE)

  # local time zone, for the datetimelocal column
  my_tz <- fire_get_timezone(hotspots)
  if (is.na(my_tz)) stop("Could not determine a time zone for the hotspots", call. = FALSE)

  # ---- one cell per distinct hotspot position, at the first time it was seen ----
  # (a position seen again later adds nothing new to the accumulated area)
  hs_xy <- sf::st_coordinates(sf::st_transform(hotspots, 4326))
  cells <- data.frame(time_utc = lubridate::with_tz(hotspots[[time_col]], "UTC"), lon = hs_xy[, 1], lat = hs_xy[, 2])
  cells <- cells[!is.na(cells$time_utc), ]
  cells <- cells[order(cells$time_utc), ]
  cells <- cells[!duplicated(round(cells[c("lon", "lat")], 3)), ]

  half <- cell_size_deg / 2

  # the squares and unions are done in plain lon/lat (planar), so the cell size is in degrees
  s2_old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_old)), add = TRUE)

  # with clip_to, keep only the positions whose cell overlaps it
  clip_geom <- NULL
  if (!is.null(clip_to)) {
    # (suppressMessages: sf notes that lon/lat is treated as planar and distances as degrees, which is intended)
    clip_geom <- suppressMessages(sf::st_union(sf::st_geometry(sf::st_transform(clip_to, 4326))))
    cell_squares <- suppressMessages(suppressWarnings(
      sf::st_buffer(sf::st_geometry(sf::st_as_sf(cells, coords = c("lon", "lat"), crs = 4326)), dist = half, endCapStyle = "SQUARE")))
    cells <- cells[lengths(suppressMessages(sf::st_intersects(cell_squares, clip_geom))) > 0, ]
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

  prev_geom <- NULL
  prev_t <- step_times[1] - 1
  n_so_far <- 0
  cum_rows <- list()
  new_rows <- list()

  for (k in seq_along(step_times)) {
    # the hotspot positions first seen since the previous step
    added <- cells[cells$time_utc > prev_t & cells$time_utc <= step_times[k], ]
    prev_t <- step_times[k]
    if (nrow(added) == 0 && is.null(prev_geom)) next      # nothing seen yet
    n_so_far <- n_so_far + nrow(added)

    geom <- prev_geom
    if (nrow(added) > 0) {
      # a square around each new position, merged (overlapping squares become one polygon) and clipped
      # (suppressMessages: sf notes that lon/lat is treated as planar and distances as degrees, which is intended)
      added_pts <- sf::st_geometry(sf::st_as_sf(added, coords = c("lon", "lat"), crs = 4326))
      added_geom <- suppressMessages(suppressWarnings(
        sf::st_union(sf::st_buffer(added_pts, dist = half, endCapStyle = "SQUARE"))))
      if (!is.null(clip_geom)) added_geom <- suppressMessages(suppressWarnings(sf::st_intersection(added_geom, clip_geom)))
      geom <- if (is.null(prev_geom)) added_geom else suppressMessages(sf::st_union(c(prev_geom, added_geom)))
      geom <- suppressMessages(sf::st_make_valid(geom))
    }

    step_utc <- step_times[k]
    cum_rows[[length(cum_rows) + 1]] <- sf::st_sf(datetimeutc = step_utc,
                                                  datetimelocal = lubridate::with_tz(step_utc, my_tz),
                                                  n_cells = n_so_far, geometry = geom)

    # the part that is new since the previous step (everything, for the first step with hotspots)
    if (nrow(added) > 0) {
      new_geom <- if (is.null(prev_geom)) geom else suppressMessages(sf::st_difference(geom, prev_geom))
      if (length(new_geom) > 0 && !all(sf::st_is_empty(new_geom))) {
        new_rows[[length(new_rows) + 1]] <- sf::st_sf(datetimeutc = step_utc,
                                                      datetimelocal = lubridate::with_tz(step_utc, my_tz),
                                                      n_cells_added = nrow(added),
                                                      geometry = suppressMessages(sf::st_make_valid(new_geom)))
      }
    }
    prev_geom <- geom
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

  message(sprintf("Progression: %d time steps of %s, %d hotspot positions, final area %s ha",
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
