#' Search Digital Earth Australia (DEA) hotspots
#'
#' @description
#' Queries the public Digital Earth Australia / Geoscience Australia Hotspots web service
#' (a GeoServer WFS at \url{https://hotspots.dea.ga.gov.au}) for satellite fire detections inside a
#' bounding box and time window. No account or key is needed. The date, location and any sensor,
#' satellite, algorithm or product filters are applied by the server, so only the matching hotspots
#' are downloaded. Requests are made one day at a time.
#'
#' DEA collects detections from several sensors and processing algorithms, and which ones exist
#' depends on the date. Values seen in the service (case-sensitive, use them exactly as written):
#' \itemize{
#'   \item \code{sensors}: \code{"AHI"} (Himawari, every 10 minutes), \code{"VIIRS"}, \code{"MODIS"}, \code{"AVHRR"}.
#'   \item \code{satellites}: \code{"HIMAWARI-8"}, \code{"HIMAWARI-9"}, \code{"NOAA 20"}, \code{"NOAA 21"},
#'     \code{"SUOMI NPP"}, \code{"AQUA"}, \code{"TERRA"}, \code{"NOAA 19"}.
#'   \item \code{algorithms} (\code{process_algorithm}): e.g. \code{"WFABBA"}, \code{"SRSS AHI"}, \code{"BRIGHT AHI"},
#'     \code{"AFIMG"}, \code{"AFMOD"}, \code{"MOD14"}, \code{"SRSS AVHRR"}, \code{"Landgate MODIS daytime"},
#'     \code{"Landgate Nighttime VIIRS algorithm"} (older dates use "SRSS ..." names for the Landgate algorithms).
#'   \item \code{products}: groups of algorithms, e.g. \code{"AFIMG"}, \code{"AFMOD"}, \code{"MOD14"}, \code{"WFABBA"},
#'     \code{"BRIGHT AHI"}, \code{"LANDGATE AHI"}, \code{"LANDGATE VIIRS"}, \code{"LANDGATE MOD14"}, \code{"LANDGATE AVHRR"}.
#' }
#' Run once without filters to see what exists for your dates and area: a summary of the sensors,
#' satellites and algorithms found is printed.
#'
#' Notes:
#' \itemize{
#'   \item Algorithms report \code{confidence} on different scales (e.g. AFIMG uses 7/8/9, MOD14 0-100,
#'     the Landgate/SRSS and WFABBA algorithms always 50), so compare confidence only within one algorithm.
#'   \item For Himawari (AHI), \code{datetimeutc} is the start of the 10-minute scan slot.
#'   \item \code{power} (fire radiative power, MW) is \code{NA} where an algorithm does not report it.
#'   \item The service returns at most 300,000 hotspots per request (one day). The function stops if a day
#'     reaches that limit; use a smaller area or filters. All of Australia on 31 Dec 2019 was about 80,000.
#' }
#'
#' @param fire_bbox An `sf` or `sfc` polygon defining the search area (any CRS). Its bounding box is used.
#' @param start_time Start of the search window: POSIXct (any time zone), or a Date / "YYYY-mm-dd" string,
#'   which is taken as the start of that day (local time at the fire).
#' @param end_time End of the search window: POSIXct (any time zone), or a Date / "YYYY-mm-dd" string,
#'   which is taken as the end of that day (local time at the fire), so that whole day is included.
#' @param sensors Optional character vector of sensors to keep, e.g. `"AHI"` or `c("VIIRS", "MODIS")`.
#' @param satellites Optional character vector of satellites to keep, e.g. `"HIMAWARI-9"` or `c("NOAA 20", "NOAA 21")`.
#' @param algorithms Optional character vector of processing algorithms to keep, e.g. `"BRIGHT AHI"`.
#' @param products Optional character vector of products to keep, e.g. `c("AFIMG", "LANDGATE VIIRS")`.
#' @param max_tries Number of attempts for each daily request if the service times out. Default 4.
#'
#' @return An `sf` POINT object (EPSG:4283, GDA94) with one row per hotspot and columns
#'   `sensor`, `satellite`, `process_algorithm`, `product`, `datetimeutc`, `datetimelocal`, `datelocal`,
#'   `confidence`, `power` (MW), `temp_kelvin`, `australian_state`, `latitude` and `longitude`.
#'   If nothing is found, a message is given and `NULL` is returned (invisibly).
#' @export
#'
#' @examples
#' \dontrun{
#' library(sf)
#' # NSW south coast, 30 December 2019
#' bbox <- st_as_sfc(st_bbox(c(xmin = 149.5, ymin = -36.0, xmax = 151.0, ymax = -33.0), crs = 4326))
#'
#' # All sensors and algorithms (prints a summary of what was found)
#' hs <- fire_hotspots_search_dea(bbox, "2019-12-30", "2019-12-30")
#'
#' # Himawari only, one algorithm
#' hs_ahi <- fire_hotspots_search_dea(bbox, "2019-12-30", "2019-12-30", sensors = "AHI", algorithms = "SRSS AHI")
#'
#' # VIIRS 375 m detections from two satellites, for a time window in local time
#' hs_viirs <- fire_hotspots_search_dea(
#'   bbox,
#'   start_time = as.POSIXct("2019-12-30 12:00", tz = "Australia/Sydney"),
#'   end_time   = as.POSIXct("2019-12-31 06:00", tz = "Australia/Sydney"),
#'   satellites = c("NOAA 20", "SUOMI NPP"),
#'   products   = "AFIMG"
#' )
#' }
fire_hotspots_search_dea <- function(fire_bbox,
                                     start_time,
                                     end_time,
                                     sensors = NULL,
                                     satellites = NULL,
                                     algorithms = NULL,
                                     products = NULL,
                                     max_tries = 4) {

  # ---- check inputs ----
  checkmate::assert_multi_class(fire_bbox, c("sf", "sfc"))
  if (is.na(sf::st_crs(fire_bbox))) stop("fire_bbox has no CRS", call. = FALSE)
  checkmate::assert_character(sensors, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_character(satellites, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_character(algorithms, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_character(products, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_count(max_tries, positive = TRUE)

  # local time zone of the fire (for date inputs and the local time columns)
  my_tz <- fire_get_timezone(fire_bbox)
  if (is.na(my_tz)) stop("Could not determine a time zone for fire_bbox", call. = FALSE)

  # start: POSIXct as is; a Date or "YYYY-mm-dd" string is the start of that day, local time
  if (!inherits(start_time, "POSIXct")) {
    start_time <- tryCatch(as.POSIXct(as.character(start_time), tz = my_tz,
                                      tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")),
                           error = function(e) NA)
  }
  if (length(start_time) != 1 || is.na(start_time)) {
    stop("start_time must be a POSIXct date-time, a Date, or a 'YYYY-mm-dd' string.", call. = FALSE)
  }

  # end: POSIXct as is; a Date or "YYYY-mm-dd" string is the END of that day, so the whole day is included
  if (!inherits(end_time, "POSIXct")) {
    end_chr <- as.character(end_time)
    end_time <- tryCatch(as.POSIXct(end_chr, tz = my_tz,
                                    tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")),
                         error = function(e) NA)
    if (length(end_time) == 1 && !is.na(end_time) && grepl("^\\d{4}-\\d{2}-\\d{2}$", end_chr)) {
      end_time <- end_time + 86399
    }
  }
  if (length(end_time) != 1 || is.na(end_time)) {
    stop("end_time must be a POSIXct date-time, a Date, or a 'YYYY-mm-dd' string.", call. = FALSE)
  }
  if (as.numeric(end_time) < as.numeric(start_time)) stop("end_time must be after start_time", call. = FALSE)

  start_utc <- lubridate::with_tz(start_time, "UTC")
  end_utc <- lubridate::with_tz(end_time, "UTC")

  # ---- build the server-side filter (CQL) ----
  bb <- sf::st_bbox(sf::st_transform(fire_bbox, 4326))
  # the explicit 'EPSG:4326' is needed: without it the bounding-box filter silently matches nothing
  cql_base <- sprintf("BBOX(geometry,%.5f,%.5f,%.5f,%.5f,'EPSG:4326')", bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  # filter values are quoted in the CQL text; a ' inside a value is doubled ('') so it stays part of the value
  if (!is.null(sensors)) cql_base <- paste0(cql_base, " AND sensor IN ('", paste(gsub("'", "''", sensors), collapse = "','"), "')")
  if (!is.null(satellites)) cql_base <- paste0(cql_base, " AND satellite IN ('", paste(gsub("'", "''", satellites), collapse = "','"), "')")
  if (!is.null(algorithms)) cql_base <- paste0(cql_base, " AND process_algorithm IN ('", paste(gsub("'", "''", algorithms), collapse = "','"), "')")
  if (!is.null(products)) cql_base <- paste0(cql_base, " AND product IN ('", paste(gsub("'", "''", products), collapse = "','"), "')")

  # columns to download (fewer columns = smaller download)
  columns <- c("sensor", "satellite", "process_algorithm", "product", "datetime", "latitude", "longitude",
               "confidence", "power", "temp_kelvin", "australian_state")

  # ---- one request per day ----
  day_starts <- seq(start_utc, end_utc, by = "1 day")
  parts <- vector("list", length(day_starts))

  for (k in seq_along(day_starts)) {
    a <- day_starts[k]
    b <- min(a + 86400, end_utc + 1)   # [a, b): the last request stops just after end_utc
    cql <- sprintf("datetime >= '%s' AND datetime < '%s' AND %s",
                   format(a, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), format(b, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), cql_base)

    last_problem <- ""
    for (attempt in seq_len(max_tries)) {
      if (attempt > 1) Sys.sleep(3 * attempt)
      resp <- tryCatch(
        httr::GET("https://hotspots.dea.ga.gov.au/geoserver/public/wfs",
                  query = list(service = "WFS", version = "1.1.0", request = "GetFeature",
                               typeName = "public:hotspots", outputFormat = "csv",
                               CQL_FILTER = cql, propertyName = paste(columns, collapse = ",")),
                  httr::timeout(240)),
        error = function(e) e)
      if (inherits(resp, "error")) { last_problem <- conditionMessage(resp); next }

      txt <- httr::content(resp, as = "text", encoding = "UTF-8")
      if (httr::status_code(resp) == 200 && startsWith(txt, "FID")) {
        parts[[k]] <- utils::read.csv(text = txt, colClasses = "character", check.names = FALSE)
        break
      }
      if (httr::status_code(resp) == 200 && grepl("ExceptionText", txt)) {
        # a real error from the service (e.g. a bad filter): retrying will not help
        stop("The DEA hotspots service said: ",
             trimws(sub(".*<ows:ExceptionText>(.*?)</ows:ExceptionText>.*", "\\1", gsub("\n", " ", txt))), call. = FALSE)
      }
      last_problem <- paste("HTTP", httr::status_code(resp))   # e.g. 502/504 gateway time-out: try again
    }
    if (is.null(parts[[k]])) {
      stop("Could not get hotspots from the DEA service for ", format(a, "%Y-%m-%d"), " after ", max_tries,
           " tries (", last_problem, "). Try again in a few minutes.", call. = FALSE)
    }
    # the service returns at most 300,000 hotspots per request, so a request that reaches it has been cut off
    if (nrow(parts[[k]]) >= 300000) {
      stop("DEA returned the maximum of 300,000 hotspots for ", format(a, "%Y-%m-%d"), " UTC, so the results ",
           "would be incomplete. Use a smaller area or add sensor/satellite/algorithm/product filters.", call. = FALSE)
    }
    message(sprintf("DEA hotspots: request %d of %d (%s UTC): %d hotspots",
                    k, length(day_starts), format(a, "%Y-%m-%d %H:%M"), nrow(parts[[k]])))
  }

  dat <- dplyr::bind_rows(parts)

  if (nrow(dat) == 0) {
    message("No DEA hotspots found for this area and time window",
            if (!is.null(sensors) || !is.null(satellites) || !is.null(algorithms) || !is.null(products))
              " with these filters. Filter values are case-sensitive; run without filters to see the names available."
            else ".")
    return(invisible(NULL))
  }

  # ---- tidy columns ----
  dat <- dat %>%
    dplyr::select(-dplyr::any_of("FID")) %>%
    dplyr::mutate(
      latitude = as.numeric(latitude),
      longitude = as.numeric(longitude),
      confidence = suppressWarnings(as.numeric(confidence)),
      power = suppressWarnings(as.numeric(power)),
      # some detections have no power (blank), and the Landgate/SRSS algorithms use -1 for "none"
      power = dplyr::if_else(!is.na(power) & power <= 0, NA_real_, power),
      temp_kelvin = suppressWarnings(as.numeric(temp_kelvin)),
      datetimeutc = lubridate::ymd_hms(datetime, tz = "UTC", quiet = TRUE),
      datetimelocal = lubridate::with_tz(datetimeutc, tzone = my_tz),
      datelocal = format(datetimelocal, format = "%Y-%m-%d")
    ) %>%
    dplyr::select(sensor, satellite, process_algorithm, product, datetimeutc, datetimelocal, datelocal,
                  confidence, power, temp_kelvin, australian_state, latitude, longitude) %>%
    dplyr::arrange(datetimeutc)

  # summary of what was found
  found <- dat %>%
    dplyr::group_by(sensor, satellite, process_algorithm) %>%
    dplyr::summarise(hotspots = dplyr::n(),
                     first_utc = format(min(datetimeutc), "%Y-%m-%d %H:%M"),
                     last_utc = format(max(datetimeutc), "%Y-%m-%d %H:%M"),
                     .groups = "drop")
  old_width <- options(width = 200)   # print the summary table on one line per row
  message("Found ", nrow(dat), " DEA hotspots:\n",
          paste(utils::capture.output(print(as.data.frame(found), row.names = FALSE)), collapse = "\n"))
  options(old_width)

  # points (DEA coordinates are WGS84 latitude/longitude), returned in GDA94 like fire_hotspots_search()
  dat <- sf::st_as_sf(dat, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
    sf::st_transform(4283)

  return(dat)
}
