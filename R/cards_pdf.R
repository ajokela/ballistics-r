#' Solve an interpolated drop-vs-range `HoldCurve` handle
#'
#' Supports `$at_range(range_m)`, `$far_zero_range_m()`, `$reach_m()`,
#' `$max_sampled_range_m()`, `$sample_ranges_m()`,
#' `$range_for_angular_drop_mil(drop_mil)`, and `$adaptive_card(...)`.
#'
#' @param load Named list matching `HoldCurveLoad` (`velocity_mps`, `bc`,
#'   `mass_kg`, `diameter_m`, `drag_model`, `sight_height_m`, `zero_distance_m`,
#'   `temperature_c`, `pressure_hpa`, `humidity`, `altitude_m`,
#'   `wind_speed_mps`, `wind_direction_deg`).
#' @param max_range_m Maximum curve range in meters.
#' @return An opaque handle of class `"HoldCurveHandle"`.
#' @export
hold_curve <- function(load = list(), max_range_m = 1500) {
  HoldCurveHandle$solve(load, max_range_m)
}

#' Create a Unicode Braille or ASCII terminal plotting canvas handle
#'
#' @param width_cells Width in terminal character cells.
#' @param height_cells Height in terminal character cells.
#' @param style `"braille"` or `"ascii"`.
#' @return An opaque handle of class `"TerminalCanvasHandle"`.
#' @export
terminal_canvas <- function(width_cells = 60, height_cells = 20, style = c("braille", "ascii")) {
  style <- match.arg(style)
  TerminalCanvasHandle$new(width_cells, height_cells, style)
}

#' Render a multi-series Unicode Braille or ASCII chart string
#'
#' @param series Named list of 2-column `data.frame`s or matrices `(x, y)`.
#' @param width_cells Width in terminal character cells.
#' @param height_cells Height in terminal character cells.
#' @param style `"braille"` or `"ascii"`.
#' @return Character scalar containing the rendered chart.
#' @export
render_terminal_chart <- function(series,
                                  width_cells = 60,
                                  height_cells = 18,
                                  style = c("braille", "ascii")) {
  style <- match.arg(style)
  rust_render_chart(series, width_cells, height_cells, style)
}

# A card request as the CLI's card commands fly it, filling in two places where the engine's
# card service (0.51.0) differs from the CLI:
# * an omitted `sight_height` is the CLI's 2 in / 50 mm (5 cm), in the request's
#   `sight_height_unit` (inches for imperial, mm for metric), not the card service's older
#   1.5 in;
# * a click graduation goes with the clicks unit only: the card service quantizes any unit
#   into clicks when one is present, printing click counts under a MIL or MOA label.
.card_request <- function(request) {
  if (!is.list(request)) return(request)
  imperial <- !identical(tolower(request$units %||% "imperial"), "metric")
  if (is.null(request$sight_height)) {
    su <- tolower(request$sight_height_unit %||% if (imperial) "inches" else "mm")
    request$sight_height <- switch(su,
      inches = , `in` = , inch = 2,
      cm = , centimeters = , centimetres = 5,
      50
    )
  }
  elev_unit <- tolower(request$adjustment_unit %||% "mil")
  wind_unit <- tolower(request$windage_unit %||% elev_unit)
  if (!identical(elev_unit, "clicks")) request$elevation_click_value <- NULL
  if (!identical(wind_unit, "clicks")) request$windage_click_value <- NULL
  if (!is.null(request$drag_model)) request$drag_model <- tolower(request$drag_model)
  request
}

#' Generate a come-ups elevation adjustment card (`card_service::come_ups_v1`)
#'
#' @param request Named list matching `CardRequestV1`: `muzzle_velocity`,
#'   `ballistic_coefficient`, `drag_model` (`"g1"`, `"g7"`, ...), `mass`, `diameter`,
#'   `sight_height`, `zero_distance`, `start`, `end`, `step`, `units` (`"imperial"` or
#'   `"metric"`), `adjustment_unit`, and atmosphere and wind fields. An omitted
#'   `sight_height` is the CLI's 2 in (50 mm in metric); `elevation_click_value` /
#'   `windage_click_value` apply only to the `"clicks"` unit.
#' @return An object of S3 class `"ballistics_card"` (`CardResponseV1`).
#' @export
come_ups <- function(request) {
  res <- rust_come_ups_v1(.card_request(request))
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Generate a full range table card (`card_service::range_table_v1`)
#'
#' @param request Named list matching `CardRequestV1`.
#' @return An object of S3 class `"ballistics_card"` (`CardResponseV1`).
#' @export
range_table <- function(request) {
  res <- rust_range_table_v1(.card_request(request))
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Generate a multi-speed wind drift card (`card_service::wind_card_v1`)
#'
#' @param request Named list matching `CardRequestV1` (including `wind_speeds`).
#' @return An object of S3 class `"ballistics_card"` (`CardResponseV1`).
#' @export
wind_card <- function(request) {
  res <- rust_wind_card_v1(.card_request(request))
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Generate a printable PDF dope card via `card_service::pdf_card_v1`
#'
#' @param request Named list matching `CardRequestV1` (including optional `pdf` options).
#' @param stored_card Optional `StoredCardV1` list to render pre-computed rows directly.
#' @param file Optional file path to write the generated PDF bytes to disk.
#' @return Named list with `pdf_bytes` (R `raw`), `page_count`, `row_count`,
#'   `source`, `unprintable_title_chars`, `truncation`.
#' @export
pdf_card <- function(request, stored_card = NULL, file = NULL) {
  res <- rust_pdf_card_v1(.card_request(request), stored_card)
  if (!is.null(file)) {
    writeBin(res$pdf_bytes, file)
  }
  res
}

#' Render a printable PDF dope card directly from `DopeCardConfig` and `CardRow`s
#'
#' @param config Named list of `DopeCardConfig` fields (`rifle_name`, `location`,
#'   `bullet`, `weight_gr`, `bc`, `drag_model`, `velocity_fps`, `font_scale` or
#'   `font_preset`, `elevation_unit_label`, `windage_unit_label`, etc.).
#' @param rows A `data.frame` or list of `CardRow` entries (`range`, `drop_adj`,
#'   `wind_adj`, `velocity`, `energy`, `time`, etc.).
#' @param range_unit `"yards"` or `"meters"`.
#' @param file Optional file path to write the PDF bytes to disk.
#' @return An R `raw` vector containing the PDF document bytes.
#' @export
generate_dope_card_pdf <- function(config,
                                   rows,
                                   range_unit = c("yards", "meters"),
                                   file = NULL) {
  range_unit <- match.arg(range_unit)
  bytes <- rust_generate_dope_card_pdf(config, rows, range_unit)
  if (!is.null(file)) {
    writeBin(bytes, file)
  }
  bytes
}

#' Query PDF dope card pagination layout (`rows_per_page`, `page_count`)
#'
#' @param row_count Number of rows to print.
#' @param font_scale Font scale factor in `[0.5, 3.0]` (default `1.0`).
#' @return Named list with `rows_per_page` and `page_count`.
#' @export
dope_card_layout_info <- function(row_count, font_scale = 1.0) {
  rust_dope_card_layout_info(row_count, font_scale)
}

#' Format footer BC label text for velocity-keyed BC ladders on printed dope cards
#'
#' @param drag_model Drag model string (e.g. `"G7"`).
#' @param band_bcs Numeric vector of band BC values.
#' @param fallback_bc Scalar fallback BC for interior gaps.
#' @param interior_gap Logical; whether the ladder has an interior gap.
#' @return Formatted footer label string.
#' @export
pdf_ladder_bc_label <- function(drag_model, band_bcs, fallback_bc, interior_gap = FALSE) {
  rust_pdf_ladder_bc_label(drag_model, as.double(band_bcs), fallback_bc, isTRUE(interior_gap))
}

#' Compare multiple ballistic loads side-by-side (`terminal_commands::compare`)
#'
#' @param loads Either a character vector of CLI-style load specs or a list of
#'   load lists (`name`, `drag_model`, `bc`, `mass`, `velocity`, `diameter`).
#' @param zero_distance Shared zero distance (m or yd).
#' @param start Start range (m or yd).
#' @param end End range (m or yd).
#' @param step Range step (m or yd).
#' @param wind_speed Wind speed (m/s or mph).
#' @param wind_direction Wind-FROM direction (degrees).
#' @param adjustment_unit Elevation unit (`"mil"`, `"moa"`, `"smoa"`, `"iphy"`, `"clicks"`).
#' @param windage_unit Windage unit.
#' @param elevation_click Optional elevation click spec (e.g. `"0.1mil"`).
#' @param windage_click Optional windage click spec.
#' @param elevation_cf Elevation tracking CF.
#' @param windage_cf Windage tracking CF.
#' @param sight_height Sight height (mm in metric, in in imperial).
#' @param temperature Optional ambient temperature (C or F).
#' @param pressure Optional station/QNH pressure (hPa or inHg).
#' @param pressure_type Optional `"absolute"` or `"qnh"`.
#' @param humidity Optional relative humidity percent.
#' @param altitude Optional altitude (m or ft).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @param format Output format (`"table"`, `"json"`, `"csv"`).
#' @return Named list with `text`, `warnings`, and `notes`.
#' @export
compare_loads <- function(loads,
                          zero_distance = 100,
                          start = 100,
                          end = 1000,
                          step = 100,
                          wind_speed = 0,
                          wind_direction = 90,
                          adjustment_unit = "mil",
                          windage_unit = adjustment_unit,
                          elevation_click = NULL,
                          windage_click = NULL,
                          elevation_cf = 1.0,
                          windage_cf = 1.0,
                          sight_height = if (match.arg(units) == "imperial") 2 else 50,
                          temperature = NULL,
                          pressure = NULL,
                          pressure_type = NULL,
                          humidity = NULL,
                          altitude = NULL,
                          units = c("metric", "imperial"),
                          format = c("table", "json", "csv")) {
  units <- match.arg(units)
  format <- match.arg(format)
  rust_terminal_compare(
    loads, zero_distance, start, end, step, wind_speed, wind_direction,
    adjustment_unit, windage_unit, elevation_click, windage_click,
    elevation_cf, windage_cf, sight_height,
    temperature, pressure, pressure_type, humidity, altitude, units, format
  )
}

#' Formatted gyroscopic stability analysis report (`terminal_commands::stability`)
#'
#' @param mass Bullet mass (grams in metric, grains in imperial).
#' @param diameter Bullet diameter (mm in metric, inches in imperial).
#' @param length Bullet length (mm in metric, inches in imperial).
#' @param twist_rate Barrel twist (mm/turn in metric, in/turn in imperial).
#' @param velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param temperature Ambient temperature (C in metric, F in imperial).
#' @param pressure Station pressure (hPa in metric, inHg in imperial).
#' @param altitude Altitude (m in metric, ft in imperial).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @param format Output format (`"table"`, `"json"`, `"csv"`).
#' @return Formatted report string.
#' @export
stability_report <- function(mass,
                             diameter,
                             length,
                             twist_rate,
                             velocity,
                             temperature = if (match.arg(units) == "imperial") 59 else 15,
                             pressure = if (match.arg(units) == "imperial") 29.92 else 1013.25,
                             altitude = 0,
                             units = c("metric", "imperial"),
                             format = c("table", "json", "csv")) {
  units <- match.arg(units)
  format <- match.arg(format)
  rust_terminal_stability(
    mass, diameter, length, twist_rate, velocity,
    temperature, pressure, altitude, units, format
  )
}
