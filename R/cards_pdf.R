#' Solve an interpolated drop-vs-range `HoldCurve` handle
#'
#' Flies the bullet once, zeroed at `zero_distance_m`, and keeps the drop and the wind drift
#' as ANGLES in mil (milliradians: 1 mil is 1 m at 1000 m) at every metre or so (every
#' 0.9144 m). You can then read the hold at any range, or ask at what range a given hold
#' is needed, without flying the bullet again.
#'
#' @param load A named list for the rifle, the load and the air. Every field is optional; a
#'   missing one takes the default shown. The units are fixed (SI) whatever the unit system
#'   you use elsewhere. A misspelt or unlisted name is not an error, it is just not read.
#'   * `velocity_mps`: muzzle velocity, m/s. Default 800.
#'   * `bc`: ballistic coefficient, for `drag_model`, which must be given with it: a BC
#'     without its drag model is an error. Left out together with `drag_model`, 0.5 (G7).
#'   * `drag_model`: the drag model `bc` was published for: `"g1"`, `"g2"`, `"g5"`, `"g6"`,
#'     `"g7"`, `"g8"`, `"gi"`, `"gs"` or `"ra4"`; any case. Required with `bc`; the default
#'     `"g7"` goes only with the default BC.
#'   * `mass_kg`: bullet mass, kg. Default 0.010886 (168 grains).
#'   * `diameter_m`: bullet diameter, metres. Default 0.00782.
#'   * `sight_height_m`: height of the sight above the bore, metres. Default 0.05 (50 mm).
#'   * `zero_distance_m`: the zero distance, metres. Default 100.
#'   * `temperature_c`: temperature, degrees C. `pressure_hpa`: station pressure (a
#'     barometer reading at the site), hPa. A value you give flies as given at
#'     `altitude_m`. If you omit it, the standard atmosphere at `altitude_m` is used (15 C
#'     and 1013.25 hPa at sea level).
#'   * `humidity`: relative humidity, a percentage from 0 to 100 (not a fraction).
#'     Default 50.
#'   * `altitude_m`: site altitude above sea level, metres. Default 0.
#'   * `wind_speed_mps`: wind speed, m/s. Default 0.
#'   * `wind_direction_deg`: where the wind blows FROM, in degrees: 0 = headwind, 90 =
#'     from the right, 180 = tailwind, 270 = from the left. Default 90.
#' @param max_range_m The farthest range to solve, in metres. Default 1500. The curve stops
#'   sooner if the bullet reaches the ground first.
#' @return A `"HoldCurveHandle"`, an object you call with `$`. A point read from it is a
#'   list called a hold point, with:
#'   * `range_m`: the range, metres.
#'   * `drop_mil`: how far the bullet is below the line of sight, as an angle in mil.
#'     Positive means hold UP (or dial up); it is negative between the near and far zero,
#'     where the bullet is above the line of sight.
#'   * `wind_mil`: the wind drift as an angle in mil. Positive means the bullet is pushed to
#'     the RIGHT (a wind from the left), negative to the left (a wind from the right). It
#'     is the drift itself, not the correction, so you aim the other way to cancel it.
#'   * `velocity_mps`: speed, m/s. `energy_j`: kinetic energy, joules. `time_s`: time of
#'     flight, seconds.
#'
#'   The methods:
#'   * `$at_range(range_m)`: the hold point at `range_m` metres, or `NULL` if the range is 0
#'     or less, or past `$max_sampled_range_m()`.
#'   * `$far_zero_range_m()`: the far zero, in metres: where the bullet comes back down to
#'     the line of sight (a little short of `zero_distance_m`, for example 99.7 m for a 100 m
#'     zero).
#'   * `$reach_m()`: how far the bullet really got, in metres: `max_range_m` if it was
#'     still flying there, less if it hit the ground first.
#'   * `$max_sampled_range_m()`: the last sampled range, in metres. It is up to one sample
#'     (0.9144 m) short of `$reach_m()`.
#'   * `$sample_ranges_m()`: the sampled ranges, in metres: 0, 0.9144, 1.8288, and so on.
#'   * `$range_for_angular_drop_mil(drop_mil)`: the range at which the drop equals
#'     `drop_mil` mil (for example where a reticle mark lands), searched only beyond the far
#'     zero. It returns a list with a `status`: `"reached"` (and `point`, the hold point at
#'     that range); `"inside_zero"` (and `far_zero_range_m`) when `drop_mil` is 0 or less
#'     or lies inside the far zero; or `"beyond_search"` (and `max_range_m` and
#'     `max_drop_mil`, the last range and its drop) when the bullet never drops that far.
#'   * `$adaptive_card(start_m, end_m, anchors_m, elevation_budget, windage_budget,
#'     max_rows, unit, elevation_click, windage_click, elevation_cf, windage_cf,
#'     bias_mil)`: picks the fewest range rows that let a shooter reading between them
#'     stay inside an error budget. Every argument is required and given in this order:
#'     * `start_m`, `end_m`: the first and last range, metres; above 0, in increasing order
#'       and not past `$max_sampled_range_m()`.
#'     * `anchors_m`: ranges that must be rows, metres, inside the start and end;
#'       `numeric(0)` for none (not `NULL`).
#'     * `elevation_budget`, `windage_budget`: the largest error you accept from reading
#'       between rows, above 0, in `unit`.
#'     * `max_rows`: the most rows to print, a whole number of 1 or more. The start, the
#'       end and the anchors are always kept, even past this.
#'     * `unit`: `"mil"` or `"moa"` (no other units here). It is the unit of the budgets
#'       and of `drop_adj` and `wind_adj` in the rows.
#'     * `elevation_click`, `windage_click`: the turret click size as text with its unit,
#'       such as `"0.25moa"` or `"0.1mil"`, or `NULL` for none. If you give one, it is used
#'       for both. With clicks, the printed values are rounded to whole clicks, but are
#'       still in `unit`, not a count of clicks.
#'     * `elevation_cf`, `windage_cf`: the scope's tracking correction factors, between 0.5
#'       and 1.5 (use 1 if you have none): the printed value is the true angle divided by
#'       this.
#'     * `bias_mil`: a correction to the zero in mil, added to the elevation (drop) before
#'       the division. Use 0 for none.
#'
#'     It returns a list with:
#'     * `schema_version`: 1. `method`: a name for how the rows were chosen. `assumptions`:
#'       five sentences about what the error bound does and does not cover.
#'     * `rows`: one list per row, ascending by range, with `range` (m), `drop_linear` (m,
#'       below the line of sight is positive), `drop_adj` (the hold in `unit`, positive is
#'       up), `wind_linear` (m, positive is to the right), `wind_adj` (in `unit`; same sign
#'       as `wind_mil` above), `velocity` (m/s), `energy` (J) and `time` (s). `come_up` and
#'       `lead_adj` are always `NULL` and `wind_columns` is empty.
#'     * `budget_met`: `TRUE` if the measured errors are inside both budgets.
#'     * `rows_capped`: `TRUE` if `max_rows` stopped the search while a budget was still
#'       exceeded.
#'     * `worst_elevation_error`, `worst_windage_error`: the largest errors found, in `unit`.
#'     * `worst_error_range_m`: the range of the worst point, metres.
#'     * `verification_grid_step_m`: the spacing, in metres, of the points checked
#'       (the error was measured on this grid and no claim is made between its points).
#' @examples
#' h <- hold_curve(list(velocity_mps = 800, bc = 0.25, drag_model = "g7",
#'                      wind_speed_mps = 5, wind_direction_deg = 90), max_range_m = 1000)
#' h$at_range(300)               # drop_mil is positive (hold up); wind_mil is negative (left)
#' h$range_for_angular_drop_mil(5)$point$range_m   # where a 5 mil hold is needed
#' h$far_zero_range_m()
#' @export
hold_curve <- function(load = list(), max_range_m = 1500) {
  .require_list_model(load, c("bc", "bc_value"), c("drag_model", "bc_type"))
  HoldCurveHandle$solve(load, max_range_m)
}

#' Create a Unicode Braille or ASCII terminal plotting canvas handle
#'
#' A small drawing surface for text. You turn dots on, then ask for the picture as a
#' string. Each character cell holds a block of dots 2 wide and 4 tall, so the canvas is
#' `2 * width_cells` dots wide and `4 * height_cells` dots tall. For a finished chart of
#' data, [render_terminal_chart()] does the scaling for you.
#'
#' @param width_cells Width in terminal character cells, a whole number. Default 60.
#' @param height_cells Height in terminal character cells, a whole number. Default 20.
#' @param style `"braille"` (the default): each cell is a Unicode braille character that
#'   shows its own dots. `"ascii"`: each cell is `*` if any of its dots is on, and a space
#'   if none is.
#' @return A `"TerminalCanvasHandle"`, an object you call with `$`. All dot positions are
#'   whole numbers counted from 0, with `(0, 0)` at the TOP LEFT: `x` grows to the right and
#'   `y` grows DOWN. The methods:
#'   * `$width_dots()`: the width in dots (`2 * width_cells`).
#'   * `$height_dots()`: the height in dots (`4 * height_cells`).
#'   * `$set(x, y)`: turns on the dot at `(x, y)`. A dot outside the canvas is ignored
#'     without a warning; a negative or fractional number is an error. It returns nothing
#'     useful (`NULL`).
#'   * `$render()`: the picture as one string of `height_cells` lines, separated by newline
#'     characters (none after the last), each `width_cells` characters wide. An empty
#'     braille cell is the blank braille character (U+2800), not a space.
#' @examples
#' cv <- terminal_canvas(width_cells = 10, height_cells = 3, style = "ascii")
#' c(cv$width_dots(), cv$height_dots())
#' # A line sloping down to the right: y grows downward
#' for (x in 0:19) cv$set(x, x %/% 2)
#' cat(cv$render(), "\n")
#' @export
terminal_canvas <- function(width_cells = 60, height_cells = 20, style = c("braille", "ascii")) {
  style <- match.arg(style)
  TerminalCanvasHandle$new(width_cells, height_cells, style)
}

#' Render a multi-series Unicode Braille or ASCII chart string
#'
#' Draws one or more series of points in a frame. The axes are scaled to fit all the data
#' together. Each point is one dot and points are not joined, so a series with few points
#' looks like scattered dots; a trajectory with hundreds of points looks like a curve.
#'
#' @param series A NAMED list. Each element is one series of `(x, y)` points and its name
#'   is printed as the label (an unnamed series is labelled `NA`). Each element is one of:
#'   a `data.frame` (the first two columns are `x` and `y`), a numeric matrix with exactly
#'   two columns, or a list of length-2 `c(x, y)` pairs. `NA` and
#'   infinite values are skipped. The units are whatever you give; the chart only shows the
#'   ranges.
#' @param width_cells Width of the plot area in character cells, a whole number. Default 60.
#' @param height_cells Height of the plot area in character cells, a whole number.
#'   Default 18.
#' @param style `"braille"` (the default) or `"ascii"`; see [terminal_canvas()].
#' @return One string (with no trailing newline): the plot area inside a frame, so it is
#'   `width_cells + 2` characters wide and `height_cells + 2` lines tall. The top border
#'   shows the series names and the y range (`y:[min, max]`); the bottom border shows the x
#'   range (`x:[min, max]`). Larger y is nearer the top. If every point has the same x (or
#'   the same y), that axis is widened by 0.5 each side.
#' @examples
#' load <- ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100)
#' traj <- solve_trajectory(load, max_range = 1000, units = "imperial", auto_zero = TRUE)
#' # The bullet's height above the line of sight (inches) against range (yards)
#' path <- data.frame(x = traj$points$x, y = -traj$points$drop)
#' cat(render_terminal_chart(list(path = path), width_cells = 40, height_cells = 10))
#' @export
render_terminal_chart <- function(series,
                                  width_cells = 60,
                                  height_cells = 18,
                                  style = c("braille", "ascii")) {
  style <- match.arg(style)
  rust_render_chart(series, width_cells, height_cells, style)
}

# A card request as the CLI's card commands fly it, filling in the places where the engine's
# card service differs from the CLI:
# * a BC without its `drag_model` is refused. The card service flies it as G7, which the
#   engine keeps so stored card requests reprint unchanged, and the CLI as G1; a BC means
#   nothing without the model it was published for, so neither guess is made here;
# * an omitted `sight_height` is the CLI's 2 in / 50 mm (5 cm), in the request's
#   `sight_height_unit` (inches for imperial, mm for metric), not the card service's
#   1.5 in, which the engine keeps so stored card requests reprint unchanged;
# * a click graduation goes with the clicks unit only. Engine 0.52.0 ignores one sent with
#   an angular unit too (0.51.0 printed click counts under a MIL or MOA label); dropping it
#   here keeps both engines' cards the same.
.card_request <- function(request) {
  if (!is.list(request)) return(request)
  imperial <- !identical(tolower(request[["units"]] %||% "imperial"), "metric")
  if (is.null(request[["sight_height"]])) {
    su <- tolower(request[["sight_height_unit"]] %||% if (imperial) "inches" else "mm")
    request[["sight_height"]] <- switch(su,
      inches = , `in` = , inch = 2,
      cm = , centimeters = , centimetres = 5,
      50
    )
  }
  elev_unit <- tolower(request[["adjustment_unit"]] %||% "mil")
  wind_unit <- tolower(request[["windage_unit"]] %||% elev_unit)
  if (!identical(elev_unit, "clicks")) request[["elevation_click_value"]] <- NULL
  if (!identical(wind_unit, "clicks")) request[["windage_click_value"]] <- NULL
  .require_list_model(request, c("ballistic_coefficient", "bc_segments"), "drag_model")
  if (!is.null(request[["drag_model"]])) {
    request[["drag_model"]] <- tolower(request[["drag_model"]])
  }
  request
}

#' Card request fields
#'
#' [come_ups()], [range_table()], [wind_card()] and [pdf_card()] each take one named list,
#' `request`, holding the same settings as the CLI's `come-ups`, `range-table` and
#' `wind-card` commands (the engine's `CardRequestV1`). Spell every name exactly as below:
#' an unknown name is an error, not ignored.
#'
#' @section Units:
#' `units` is `"imperial"` (the default) or `"metric"`. It sets the unit of every number in
#' the request and in the returned rows, except where a `*_unit` field overrides one
#' dimension:
#'
#' | Numbers | imperial | metric | Override with |
#' |---|---|---|---|
#' | `zero_distance`, `start`, `end`, `step`, each row's `range` | yards | metres | `distance_unit`: `"yards"`, `"meters"` |
#' | `muzzle_velocity`, each row's `velocity` | ft/s | m/s | `velocity_unit`: `"fps"`, `"mps"` |
#' | `mass` | grains | grams | `mass_unit`: `"grains"`, `"grams"` |
#' | `diameter` | inches | mm | `diameter_unit`: `"inches"`, `"mm"` |
#' | `sight_height`, `sight_offset_lateral` | inches | mm | `sight_height_unit`: `"inches"`, `"cm"`, `"mm"` |
#' | `zero_poi_vertical`, `zero_poi_horizontal`, each row's `drop_linear` and `wind_linear` | inches | mm | `drop_unit`: `"inches"`, `"cm"`, `"mm"` |
#' | `wind_speed`, `wind_speeds` | mph | m/s | `wind_speed_unit`: `"mph"`, `"mps"`, `"kph"`, `"knots"` |
#' | `temperature` | °F | °C | `temperature_unit`: `"fahrenheit"`, `"celsius"` |
#' | `pressure` | inHg | hPa | `pressure_unit`: `"inhg"`, `"hpa"` |
#' | each row's `energy` | ft-lb | J | `energy_unit`: `"ftlb"`, `"joules"` |
#' | `altitude` | **metres** | metres | `altitude_unit`: `"feet"`, `"meters"` |
#'
#' `altitude` is in metres even when `units = "imperial"`; give `altitude_unit = "feet"` to
#' enter feet. Angles (`wind_direction_deg`, `wind_angles_deg`) are always degrees, and
#' `humidity` is always a percentage.
#'
#' @section Required fields:
#' * `muzzle_velocity`: muzzle velocity.
#' * `ballistic_coefficient`: the BC for `drag_model`.
#' * `drag_model`: the drag model `ballistic_coefficient` (and any `bc_segments`) was
#'   published for: `"g1"`, `"g7"`, `"g2"`, `"g5"`, `"g6"`, `"g8"`, `"gi"`, `"gs"` or
#'   `"ra4"`. A request without it is an error: a BC means nothing without its model. (The
#'   CLI's card commands read `-b` without `--drag-model` as G1, and the engine's card
#'   service, as the bridge and stored cards reach it, reads it as G7.)
#' * `mass`, `diameter`: bullet weight and diameter.
#' * `zero_distance`: the distance the rifle is zeroed at.
#' * `start`, `end`, `step`: the card's first row, last row and row spacing.
#'
#' @section Optional fields:
#' * `sight_height`: height of the sight's center above the bore's center. Default 2 in
#'   (50 mm in metric), as the CLI.
#' * `zero_poi_vertical`, `zero_poi_horizontal`: a deliberate point-of-impact offset at the
#'   zero distance, positive up and right. Default 0, zeroed dead on.
#' * `sight_offset_lateral`: sideways offset of the sight from the bore, positive right.
#' * `temperature`, `pressure`, `humidity`, `altitude`: the air at the firing point.
#'   `pressure` is station pressure, as a barometer at the site reads it. Defaults: 59 °F
#'   (15 °C), 1013.25 hPa (29.9213 inHg), 50 % humidity, altitude 0.
#' * `wind_speed`, `wind_direction_deg`: the wind for [come_ups()] and [range_table()].
#'   The direction is where the wind blows FROM: 0 = headwind, 90 = from the right,
#'   180 = tailwind, 270 = from the left. Default: no wind. A `wind_speed` given without a
#'   direction blows from 90, a full-value wind from the right, in [range_table()], and from
#'   0, a headwind, in [come_ups()] and [pdf_card()], so their wind column stays 0; each as
#'   the CLI's `range-table`, `come-ups` and `trajectory -o pdf`. Given neither, the CLI's `range-table` instead assumes
#'   10 mph from 90; these functions fly no wind. [wind_card()] ignores both.
#' * `wind_speeds`: [wind_card()] only; the wind speeds to tabulate, one column each.
#' * `wind_angles_deg`: [wind_card()] only; wind-from directions, default `90` (a full-value
#'   wind from the right).
#' * `adjustment_unit`: the elevation unit for `drop_adj` and `come_up`: `"mil"` (default),
#'   `"moa"`, `"smoa"` (shooter's MOA, 1 in per 100 yd), `"iphy"` (inches per hundred
#'   yards) or `"clicks"`.
#' * `windage_unit`: the same choices for `wind_adj` and the wind card. Default:
#'   `adjustment_unit`.
#' * `elevation_click_value`, `windage_click_value`: the size of one turret click, as text
#'   with its unit, for example `"0.1mil"` or `"0.25moa"`. Needed only when the matching unit
#'   is `"clicks"`, and ignored otherwise. Windage falls back to the elevation value.
#' * `elevation_cf`, `windage_cf`: scope tracking correction factors, from a tall-target
#'   test. Default 1 (the turret moves exactly what it says).
#' * `zero_set_elevation_bias_mil`, `zero_set_windage_bias_mil`: dial corrections of the
#'   zero you are using, in mil: positive means dial UP (elevation) or RIGHT (windage) more
#'   than the card otherwise says. A rifle that hits 0.1 mil high and right at its zero takes
#'   -0.1 on both. Default 0.
#' * `bc_segments`: a velocity-banded BC, as the CLI's `--bc-segment`: a list of bands, each
#'   a list with `velocity_min`, `velocity_max` (velocity unit) and `bc`, in `drag_model`.
#' * `bc5d_table_path`: path to a BC5D correction table file; ignored when `bc_segments`
#'   is given.
#' * `pdf`: [pdf_card()] only; a list with any of `title`, `location`, `powder`, `bullet`
#'   (labels printed on the card), `target_speed` (crossing-target speed for the Lead
#'   column, wind-speed unit), `font_scale` (0.5 to 3) or `font_preset`, and `bold_data`.
#'
#' @section What the card functions return:
#' [come_ups()], [range_table()] and [wind_card()] return a list of class
#' `"ballistics_card"`. Printing it shows the table; `as.data.frame(card)` gives the rows as
#' a data frame, one row per range. The list holds:
#' * `kind`: `"come_ups"`, `"range_table"` or `"wind_card"`.
#' * `zero_distance`: the zero distance, in the distance unit.
#' * `units`: the unit of each column: `distance`, `velocity`, `energy`, `drop` (the
#'   `*_linear` columns), `wind_speed`, `elevation_adjustment` and `windage_adjustment`.
#' * `rows`: one entry per range. The columns, by card:
#'   - [come_ups()]: `range`; `drop_adj`, the elevation to dial at that range, measured from
#'     the zero; `come_up`, the change in `drop_adj` from the previous row (on the first row
#'     it equals `drop_adj`; the CLI prints a dash there); `velocity`; `energy`; `time`, the
#'     time of flight in seconds.
#'   - [range_table()]: `range`; `drop_linear`, the drop below the line of sight (positive =
#'     below); `drop_adj`, the same drop as an angle in the elevation unit; `wind_linear` and
#'     `wind_adj`, the wind drift as a distance and as an angle (negative = left); `velocity`;
#'     `energy`; `time`.
#'   - [wind_card()]: `range` and `wind_columns`, the drift at each of `wind_speeds`, as an
#'     angle in the windage unit (negative = left). `as.data.frame()` names those columns
#'     `wind_<speed>`.
#' * `bc_for_solve`: the BC the rows flew; with `bc_segments` it is only the fallback.
#' * `wind_speeds`, `wind_angles_deg`, `extra_angle_rows`: [wind_card()] only; rows for the
#'   second and later angles are in `extra_angle_rows`.
#' * `truncation`: present only when the bullet fell short of `end`; `rows` then stops at
#'   the last range it reached.
#'
#' @examples
#' req <- list(units = "imperial", muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'             drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
#'             zero_distance = 100, start = 100, end = 1000, step = 100,
#'             adjustment_unit = "moa")
#' card <- come_ups(req)
#' card
#' as.data.frame(card)
#' range_table(modifyList(req, list(wind_speed = 10, wind_direction_deg = 90)))
#' wind_card(modifyList(req, list(wind_speeds = c(5, 10, 15))))
#' @name card_request
NULL

#' Come-ups table: the elevation to dial at each range
#'
#' The CLI's `ballistics come-ups`.
#'
#' @param request Named list of card settings. See [card_request] for every field and its
#'   unit; the required ones are `muzzle_velocity`, `ballistic_coefficient`, `drag_model`,
#'   `mass`, `diameter`, `zero_distance`, `start`, `end` and `step`.
#' @return A `"ballistics_card"` list (described under [card_request]) whose rows hold
#'   `range`, `drop_adj`, `come_up`, `velocity`, `energy` and `time`. Print it to see the
#'   table, or use `as.data.frame()`.
#' @seealso [card_request], [range_table()], [wind_card()], [pdf_card()]
#' @examples
#' # Imperial is the default: yards, fps, grains, inches
#' card <- come_ups(list(muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'                       drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
#'                       zero_distance = 100, start = 100, end = 1000, step = 100,
#'                       adjustment_unit = "moa"))
#' card                      # prints the table
#' d <- as.data.frame(card)
#' d[d$range %in% c(500, 1000), c("range", "drop_adj")]   # MOA to dial
#' @export
come_ups <- function(request) {
  res <- rust_come_ups_v1(.card_request(request))
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Range table: drop, wind drift, velocity, energy and time at each range
#'
#' The CLI's `ballistics range-table`.
#'
#' @inheritParams come_ups
#' @return A `"ballistics_card"` list (described under [card_request]) whose rows hold
#'   `range`, `drop_linear`, `drop_adj`, `wind_linear`, `wind_adj`, `velocity`, `energy`
#'   and `time`. Print it to see the table, or use `as.data.frame()`.
#' @seealso [card_request], [come_ups()], [wind_card()]
#' @examples
#' # Imperial is the default: 10 mph from the right (90)
#' card <- range_table(list(muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'                          drag_model = "g7", mass = 175, diameter = 0.308,
#'                          sight_height = 1.5, zero_distance = 100,
#'                          start = 100, end = 1000, step = 100,
#'                          wind_speed = 10, wind_direction_deg = 90))
#' card                      # prints the table
#' d <- as.data.frame(card)
#' d[d$range == 600, c("range", "drop_linear", "drop_adj", "wind_adj")]  # in, mil, mil
#' @export
range_table <- function(request) {
  request <- .card_request(request)
  # A wind speed without a direction blows from 90, a full-value wind from the right, as the
  # CLI's `range-table --wind-direction` defaults; the card service (and `come_ups()`, as the
  # CLI's `come-ups`) takes it as a headwind.
  if (is.list(request) && !is.null(request[["wind_speed"]]) &&
      is.null(request[["wind_direction_deg"]])) {
    request[["wind_direction_deg"]] <- 90
  }
  res <- rust_range_table_v1(request)
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Wind card: wind drift at several wind speeds
#'
#' The CLI's `ballistics wind-card`.
#'
#' @param request Named list of card settings, as for [come_ups()], plus `wind_speeds` (the
#'   speeds to tabulate, in the wind-speed unit: mph in imperial) and optionally
#'   `wind_angles_deg` (wind-from directions, default `90`, a full-value wind from the
#'   right). See [card_request].
#' @return A `"ballistics_card"` list (described under [card_request]) whose rows hold
#'   `range` and `wind_columns`, the drift at each wind speed as an angle in the windage unit
#'   (negative = left). Print it to see the table, or use `as.data.frame()`.
#' @seealso [card_request], [come_ups()], [range_table()]
#' @examples
#' # Imperial is the default: wind speeds in mph, drift in mil
#' card <- wind_card(list(muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'                        drag_model = "g7", mass = 175, diameter = 0.308,
#'                        sight_height = 1.5, zero_distance = 100,
#'                        start = 100, end = 1000, step = 100, wind_speeds = c(5, 10, 15)))
#' card                      # prints the table
#' d <- as.data.frame(card)
#' d[d$range == 800, ]       # drift at 800 yd for 5, 10 and 15 mph
#' @export
wind_card <- function(request) {
  res <- rust_wind_card_v1(.card_request(request))
  class(res) <- c("ballistics_card", class(res))
  res
}

#' Printable PDF dope card
#'
#' The CLI's `ballistics trajectory -o pdf`: solves the card's rows for the request and prints
#' them on a Letter-size dope card, with the elevation (Drop), the wind (Wind) and the lead
#' for a moving target (Lead) at each range. To print rows you already have, use
#' [generate_dope_card_pdf()].
#'
#' @param request Named list of card settings, as for [come_ups()], plus optional `pdf`
#'   label and font options. See [card_request]. It needs `drag_model`, also with
#'   `stored_card`: a stored request that left it out flew G7, so give `drag_model = "g7"`
#'   to reprint it.
#' @param stored_card Optional `StoredCardV1` list, to print rows you solved and saved
#'   earlier instead of solving again: `list(card = , engine_version = )`, where `card` is
#'   the list [range_table()] returned (`unclass()` it) and `engine_version` the
#'   [engine_version()] that solved it.
#' @param file Optional file path to write the generated PDF bytes to disk.
#' @return A named list with:
#'   * `pdf_bytes`: the PDF file's bytes, an R `raw` vector (the same bytes written to
#'     `file`).
#'   * `page_count`: the number of pages, an integer.
#'   * `row_count`: the number of rows printed, an integer.
#'   * `source`: `"solve"` when the rows were solved by this call, `"stored_rows"` when they
#'     came from `stored_card`.
#'   * `unprintable_title_chars`: the characters of `pdf$title` the card's font cannot draw,
#'     as one string; `""` when the title printed in full.
#'   * `truncation`: `NULL`, or, when the bullet fell short of `end`, a list of
#'     `requested_end`, `last_row` and `reach` (in the distance unit), as under
#'     [card_request].
#' @examples
#' req <- list(units = "imperial", muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'             drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
#'             zero_distance = 100, start = 100, end = 1000, step = 50)
#' f <- file.path(tempdir(), "dope-card.pdf")
#' card <- pdf_card(modifyList(req, list(pdf = list(title = ".308 175 gr",
#'                                                  location = "Home range"))), file = f)
#' card$page_count
#' card$row_count
#' file.exists(f)
#' unlink(f)
#' # Reprint rows solved earlier, without solving again
#' saved <- list(card = unclass(range_table(req)), engine_version = engine_version())
#' pdf_card(req, stored_card = saved)$source
#' @export
pdf_card <- function(request, stored_card = NULL, file = NULL) {
  res <- rust_pdf_card_v1(.card_request(request), stored_card)
  if (!is.null(file)) {
    writeBin(res[["pdf_bytes"]], file)
  }
  res
}

#' Render a printable PDF dope card directly from `DopeCardConfig` and `CardRow`s
#'
#' Makes a Letter-size PDF dope card from rows you already have. Nothing is solved or
#' converted here: you supply the finished numbers and the labels, and they are printed as
#' given. To have the engine solve the rows and print them, use [pdf_card()].
#'
#' Each row prints four columns: the range, the elevation (Drop), the wind (Wind) and the
#' lead for a moving target (Lead). Other row columns are not printed. Values are printed
#' to one decimal, or as whole numbers when the unit label is `"CLICKS"`; a missing value
#' prints as a dash. The rows fill the left half of each page first, then the right half.
#' The header shows the rifle, location, density altitude, pressure, temperature, altitude,
#' wind and target speed; the footer shows the load.
#'
#' @param config A named list of the labels and numbers printed in the header and footer.
#'   Every field is optional; a missing one takes the default shown. None of them changes the
#'   rows.
#'   * `rifle_name`: text for the title and header. Default `"Rifle"`.
#'   * `location`: text for the header. Default empty.
#'   * `temperature_f`: air temperature, degrees F. Default 59.
#'   * `pressure_inhg`, `pressure_hpa`: station pressure, in inHg and in hPa. Give one and
#'     the other is worked out from it (1 inHg = 33.86388640341 hPa); give neither for the
#'     standard 1013.25 hPa (29.9213 inHg).
#'   * `density_altitude_ft`: density altitude, feet. Default: worked out from
#'     `temperature_f` and the pressure (close to 0 for standard air).
#'   * `altitude_ft`: site altitude above sea level, feet. Default 0.
#'   * `wind_speed_mph`: wind speed, mph. Default 0. `target_speed_mph`: the crossing-target
#'     speed the Lead column assumed, mph. Default 0. They are printed, not used.
#'   * `solver_mode`: text for the header. Default `"RK4"`.
#'   * `powder`, `bullet`: text for the footer. Default empty.
#'   * `weight_gr`: bullet weight, grains. Default 168. `velocity_fps`: muzzle velocity,
#'     feet per second. Default 2650.
#'   * `bc`: ballistic coefficient. `drag_model`: the drag model it was published for, as
#'     text such as `"G7"`. They print as `BC:0.262 (g7)`. A `bc` without `drag_model` is an
#'     error; left out together, they are 0.5 and `"G7"`.
#'   * `bc_label`: text that replaces that BC group in the footer, for rows flown with a
#'     velocity-banded BC; see [pdf_ladder_bc_label()]. Default empty (print `bc`).
#'   * `elevation_unit_label`, `windage_unit_label`: the unit printed under Drop, and under
#'     Wind and Lead, such as `"MIL"`, `"MOA"` or `"CLICKS"`. They only label; the row
#'     values must already be in these units. Default `"MIL"`.
#'   * `font_scale`: the size of the table text as a multiple of the normal size, from 0.5
#'     to 3 (values outside are cut to that range). Default 1. The header and footer keep
#'     their size. `font_preset`: `"small"` (0.8), `"medium"` (1) or `"large"` (1.4); if
#'     given, it is used instead of `font_scale`.
#'   * `bold_data`: `TRUE` for bold numbers in the table. Default `FALSE`.
#'   * `engine_version`: text printed in the footer as `Engine:`. Default: the version of
#'     this package's engine. `table_version`: text printed as `Table:`; default empty
#'     (prints nothing).
#'   * `truncation_note`: one line printed in red in the footer, for a card that stops
#'     short of the range asked for. Default empty.
#' @param rows The rows, as a `data.frame` or a list of lists, one row per range, in the
#'   order to print. At least one row is needed. Fields:
#'   * `range`: the range (required), in the unit `range_unit` names. It is printed as
#'     given, not converted.
#'   * `drop_adj`: the elevation to dial or hold at that range, in the unit of
#'     `elevation_unit_label`.
#'   * `wind_adj`: the wind correction, in the unit of `windage_unit_label`.
#'   * `lead_adj`: the lead for a moving target, in the unit of `windage_unit_label`.
#'
#'   `drop_adj`, `wind_adj` and `lead_adj` are optional: a missing column, or an `NA`,
#'   prints a dash. Other columns (such as `velocity` or `energy`, as in the output of
#'   [come_ups()]) are accepted and not printed. The rows of a card from [come_ups()] or
#'   [range_table()] (`as.data.frame(card)`, or its `$rows`) can be passed as they are, if
#'   their units match the labels and `range_unit`.
#' @param range_unit `"yards"` (the default) or `"meters"`. It only chooses the label on the
#'   Range column (Yd or M); it does not convert `range`.
#' @param file Optional file path. If given, the PDF bytes are also written there.
#' @return An R `raw` vector holding the PDF file's bytes (the same bytes written to
#'   `file`). It is an error if `rows` is empty or has no `range`.
#' @examples
#' # Rows from a come-ups card: range in yards, drop_adj in mil (the default unit)
#' req <- list(units = "imperial", muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'             drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
#'             zero_distance = 100, start = 100, end = 1000, step = 100)
#' rows <- as.data.frame(come_ups(req))
#' cfg <- list(rifle_name = "Rem 700 .308", bullet = "175 gr SMK", weight_gr = 175,
#'             velocity_fps = 2650, bc = 0.262, drag_model = "G7")
#' f <- file.path(tempdir(), "dope-card.pdf")
#' pdf <- generate_dope_card_pdf(cfg, rows, range_unit = "yards", file = f)
#' rawToChar(pdf[1:5])   # a PDF file
#' file.size(f) == length(pdf)
#' unlink(f)
#' @export
generate_dope_card_pdf <- function(config,
                                   rows,
                                   range_unit = c("yards", "meters"),
                                   file = NULL) {
  range_unit <- match.arg(range_unit)
  .require_list_model(config, "bc", "drag_model")
  bytes <- rust_generate_dope_card_pdf(config, rows, range_unit)
  if (!is.null(file)) {
    writeBin(bytes, file)
  }
  bytes
}

#' Query PDF dope card pagination layout (`rows_per_page`, `page_count`)
#'
#' How many rows fit on a dope card page, and so how many pages a card needs. Use it
#' before [generate_dope_card_pdf()] or [pdf_card()] if you want to know the page count.
#'
#' @param row_count Number of rows to print, a whole number of 0 or more.
#' @param font_scale The size of the table text as a multiple of the normal size; as the
#'   `font_scale` of [generate_dope_card_pdf()]. Values outside 0.5 to 3 are cut to that
#'   range. Default 1.
#' @return A named list with `rows_per_page` (an integer: how many rows fit on one page,
#'   both columns together; 98 at `font_scale` 1) and `page_count` (an integer: the pages
#'   `row_count` rows need; 0 for 0 rows, though the PDF functions refuse 0 rows).
#' @examples
#' # A card from 25 to 2500 yd every 10 yd has 248 rows
#' str(dope_card_layout_info(row_count = 248))
#' # The "large" font preset (1.4) fits fewer rows on a page
#' str(dope_card_layout_info(row_count = 248, font_scale = 1.4))
#' @export
dope_card_layout_info <- function(row_count, font_scale = 1.0) {
  rust_dope_card_layout_info(row_count, font_scale)
}

#' Format footer BC label text for velocity-keyed BC ladders on printed dope cards
#'
#' When a card's rows were flown with a velocity-banded BC (a "ladder": a different BC for
#' each speed band), the single `bc` of the card is not what the rows used. This writes the
#' footer text that shows the range of the band BCs instead. Give the result as the
#' `bc_label` of [generate_dope_card_pdf()]'s `config`.
#'
#' @param drag_model The drag model, as text such as `"G7"`. It is printed in lower case.
#' @param band_bcs Numeric vector of the BC of each band (no unit). `NA` values are dropped.
#' @param fallback_bc The card's single BC, which flies only in a gap between bands (no
#'   unit). It is included in the range only if `interior_gap` is `TRUE`.
#' @param interior_gap Logical. `TRUE` if there is a gap between bands, where the single
#'   BC is used. Default `FALSE`.
#' @return A string: the lowest and highest BC to three decimals, then the model and
#'   `ladder` (or `ladder+gap` if `interior_gap`), for example `"0.420-0.450 (g1 ladder)"`,
#'   `"0.400-0.450 (g1 ladder+gap)"`, or `"0.250 (g7 ladder)"` if both ends print the same.
#'   An empty string if there are no bands.
#' @examples
#' # Three G7 bands with no gap between them
#' pdf_ladder_bc_label("G7", band_bcs = c(0.255, 0.262, 0.270), fallback_bc = 0.262)
#' # Two G1 bands with a gap, where the card's single BC of 0.40 flies
#' pdf_ladder_bc_label("G1", band_bcs = c(0.42, 0.45), fallback_bc = 0.40,
#'                     interior_gap = TRUE)
#' # Give it as the bc_label of generate_dope_card_pdf()'s config
#' cfg <- list(bc = 0.262, drag_model = "G7",
#'             bc_label = pdf_ladder_bc_label("G7", c(0.255, 0.270), 0.262))
#' cfg$bc_label
#' @export
pdf_ladder_bc_label <- function(drag_model, band_bcs, fallback_bc, interior_gap = FALSE) {
  rust_pdf_ladder_bc_label(drag_model, as.double(band_bcs), fallback_bc, isTRUE(interior_gap))
}

#' Compare multiple ballistic loads side-by-side (`terminal_commands::compare`)
#'
#' The CLI's `ballistics compare`. Each load is zeroed on its own at the same zero
#' distance, then flown through the same wind and air, and the results are shown side by
#' side. As in the CLI, it takes 2 to 8 loads, and `start` must be below `end`.
#'
#' All numbers are in the unit system chosen by `units`; the table below gives both. Angles
#' are in degrees.
#'
#' | Argument | `units = "imperial"` | `units = "metric"` |
#' |---|---|---|
#' | `zero_distance`, `start`, `end`, `step` | yards | metres |
#' | load `mass` | grains | grams |
#' | load `velocity` | feet per second | metres per second |
#' | load `diameter` | inches | mm |
#' | `wind_speed` | mph | m/s |
#' | `sight_height` | inches | mm |
#' | `temperature` | degrees F | degrees C |
#' | `pressure` | inHg | hPa |
#' | `altitude` | feet | metres |
#'
#' @param loads The loads to compare: either a character vector of specs, or a list of
#'   lists, one per load.
#'   * A spec is `"NAME:DRAG:BC:MASS:VELOCITY"` or `"NAME:DRAG:BC:MASS:VELOCITY:DIAMETER"`,
#'     for example `"A:G7:0.262:175:2650:0.308"`: `NAME` (no colon), `DRAG` (the drag
#'     model: `g1`, `g2`, `g5`, `g6`, `g7`, `g8`, `gi`, `gs` or `ra4`), `BC` (the
#'     coefficient for `DRAG`, no unit), `MASS`, `VELOCITY` and `DIAMETER` in the units of
#'     the table above. All numbers must be above 0. The diameter is 0.308 in (7.82 mm)
#'     if left out.
#'   * A list has the fields `bc`, `drag_model` (the drag model `bc` was published for),
#'     `mass`, `velocity` and `diameter` (all required, in the units above) and `name`
#'     (default `"Load"`). A `bc` without `drag_model` is an error, as a spec without
#'     `DRAG` is. It may also hold the rest of a drag description, as a saved profile
#'     given to the CLI's `compare --profile` does:
#'     * `bc_segments_data`: a velocity-banded BC, in `drag_model`, flown when given.
#'     * `use_bc_segments`: `TRUE` to fly the velocity-banded BC the solver estimates from
#'       `bc` when there is no `bc_segments_data` (the profile's `use_bc_segments`). The
#'       estimator knows G1 and G7 only: another model is estimated as G1, and `notes` says
#'       so. Default `FALSE`, the plain BC.
#'     * `custom_drag_table`: a [drag_table()] handle or a `data.frame` of `mach` and `cd`,
#'       flown in place of the reference curve. Beside BC segments it wins, and `notes`
#'       says so.
#'     * `bc_reference_standard`: the atmosphere `bc` is quoted in, `"icao"` (the default)
#'       or `"asm"` (`"army_standard_metro"`, the older, less dense standard some makers
#'       quote BCs in), as [ballistic_inputs()] reads it.
#'     * `dsf_points`: a drop-scale-factor table, as a [dsf_table()] handle or a
#'       `data.frame` of `mach` and `dsf` (see [dsf_table()]). Every drop of the load is
#'       scaled by the factor at its Mach, as [apply_dsf_trajectory()] does; drift,
#'       velocity, energy and time do not change. `notes` names the table, as the CLI does.
#' @param zero_distance Zero distance for every load: yards when `units = "imperial"`, metres
#'   when `"metric"`. Default 100.
#' @param start First range of the table, in yards (imperial) or metres (metric). Default 100.
#' @param end Last range of the table, in yards (imperial) or metres (metric). Default 1000.
#' @param step Spacing of the ranges, in yards (imperial) or metres (metric), from 0.001 to
#'   100000. Default 100.
#' @param wind_speed Wind speed: mph (imperial) or m/s (metric). Default 0 (no wind).
#' @param wind_direction The direction the wind blows FROM, in degrees (not radians):
#'   0 = headwind, 90 = from the right, 180 = tailwind, 270 = from the left. Default 90.
#' @param adjustment_unit The unit of the Drop column: `"mil"` (the default), `"moa"`,
#'   `"smoa"` (shooter's MOA, 1 inch per 100 yards), `"iphy"` (inches per hundred yards) or
#'   `"clicks"`. Clicks need `elevation_click`.
#' @param windage_unit The unit of the Drift column, with the same choices. Default: the
#'   same as `adjustment_unit`. `"clicks"` needs `adjustment_unit = "clicks"` too.
#' @param elevation_click Turret elevation click size as text with its unit, such as
#'   `"0.25moa"` or `"0.1mil"`. Needed when `adjustment_unit` is `"clicks"`, and not used
#'   otherwise. Default `NULL`.
#' @param windage_click The same for windage. Default `NULL` (uses `elevation_click`).
#' @param elevation_cf,windage_cf The scope's tracking correction factors, a ratio above 0.5
#'   and below 1.5 (not a percentage): the number printed is the true angle divided by it.
#'   Default 1 (the turret moves exactly what it says).
#' @param sight_height Height of the sight above the bore: inches (imperial) or millimetres
#'   (metric). Default 2 inches if `units` is `"imperial"`, 50 mm if `"metric"`.
#' @param temperature Air temperature: degrees F (imperial) or C (metric). Default `NULL`:
#'   59 F (15 C).
#' @param pressure Air pressure: inHg (imperial) or hPa (metric). Station pressure (the
#'   barometer reading at the site)
#'   unless `pressure_type` says otherwise. Default `NULL`: 1013.25 hPa (29.9213 inHg). A
#'   temperature or pressure you give flies as given at `altitude`; if you omit it, the
#'   standard atmosphere at `altitude` is used.
#' @param pressure_type `"absolute"` (the default; the station pressure) or `"qnh"` (the
#'   pressure reduced to sea level, as an airport reports it, which is converted to the
#'   station pressure using `altitude`).
#' @param humidity Relative humidity, a percentage from 0 to 100. Default `NULL`: 50.
#' @param altitude Site altitude above sea level: feet (imperial) or metres (metric).
#'   Default `NULL`: 0.
#' @param units `"metric"` (the default) or `"imperial"`. It selects the unit of every
#'   number in the table above.
#' @param format `"table"` (the default; a text table with Drop, Drift and Velocity for each
#'   load), `"json"` (also linear drop and drift, energy, time of flight, and the change
#'   against the first load) or `"csv"` (the same figures, one row per range).
#' @return A named list with:
#'   * `text`: the report as one string, in the `format` asked for. The table shows, for
#'     each load, `Drop` (the elevation in `adjustment_unit`: positive is hold UP, the
#'     bullet is below the line of sight), `Drift` (the wind drift in `windage_unit`:
#'     positive is the bullet pushed to the RIGHT, negative to the LEFT, so a wind from
#'     the right gives a negative drift) and `Vel` (the speed at that range, in fps or
#'     m/s). A value that rounds to zero prints as `0.00`, never `-0.00`, in the table and
#'     the csv. The json and csv give the linear drop and drift in inches (mm), the energy
#'     in ft-lb (J) and the time of flight in seconds.
#'   * `warnings`: a character vector of warnings (empty if none).
#'   * `notes`: a character vector of notes (empty if none).
#' @examples
#' res <- compare_loads(c("A:G7:0.262:175:2650:0.308", "B:G1:0.45:150:2900"),
#'                      units = "imperial", start = 100, end = 500, step = 100,
#'                      wind_speed = 10, wind_direction = 90)
#' cat(res$text)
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
  if (is.list(loads)) {
    for (i in seq_along(loads)) {
      .require_list_model(loads[[i]], c("bc", "bc_segments_data"), "drag_model")
      if (inherits(loads[[i]][["dsf_points"]], "DsfTableHandle")) {
        loads[[i]][["dsf_points"]] <- loads[[i]][["dsf_points"]]$points()
      }
    }
  }
  rust_terminal_compare(
    loads, zero_distance, start, end, step, wind_speed, wind_direction,
    adjustment_unit, windage_unit, elevation_click, windage_click,
    elevation_cf, windage_cf, sight_height,
    temperature, pressure, pressure_type, humidity, altitude, units, format
  )
}

#' Formatted gyroscopic stability analysis report (`terminal_commands::stability`)
#'
#' The CLI's `ballistics stability`: the Miller gyroscopic stability factor `Sg` of a bullet
#' at a given twist. An `Sg` of 1.5 or more is "Fully Stable", from 1.0 up to 1.5 is
#' "Marginally Stable", and under 1.0 is "UNSTABLE". The report also gives the slowest
#' twist (the largest inches or mm per turn) that still reaches an `Sg` of 1.5 and of 1.0.
#' The table labels the twist `RH` (right-hand). The air matters only through temperature,
#' pressure and altitude; humidity is not used. Below 1120 ft/s Miller's velocity correction
#' keeps its 1120 ft/s value (engine 0.54.0, as in [effective_sg()]): a 220 gr .308, 1.5 in
#' long, from a 1:8 in twist at 1000 ft/s reports 2.05 and minimum twists of 9.4 and 11.5 in,
#' where 0.53.0 reported 1.97, 9.2 and 11.2 in.
#'
#' The air is the air a trajectory flies at the site, as the CLI's `stability` resolves it: a
#' `temperature` or `pressure` you give is a reading and is used as given; one you leave out is
#' the ICAO standard value at `altitude`. So `altitude` alone moves `Sg`: thinner air at
#' altitude spins the bullet up more stably.
#'
#' All numbers are in the unit system chosen by `units`; each argument gives both.
#'
#' @param mass Bullet mass: grains if `units` is `"imperial"`, grams if `"metric"`.
#' @param diameter Bullet diameter: inches (imperial), mm (metric).
#' @param length Bullet length, plastic tip included: inches (imperial), mm (metric). It must
#'   be a finite length above 0, or the call is an error (engine 0.54.0; 0.53.0 reported an
#'   `Sg` of 0, or a negative one).
#' @param twist_rate Barrel twist as the length of one full turn: inches per turn
#'   (imperial), mm per turn (metric). A 1:10 twist is `10` in imperial.
#' @param velocity Muzzle velocity: feet per second (imperial), m/s (metric).
#' @param temperature Air temperature: degrees F (imperial), degrees C (metric). Default
#'   `NULL`: the ICAO standard temperature at `altitude` (59 F, 15 C at sea level).
#' @param pressure Station pressure (the barometer reading at the site): inHg (imperial),
#'   hPa (metric). Default `NULL`: the ICAO standard pressure at `altitude` (1013.25 hPa,
#'   29.9213 inHg at sea level).
#' @param altitude Site altitude above sea level: feet (imperial), metres (metric).
#'   Default 0.
#' @param units `"metric"` (the default) or `"imperial"`.
#' @param format `"table"` (the default), `"json"` or `"csv"`.
#' @param plastic_tip_length The length of the bullet's plastic tip, part of `length`: inches
#'   (imperial), mm (metric), as the CLI's `--plastic-tip-length`. It applies the Courtney &
#'   Miller plastic-tip correction, which takes the bullet's moment of inertia from its metal
#'   length, `length - plastic_tip_length`, so `Sg` rises (and the minimum twists slow). Default
#'   0, no tip. It must be at least 0 and shorter than `length`, or the call is an error.
#' @return One string, the report. As `"table"`, a boxed text with the stability factor
#'   `Sg`, the status, the twist, the minimum twists for `Sg` 1.5 and 1.0, the bullet length,
#'   the plastic tip (only when there is one) and the muzzle velocity. As `"json"`, an object
#'   with `stability_factor`, `status`, `twist_rate`, `twist_rate_unit` (`"in/turn"` or
#'   `"mm/turn"`), `min_twist_sg_1_5`, `min_twist_sg_1_0` (in the same unit as `twist_rate`),
#'   `bullet_length`, `bullet_diameter`, `bullet_mass`, `muzzle_velocity` (as you gave them),
#'   `plastic_tip_length` (only with a tip) and `units`. As `"csv"`, a header line and one row
#'   with `sg`, `status`, `twist_rate`, `min_twist_sg1.5`, `min_twist_sg1.0`, `length`,
#'   `velocity` and, only with a tip, `plastic_tip_length`.
#' @examples
#' # .308, 175 gr, 1.24 in long, 2650 fps, 1:10 in twist; leave temperature and pressure
#' # out for standard air. Metric is the default, so say units = "imperial".
#' cat(stability_report(mass = 175, diameter = 0.308, length = 1.24, twist_rate = 10,
#'                      velocity = 2650, units = "imperial"))
#' # The same at 5000 ft: standard air there is thinner, so Sg rises
#' cat(stability_report(mass = 175, diameter = 0.308, length = 1.24, twist_rate = 10,
#'                      velocity = 2650, altitude = 5000, units = "imperial"))
#' # The numbers, from the csv form
#' sg <- read.csv(text = stability_report(mass = 175, diameter = 0.308, length = 1.24,
#'                                        twist_rate = 10, velocity = 2650,
#'                                        units = "imperial", format = "csv"))
#' sg[c("sg", "status", "min_twist_sg1.5")]
#' # A tipped 178 gr .308, 1.40 in long with a 0.12 in plastic tip: Sg 1.73 without the
#' # tip correction, 2.05 with it
#' cat(stability_report(mass = 178, diameter = 0.308, length = 1.40, twist_rate = 10,
#'                      velocity = 2650, units = "imperial"))
#' cat(stability_report(mass = 178, diameter = 0.308, length = 1.40, twist_rate = 10,
#'                      velocity = 2650, units = "imperial", plastic_tip_length = 0.12))
#' @export
stability_report <- function(mass,
                             diameter,
                             length,
                             twist_rate,
                             velocity,
                             temperature = NULL,
                             pressure = NULL,
                             altitude = 0,
                             units = c("metric", "imperial"),
                             format = c("table", "json", "csv"),
                             plastic_tip_length = 0) {
  units <- match.arg(units)
  format <- match.arg(format)
  if (is.null(plastic_tip_length)) plastic_tip_length <- 0
  len_unit <- if (identical(units, "imperial")) "in" else "mm"
  # The engine refuses a length that is not a finite length above 0 (0.54.0; 0.53.0 printed
  # an Sg of 0, or a negative one), and a tip the bullet cannot carry: say so in R's names.
  if (is.numeric(length) && length(length) == 1L) {
    why <- rust_bullet_length_refusal(as.double(length))
    if (!is.null(why)) {
      stop(sprintf("stability_report(): length = %s %s: %s", format(length, digits = 15),
                   len_unit, why), call. = FALSE)
    }
  }
  .refuse_plastic_tip(plastic_tip_length, length, len_unit,
                      length_name = "length", fn = "stability_report()")
  rust_terminal_stability(
    mass, diameter, length, plastic_tip_length, twist_rate, velocity,
    temperature, pressure, altitude, units, format
  )
}
