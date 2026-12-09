#' Wind segments: wind that changes with range
#'
#' Several functions take `wind_segments` (or `segments`): wind that changes along the
#' bullet's path, the engine's `WindSock`. Give a `data.frame` with one row per segment, or
#' a list of segments, each a named list with the same fields. The CLI's `--wind-segment
#' SPEED:ANGLE:UNTIL` makes the same thing (see [parse_wind_segment()]).
#'
#' @section Fields:
#' * `speed_kmh`: horizontal wind speed in km/h (0 or more).
#' * `angle_deg`: the direction the wind blows FROM, in degrees: 0 = headwind (from the
#'   target), 90 = from the right, 180 = tailwind, 270 = from the left.
#' * `until_m`: the downrange distance in metres where this segment ends (greater than 0).
#' * `vertical_mps` (optional, default 0): vertical wind in m/s, positive up.
#'
#' The fields carry their units in their names and are read in those units even when the
#' function's `units` is `"imperial"`. A field with no unit in its name, such as `speed`,
#' is an error. To convert: mph × 1.609344 = km/h, yards × 0.9144 = metres, and
#' m/s × 3.6 = km/h.
#'
#' @section Which segment applies where:
#' The segments are sorted by `until_m`. Each one applies from where the previous one ends
#' (the first from the muzzle) up to its own `until_m`; the wind changes in a step at each
#' boundary, with no blending. Beyond the last `until_m` there is no wind, so make the last
#' segment reach past the farthest range you solve. With `wind_segments` given,
#' [solve_trajectory()] flies them instead of its `wind` argument.
#'
#' @section Wind vectors:
#' Functions that return a wind vector, such as `WindSockHandle$vector_for_range()`, give
#' `c(x, y, z)` in m/s: `x` downrange (negative = a headwind), `y` up, `z` to the right
#' (negative = blowing toward the left). A 10 mph wind from the right is `c(0, 0, -4.47)`.
#'
#' @examples
#' # 10 mph from the right out to 500 yd, then 5 mph from the left out to 1100 yd.
#' segs <- data.frame(speed_kmh = c(10, 5) * 1.609344, angle_deg = c(90, 270),
#'                    until_m = c(500, 1100) * 0.9144)
#' load <- ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100)
#' traj <- solve_trajectory(load, wind_segments = segs, max_range = 1000,
#'                          units = "imperial", auto_zero = TRUE)
#' tail(traj$points[c("x", "z")], 1)   # z < 0: left
#' ws <- wind_sock(segs)
#' round(ws$vector_for_range(200), 3)   # metres downrange
#' @name wind_segments
NULL

#' Create a `WindSock`: wind that changes with range
#'
#' Builds the engine's `WindSock` from wind segments, so you can check the wind it will fly
#' at any range. [solve_trajectory()] takes the same segments directly through its
#' `wind_segments` argument; you do not need a `WindSock` to solve with segments.
#'
#' @param segments A `data.frame` with one row per segment, or a list of segments, with
#'   `speed_kmh` (km/h), `angle_deg` (degrees the wind blows FROM: 0 = headwind, 90 = from
#'   the right), `until_m` (metres downrange where the segment ends) and optional
#'   `vertical_mps` (m/s, positive up). See [wind_segments] for the full definition; the
#'   units are fixed whatever unit system you use elsewhere.
#' @return A `"WindSockHandle"` with two methods:
#'   * `$vector_for_range(range_m)`: the wind at `range_m` metres downrange, as
#'     `c(x, y, z)` in m/s (`x` downrange, `y` up, `z` right; see [wind_segments]).
#'     Beyond the last segment it is `c(0, 0, 0)`.
#'   * `$max_speed_mps()`: the strongest wind among the segments, in m/s.
#' @examples
#' ws <- wind_sock(data.frame(speed_kmh = 10 * 1.609344, angle_deg = 90,
#'                            until_m = 1000 * 0.9144))
#' round(ws$vector_for_range(100), 3)
#' ws$max_speed_mps()
#' @seealso [wind_segments], [solve_trajectory()]
#' @export
wind_sock <- function(segments) {
  WindSockHandle$new(segments)
}

#' Create a 3D `WindField` handle (`constant`, `profile`, `log`, or `ekman`)
#'
#' A wind field gives the wind at a point in space. Use it to see how the wind changes with
#' height. It is for inspection: no other function in this package takes a `WindFieldHandle`.
#' For wind that changes with distance downrange, use [wind_segments] instead.
#'
#' All fields share one frame. Positions are `c(x, y, z)` in metres: `x` downrange, `y` up
#' (the height), `z` to the right. Winds come back as `c(x, y, z)` in m/s, the velocity of
#' the AIR, so a wind blowing FROM the right (direction 90) is `c(0, 0, -speed)`: `z` is
#' negative when the air moves to the left. Directions are in degrees, as the wind blows
#' FROM: 0 = headwind, 90 = from the right, 180 = tailwind, 270 = from the left. Every field
#' here depends only on the height `y`; the time, `x` and `z` are ignored, and the vertical
#' wind is 0 (except for `"constant"`).
#'
#' @param type One of `"constant"`, `"profile"`, `"log"`, `"ekman"`.
#' @param ... The settings for the chosen `type`. All are numbers, one value each, except
#'   `levels`.
#'   * `"constant"`: the same wind everywhere. `wx`, `wy`, `wz` are the air velocity in m/s
#'     along downrange, up and right (default 0 each). `wx` > 0 is a tailwind, `wy` > 0 an
#'     updraft, `wz` > 0 air moving right (a wind from the left).
#'   * `"profile"`: a wind measured at several heights (a sounding). `levels` is a
#'     `data.frame` (or a list of lists) with one row per height and these columns, all
#'     required: `altitude_m` (height in metres; each must be different, any order),
#'     `speed_mps` (horizontal speed in m/s, 0 or more) and `direction_from_deg` (degrees,
#'     wind FROM). Between two levels the speed changes in a straight line and the direction
#'     turns the short way round; below the lowest level and above the highest the nearest
#'     level's wind holds.
#'   * `"log"`: the wind rises with height in a logarithmic curve. All four are required:
#'     `reference_speed_mps` (the speed at the reference height, m/s, 0 or more),
#'     `reference_height_m` (metres, above 0), `roughness_m` (the ground roughness `z0` in
#'     metres, above 0 and below the reference height; 0.03 is short grass) and
#'     `direction_from_deg` (degrees, wind FROM). The speed is 0 at or below `roughness_m`.
#'     `y` must be the height above the ground (see `height_offset_m`).
#'   * `"ekman"`: the wind turns and strengthens with height (the Ekman spiral). All four
#'     are required: `geostrophic_mps` (the steady wind high above the ground, m/s, 0 or
#'     more), `latitude_deg` (degrees, not 0 and between -90 and 90; its sign sets which way
#'     the wind turns), `eddy_viscosity_m2s` (how strongly the air mixes, m^2/s, above 0)
#'     and `direction_from_deg` (degrees, the direction the high wind blows FROM). The wind
#'     is 0 at the ground. `y` must be the height above the ground.
#' @param height_offset_m Optional number, in metres. The field is read at `y + height_offset_m`
#'   instead of `y`. Use it when your `y = 0` is not the datum the field's heights use. For
#'   example, if `y = 0` is the bore and the bore is 1.5 m above the ground, give `1.5` to
#'   a `"log"` or `"ekman"` field so it sees the height above the ground. It can be applied
#'   only once, and the value must be finite.
#' @return A `"WindFieldHandle"`, an object you call with `$`. It has three methods:
#'   * `$wind(time_s, pos)`: the wind at the position `pos = c(x, y, z)` in metres, as
#'     `c(x, y, z)` in m/s. `time_s` (seconds) is accepted but does not change the answer.
#'   * `$wind_at_altitudes(altitudes_m)`: the wind at each height in `altitudes_m` (metres)
#'     as a `data.frame` with columns `altitude_m` (the heights you gave), `wx`, `wy` and
#'     `wz` (the wind in m/s along downrange, up and right).
#'   * `$with_height_offset(offset_m)`: a new handle that reads the field `offset_m` metres
#'     higher (the same as `height_offset_m`). It is an error if an offset is already set.
#' @examples
#' # 10 mph from the right (90), measured 10 m above short grass
#' f <- wind_field("log", reference_speed_mps = 10 * 0.44704, reference_height_m = 10,
#'                 roughness_m = 0.03, direction_from_deg = 90)
#' round(f$wind_at_altitudes(c(1, 2, 10, 50)), 3)   # wz < 0: the air moves left
#' # With y = 0 at a bore 1.5 m above the ground: the wind 500 m downrange, at the bore
#' fb <- f$with_height_offset(1.5)
#' round(fb$wind(0, c(500, 0, 0)), 3)               # m/s
#' # A sounding at three heights
#' snd <- data.frame(altitude_m = c(0, 100, 300), speed_mps = c(3, 6, 9),
#'                   direction_from_deg = c(90, 100, 120))
#' round(wind_field("profile", levels = snd)$wind_at_altitudes(c(50, 200)), 3)
#' @export
wind_field <- function(type = c("constant", "profile", "log", "ekman"),
                       ...,
                       height_offset_m = NULL) {
  type <- match.arg(type)
  args <- list(...)
  needed <- switch(
    type,
    constant = character(0),
    profile = "levels",
    log = c("reference_speed_mps", "reference_height_m", "roughness_m", "direction_from_deg"),
    ekman = c("geostrophic_mps", "latitude_deg", "eddy_viscosity_m2s", "direction_from_deg")
  )
  absent <- needed[!needed %in% names(args)]
  if (length(absent) > 0L) {
    stop(sprintf("wind_field(\"%s\") needs %s", type, paste(absent, collapse = ", ")),
         call. = FALSE)
  }
  handle <- switch(
    type,
    constant = WindFieldHandle$constant(args[["wx"]] %||% 0, args[["wy"]] %||% 0, args[["wz"]] %||% 0),
    profile = WindFieldHandle$profile(args[["levels"]]),
    log = WindFieldHandle$log_profile(
      args[["reference_speed_mps"]], args[["reference_height_m"]],
      args[["roughness_m"]], args[["direction_from_deg"]]
    ),
    ekman = WindFieldHandle$ekman_profile(
      args[["geostrophic_mps"]], args[["latitude_deg"]],
      args[["eddy_viscosity_m2s"]], args[["direction_from_deg"]]
    )
  )
  if (!is.null(height_offset_m)) {
    handle <- handle$with_height_offset(height_offset_m)
  }
  handle
}

#' Convert wind speed, direction (radians), and vertical speed to a 3D wind vector
#'
#' Note that the direction is in RADIANS here. The segment functions take degrees.
#'
#' @param speed_mps Horizontal wind speed, in m/s.
#' @param direction_rad The direction the wind blows FROM, in radians: `0` = headwind,
#'   `pi/2` = from the right, `pi` = tailwind, `3 * pi / 2` = from the left.
#' @param vertical_mps Vertical wind, in m/s. Positive is an updraft. Default 0.
#' @return A numeric vector `c(wx, wy, wz)`, the velocity of the air in m/s: `wx` along
#'   downrange (negative is a headwind), `wy` up, `wz` to the right (negative is air moving
#'   left). `wx = -speed_mps * cos(direction_rad)`, `wy = vertical_mps` and
#'   `wz = -speed_mps * sin(direction_rad)`. A 10 m/s wind from the right,
#'   `wind_vector(10, pi / 2)`, is `c(0, 0, -10)`.
#' @examples
#' # 10 mph from the right: convert mph to m/s and degrees to radians
#' round(wind_vector(speed_mps = 10 * 0.44704, direction_rad = 90 * pi / 180), 3)
#' # A 5 m/s headwind with a 1 m/s updraft
#' round(wind_vector(5, direction_rad = 0, vertical_mps = 1), 3)
#' @export
wind_vector <- function(speed_mps, direction_rad, vertical_mps = 0) {
  rust_wind_vector(speed_mps, direction_rad, vertical_mps)
}

#' Validate a table/list of wind segments
#'
#' @param segments A `data.frame` or list of wind segments: `speed_kmh`, `angle_deg`,
#'   `until_m` and optional `vertical_mps`, as defined in [wind_segments].
#' @return `TRUE` if valid; raises an error otherwise.
#' @examples
#' # 10 mph from the right out to 500 yd, then 5 mph from the left out to 1100 yd.
#' # The fields are km/h and metres, whatever unit system you use elsewhere.
#' segs <- data.frame(speed_kmh = c(10, 5) * 1.609344, angle_deg = c(90, 270),
#'                    until_m = c(500, 1100) * 0.9144)
#' validate_wind_segments(segs)
#' # A speed with no unit in its name is refused
#' try(validate_wind_segments(data.frame(speed = 10, angle_deg = 90, until_m = 500)))
#' @export
validate_wind_segments <- function(segments) {
  rust_validate_wind_segments(segments)
}

#' Parse a CLI-style wind segment specification string
#'
#' @param spec Wind segment string, `SPEED:ANGLE:UNTIL[:VERTICAL]`, as the CLI's `--wind-segment`
#'   (e.g. `"10:90:500"`, `"10:3oc:500"`, `"10:10h30:500:1"`). The angle is degrees or a clock
#'   position (`3oc`, `10h30`).
#' @param imperial Logical; if `TRUE`, SPEED is mph and UNTIL is yards, as the CLI with
#'   `--units imperial`; otherwise m/s and metres. The angle is the direction the wind blows
#'   FROM (0 = headwind, 90 or `3oc` = from the right), and VERTICAL is always m/s.
#' @return One segment in [wind_segments] form: a named list with `speed_kmh`, `angle_deg`,
#'   `until_m`, `vertical_mps`,
#'   `has_explicit_vertical` (a 4th, vertical field was given) and `angle_was_clock` (the
#'   angle was written as a clock position).
#' @examples
#' # The CLI's --wind-segment 10:90:500 with --units imperial: 10 mph from the right
#' # out to 500 yd. The result is in km/h and metres.
#' s <- parse_wind_segment("10:90:500", imperial = TRUE)
#' s$speed_kmh / 1.609344   # back to mph
#' s$until_m / 0.9144       # back to yards
#' # Metric (m/s and metres), a clock-position angle and a 1 m/s updraft
#' str(parse_wind_segment("4:3oc:400:1"))
#' @export
parse_wind_segment <- function(spec, imperial = FALSE) {
  rust_parse_wind_segment(spec, isTRUE(imperial))
}

#' Parse a wind direction token (degrees, or a clock position like `"3oc"` or `"10h30"`)
#'
#' Turns what a shooter might write into degrees, wind FROM: 0 = headwind, 90 = from the
#' right, 180 = tailwind, 270 = from the left.
#'
#' @param token A string with one direction, in one of these forms:
#'   * a number, always degrees: `"90"`. It is returned as written, not wrapped into 0 to
#'     360 (`"450"` gives 450, `"-90"` gives -90);
#'   * a clock position with an hour from 1 to 12, as `"3oc"` or as hour, `h`, minutes
#'     (`"10h30"`; minutes 0 to 59). Upper and lower case both work. The clock is as seen
#'     by the shooter, with 12 o'clock straight ahead (a headwind): `"12oc"` is 0, `"3oc"`
#'     is 90, `"6oc"` is 180, `"9oc"` is 270 and `"10h30"` is 315. Each hour is 30 degrees
#'     and each minute is half a degree.
#' @param standalone Logical. If `TRUE`, the colon form `"10:30"` (hour:minutes, 315
#'   degrees) is also accepted. It is off by default because in a wind segment such as
#'   `"10:30:500"` a colon separates the fields, so `10:30` there means speed 10, angle 30.
#' @return A named list with `degrees` (the direction in degrees, wind FROM) and `was_clock`
#'   (`TRUE` if it was written as a clock position).
#' @examples
#' parse_wind_direction("3oc")$degrees     # from the right
#' parse_wind_direction("10h30")$degrees   # from the front left
#' str(parse_wind_direction("270"))        # plain degrees
#' parse_wind_direction("10:30", standalone = TRUE)$degrees
#' @export
parse_wind_direction <- function(token, standalone = FALSE) {
  rust_parse_wind_direction(token, isTRUE(standalone))
}

#' Convert a compass wind bearing to shooter-relative angle
#'
#' A weather report gives the wind as a compass bearing. The segment and card functions
#' want it relative to the shot. This subtracts the shot's bearing: the result is the
#' wind-FROM angle you can give them (0 = headwind, 90 = from the right, 180 = tailwind,
#' 270 = from the left). For example, a wind from the east (90) on a shot fired due north
#' (0) is from the right: `compass_to_shooter_bearing(90, 0)` is 90.
#'
#' @param bearing A single number: the compass bearing the wind blows FROM, measured
#'   clockwise from north (0 = north, 90 = east). In degrees, or in radians if
#'   `radians = TRUE`.
#' @param shot_azimuth A single number: the compass bearing you are shooting TOWARD, in the
#'   same unit as `bearing`.
#' @param radians Logical. `TRUE` if `bearing` and `shot_azimuth` are in radians and the
#'   result should be too; `FALSE` (the default) for degrees.
#' @return A single number, `bearing - shot_azimuth` wrapped into 0 up to (not including)
#'   360 degrees, or 0 up to `2 * pi` radians. It is the angle the wind blows FROM, relative
#'   to the shot, in the unit you gave.
#' @examples
#' # A wind from the east (90) on a shot fired due north (0): from the right
#' compass_to_shooter_bearing(bearing = 90, shot_azimuth = 0)
#' # A wind from the southwest (225), shooting west-northwest (300): from the front left
#' rel <- compass_to_shooter_bearing(225, 300)
#' rel
#' # Use it as a wind segment's angle: 8 mph out to 1000 yd
#' data.frame(speed_kmh = 8 * 1.609344, angle_deg = rel, until_m = 1000 * 0.9144)
#' @export
compass_to_shooter_bearing <- function(bearing, shot_azimuth, radians = FALSE) {
  rust_compass_bearing_to_shooter_relative(bearing, shot_azimuth, isTRUE(radians))
}

#' Boundary-layer wind-shear speed ratio vs. height above launch
#'
#' Near the ground the wind is slower than higher up. This gives the factor by which a
#' wind measured near the ground is multiplied at a given height. The engine uses it to
#' strengthen the wind for a bullet that climbs well above the muzzle. It treats the wind
#' you give as the wind the bullet already feels near the ground and never weakens it, so
#' the ratio is never below 1.
#'
#' The model is fixed: the wind is read at a 10 m reference height over short grass
#' (roughness 0.03 m). The height used is `height_rel_launch_m` plus an assumed 1.5 m for
#' the bore's height above the ground. For example, at 10 m above the launch point the
#' logarithmic ratio is about 1.024 and the power-law ratio about 1.020.
#'
#' @param height_rel_launch_m Numeric vector of heights above the launch point (the muzzle),
#'   in metres. Negative is below it.
#' @param model `"logarithmic"` (the default), `"power_law"` (exponent 1/7), or one of
#'   `"none"`, `"ekman_spiral"`, `"custom_layers"`, which have no ratio of this kind and
#'   always give 1. The Ekman model's wind also turns with height and depends on the latitude,
#'   so no single ratio describes it: below the top of its surface layer it is the
#'   `"logarithmic"` ratio, and [wind_shear_at_altitude()] with a `latitude_deg` gives it at
#'   any height. Any case, and the CLI's `--wind-shear-model` aliases are read too:
#'   `"log"`; `"power-law"`, `"powerlaw"`, `"power"` and `"exponential"`; `"ekman-spiral"`,
#'   `"ekmanspiral"` and `"ekman"`; `"custom-layers"`, `"customlayers"` and `"custom"`.
#'   Another name is an error.
#' @return A numeric vector, the same length as `height_rel_launch_m`: the multiplier for
#'   the wind speed at each height (a plain number, no unit; 1 or more). An `NA` height
#'   gives `NA`.
#' @examples
#' # How much stronger the wind is 10, 50 and 100 m above the muzzle
#' boundary_layer_speed_ratio(c(10, 50, 100))
#' boundary_layer_speed_ratio(c(10, 50, 100), model = "power_law")
#' # A 10 mph wind, 50 m above the muzzle, in mph
#' 10 * boundary_layer_speed_ratio(50)
#' @export
boundary_layer_speed_ratio <- function(height_rel_launch_m, model = "logarithmic") {
  rust_boundary_layer_speed_ratio(as.double(height_rel_launch_m), model)
}

#' Evaluate a `WindShearProfile` across altitudes
#'
#' Gives the wind at several heights above the ground, for a wind you describe at the
#' surface plus a model of how it changes with height. Unlike
#' [boundary_layer_speed_ratio()], the heights here are heights above the GROUND, used as
#' given, and the wind is not kept at or above the surface wind.
#'
#' @param profile A named list. Every field is optional; a missing one takes the default
#'   shown. An empty list gives no wind at all.
#'   * `model`: how the wind changes with height. `"none"` (default; the surface wind at
#'     every height), `"logarithmic"` (or `"log"`), `"power_law"` (or `"power-law"`,
#'     `"powerlaw"`, `"power"`, `"exponential"`), `"ekman_spiral"` (or `"ekman-spiral"`,
#'     `"ekmanspiral"`, `"ekman"`) or `"custom_layers"` (or `"custom-layers"`,
#'     `"customlayers"`, `"custom"`): every name the CLI's `--wind-shear-model` takes, and a
#'     few more. Any case. Another name is an error.
#'   * `surface_wind`: the wind at the surface, a list with `speed_mps` (m/s, default 0)
#'     and `direction_deg` (degrees, wind FROM: 0 = headwind, 90 = from the right; default
#'     0). It may also hold `altitude_m`, which is not used. The surface wind is what the
#'     models below scale.
#'   * `reference_height`: the height, in metres, at which `surface_wind` was measured.
#'     Default 10. Used by `"logarithmic"` and `"power_law"`.
#'   * `roughness_length`: the ground roughness `z0`, in metres. Default 0.03 (short
#'     grass). Used by `"logarithmic"`: the wind is 0 at or below this height.
#'   * `power_exponent`: the exponent for `"power_law"`, no unit. Default 1/7 (about
#'     0.143). The wind is 0 at or below 0 m.
#'   * `latitude_deg`: for `"ekman_spiral"`, the latitude in degrees, positive north. It
#'     sets the Ekman layer's depth, its geostrophic wind and which way it turns. Required
#'     (unless `geostrophic_wind` is given), at least 5 degrees from the equator.
#'   * `"ekman_spiral"` is the engine's (and the CLI's) boundary layer: `surface_wind` is the
#'     wind at `reference_height`; up to the top of the surface layer (a tenth of the layer's
#'     depth: 104.5 m for a 10 mph wind at 45 degrees) the wind is the `"logarithmic"`
#'     profile, and above it an Ekman spiral turns and strengthens it to the geostrophic wind at
#'     the top of the layer (1045 m), veering (clockwise) north of the equator and backing
#'     south of it, and holds it above.
#'   * `geostrophic_wind`: for `"ekman_spiral"`, the top of the boundary layer given instead
#'     of the latitude, a list like `surface_wind`: `speed_mps` the geostrophic wind,
#'     `direction_deg` the direction it blows FROM and `altitude_m` the layer's depth (above
#'     0 m). Default: from the latitude.
#'   * `custom_layers`: for `"custom_layers"`, a `data.frame` (or list of lists) with
#'     columns `altitude_m` (metres), `speed_mps` (m/s) and `direction_deg` (degrees, wind
#'     FROM). The wind between layers is mixed in a straight line, component by component;
#'     below the first layer and above the last one it holds that layer's wind. Required: no
#'     layers, two at one height, or a negative or non-finite height or speed is an error.
#'
#'   An `"ekman_spiral"` profile without a usable latitude (or geostrophic wind) or a
#'   `"custom_layers"` profile without valid layers is an error, here and in
#'   [wind_shear_sock_vector()].
#' @param altitudes_m Numeric vector of heights above the ground, in metres.
#' @return A `data.frame`, one row per altitude, with columns `altitude_m` (the heights you
#'   gave), `wx` (m/s along downrange; negative is a headwind), `wy` (m/s up; always 0) and
#'   `wz` (m/s to the right; negative is air moving left, a wind from the right). A wind
#'   from the right of 5 m/s is `wz = -5`.
#' @examples
#' # 10 mph from the right, measured at 10 m over short grass
#' surface <- list(speed_mps = 10 * 0.44704, direction_deg = 90)
#' w <- wind_shear_at_altitude(list(model = "logarithmic", surface_wind = surface),
#'                             altitudes_m = c(2, 10, 50, 100))
#' round(w, 3)
#' round(sqrt(w$wx^2 + w$wz^2) / 0.44704, 2)   # speed at each height, mph
#' # The Ekman spiral at 45 degrees north also turns the wind higher up
#' ek <- list(model = "ekman_spiral", surface_wind = surface, latitude_deg = 45)
#' round(wind_shear_at_altitude(ek, c(10, 500, 1045)), 3)
#' @export
wind_shear_at_altitude <- function(profile, altitudes_m) {
  rust_wind_shear_at_altitude(profile, as.double(altitudes_m))
}

#' Compute the 3D wind vector at a 3D projectile position with optional wind shear
#'
#' The wind at one point of the bullet's path, as the trajectory solvers fly it (engine
#' 0.53.0's `try_get_wind_at_position`): the segment that covers the downrange distance `x`,
#' changed for height by the wind shear model. Beyond the last segment the wind is
#' `c(0, 0, 0)`.
#'
#' @param position A numeric vector `c(x, y, z)` in metres: `x` the distance downrange (it
#'   picks the segment: a segment applies up to, but not including, its `until_m`), `y` the
#'   height above the muzzle (used only for the shear) and `z` the sideways position, to the
#'   right (not used).
#' @param wind_segments Wind segments (`speed_kmh`, `angle_deg`, `until_m`, optional
#'   `vertical_mps`); see [wind_segments].
#' @param enable_wind_shear Logical. If `TRUE`, the horizontal wind is changed for height by
#'   `wind_shear_model` at height `y` plus an assumed 1.5 m for the bore's height above the
#'   ground. The vertical wind is not changed. Default `FALSE`.
#' @param wind_shear_model Model name: `"logarithmic"` (or `"log"`), `"power_law"` (or
#'   `"power-law"`, `"powerlaw"`, `"power"`, `"exponential"`), `"ekman_spiral"` (or
#'   `"ekman-spiral"`, `"ekmanspiral"`, `"ekman"`), `"custom_layers"` (or `"custom-layers"`,
#'   `"customlayers"`, `"custom"`) or `"none"`, any case: every name the CLI's
#'   `--wind-shear-model` takes, and a few more. Any other name is an error, in the engine's
#'   words, whether or not the shear is on. Used only when `enable_wind_shear` is `TRUE`:
#'   * `"logarithmic"` and `"power_law"` scale the wind by the boundary-layer ratio of
#'     [boundary_layer_speed_ratio()], never below the entered wind.
#'   * `"ekman_spiral"` needs `latitude_deg`. Up to the top of its surface layer (104.5 m above
#'     the ground for a 10 mph wind at 45 degrees) it is the `"logarithmic"` wind; above, it
#'     turns and strengthens the wind toward the geostrophic wind, as the solvers fly it.
#'   * `"custom_layers"` needs `wind_layers` and replaces the horizontal wind with theirs,
#'     interpolated at the height; the segments must then be calm (speed 0), as the layers
#'     are the wind.
#'   * `"none"` leaves the wind as the segment gives it.
#' @param shooter_altitude_m Site altitude above sea level, in metres. It is accepted but
#'   not used: the shear depends on the height above the ground, not above sea level.
#' @param latitude_deg The shooter's latitude, in degrees (north positive, -90 to 90), for
#'   `"ekman_spiral"`, which needs it at least 5 degrees from the equator: the turn of the
#'   wind follows from the Coriolis parameter there. Default `NULL`. Not read by the other
#'   models.
#' @param wind_layers The winds by height `"custom_layers"` flies: a `data.frame` with the
#'   columns `altitude_m` (metres above the ground), `speed_mps` (m/s) and `direction_deg`
#'   (degrees the wind blows FROM: 0 = headwind, 90 = from the right), one row per layer, as
#'   [fast_integrate()]'s `params$wind_layers`. Default `NULL`. Layers with another model, or
#'   with the shear off, are an error.
#' @return A numeric vector `c(x, y, z)`, the velocity of the air in m/s: `x` downrange
#'   (negative is a headwind), `y` up (the segment's `vertical_mps`), `z` to the right
#'   (negative is air moving left, a wind from the right). A 10 m/s wind from the right is
#'   `c(0, 0, -10)`. It is an error, in the engine's words, when the model cannot be flown as
#'   asked: `"ekman_spiral"` without a latitude (or within 5 degrees of the equator),
#'   `"custom_layers"` without valid layers or beside a segment that blows, or layers with
#'   another model.
#' @examples
#' # 10 mph from the right out to 500 yd, then 5 mph from the left out to 1100 yd
#' segs <- data.frame(speed_kmh = c(10, 5) * 1.609344, angle_deg = c(90, 270),
#'                    until_m = c(500, 1100) * 0.9144)
#' round(wind_at_position(c(300, 0, 0), segs), 3)    # 300 m: from the right
#' round(wind_at_position(c(600, 0, 0), segs), 3)    # 600 m: from the left
#' round(wind_at_position(c(1200, 0, 0), segs), 3)   # past the last segment: calm
#' # 10 m above the muzzle, with the logarithmic shear
#' round(wind_at_position(c(300, 10, 0), segs, enable_wind_shear = TRUE), 3)
#' # 300 m above the muzzle at 45 degrees north: the Ekman wind has turned and strengthened
#' round(wind_at_position(c(300, 300, 0), segs, enable_wind_shear = TRUE,
#'                        wind_shear_model = "ekman_spiral", latitude_deg = 45), 3)
#' # Layers by height over calm segments
#' calm <- data.frame(speed_kmh = 0, angle_deg = 0, until_m = 2000)
#' layers <- data.frame(altitude_m = c(0, 50), speed_mps = c(2, 6), direction_deg = 90)
#' wind_at_position(c(300, 23.5, 0), calm, enable_wind_shear = TRUE,
#'                  wind_shear_model = "custom_layers", wind_layers = layers)
#' @export
wind_at_position <- function(position,
                             wind_segments,
                             enable_wind_shear = FALSE,
                             wind_shear_model = "logarithmic",
                             shooter_altitude_m = 0,
                             latitude_deg = NULL,
                             wind_layers = NULL) {
  rust_wind_at_position(
    as.double(position), wind_segments, isTRUE(enable_wind_shear),
    wind_shear_model, shooter_altitude_m,
    if (is.null(latitude_deg)) NULL else as.double(latitude_deg), wind_layers
  )
}

#' Evaluate `WindShearWindSock` at a 3D position
#'
#' The wind at one point of the bullet's path when wind segments are combined with a wind
#' shear profile: the segment that covers the downrange distance, changed for height by the
#' profile.
#'
#' @param segments_mps A `data.frame` with the columns `speed_mps`, `angle_deg` and
#'   `until_m` (a list of rows is refused), or `NULL` for none: like [wind_segments] but
#'   with the speed in m/s (`speed_mps`): `angle_deg` is the direction the wind blows FROM
#'   (0 = headwind, 90 = from the right) and `until_m` the metres downrange where each
#'   segment ends.
#' @param shear_profile Optional `WindShearProfile` list, as for [wind_shear_at_altitude()].
#'   `NULL` (the default) gives the segment's wind unchanged at every height.
#'   A `"logarithmic"` or `"power_law"` profile scales the segment's wind by the profile's
#'   speed ratio at that height (never below 1). The ratio comes from the profile's own
#'   `surface_wind`, so give it one with a speed above 0: without it the ratio is 1 and the
#'   wind is not scaled.
#'   An `"ekman_spiral"` profile scales and turns the segment's wind (or `surface_wind`, where
#'   no segment blows) as the solvers do, and needs its `latitude_deg` (or a
#'   `geostrophic_wind`); a `"custom_layers"` profile replaces the horizontal wind with its
#'   layers. Either one without them is an error.
#' @param shooter_altitude_m Site altitude above sea level, in metres. It is accepted but
#'   not used: the shear depends on the height above the ground, not above sea level.
#' @param position A numeric vector `c(x, y, z)` in metres: `x` the distance downrange (it
#'   picks the segment), `y` the height above the muzzle (the profile adds an assumed 1.5 m
#'   for the bore's height above the ground) and `z` the sideways position (not used).
#' @return A numeric vector `c(x, y, z)`, the velocity of the air in m/s: `x` downrange
#'   (negative is a headwind), `y` up (always 0 here) and `z` to the right (negative is air
#'   moving left, a wind from the right).
#' @examples
#' # 10 mph from the right out to 1000 m, with the speed in m/s
#' segs <- data.frame(speed_mps = 10 * 0.44704, angle_deg = 90, until_m = 1000)
#' round(wind_shear_sock_vector(segs, position = c(300, 0, 0)), 3)   # no profile
#' # A logarithmic profile, 100 m above the muzzle: a stronger wind
#' prof <- list(model = "logarithmic",
#'              surface_wind = list(speed_mps = 10 * 0.44704, direction_deg = 90))
#' round(wind_shear_sock_vector(segs, prof, position = c(300, 100, 0)), 3)
#' # The Ekman spiral at 45 degrees north also turns it, 200 m above the muzzle
#' ek <- list(model = "ekman_spiral", latitude_deg = 45)
#' round(wind_shear_sock_vector(segs, ek, position = c(300, 200, 0)), 3)
#' @export
wind_shear_sock_vector <- function(segments_mps,
                                   shear_profile = NULL,
                                   shooter_altitude_m = 0,
                                   position = c(0, 0, 0)) {
  rust_wind_shear_sock_vector(segments_mps, shear_profile, shooter_altitude_m, as.double(position))
}

#' Parse a named wind-scenario set document
#'
#' A scenario set is a few named guesses at the wind, such as a low call and a high call.
#' [solve_robust_hold()] flies each one and shows the range of holds they span. This reads
#' the JSON text form and returns the same set as an R list.
#'
#' @param text One string of JSON text (not a file name). It holds:
#'   * `version`: must be `1`.
#'   * `scenarios`: a list of at most 8 scenarios, each with a unique, non-blank `name` and
#'     `segments`, a list of text segments in the CLI's form `SPEED:ANGLE:UNTIL[:VERTICAL]`
#'     (see [parse_wind_segment()]), for example `"5:90:400"`. The angle is degrees or a
#'     clock position, wind FROM (0 = headwind, 90 or `3oc` = from the right).
#'   * `nominal` (optional): the `name` of your best guess. It is only the baseline the
#'     report compares with; it is not weighted.
#'
#'   For example:
#'   `{"version": 1, "nominal": "low", "scenarios": [{"name": "low", "segments":
#'   ["5:90:400", "3:90:800"]}, {"name": "high", "segments": ["12:90:400", "9:270:800"]}]}`.
#' @param units `"metric"` (the default) or `"imperial"`. It sets the unit of SPEED and
#'   UNTIL in the text segments: m/s and metres for `"metric"`, mph and yards for
#'   `"imperial"`. The vertical field is always m/s.
#' @return A list with `version` (integer, 1), `nominal` (the name, or `NULL` if none) and
#'   `scenarios`, a list with one entry per scenario, in the order written. Each entry is a
#'   list with `name` and `segments`, a `data.frame` in the [wind_segments] form with
#'   `speed_kmh` (km/h), `angle_deg` (degrees, wind FROM), `until_m` (metres downrange where
#'   the segment ends) and `vertical_mps` (m/s, positive up). The units no longer depend on
#'   `units`. The list can be passed to [solve_robust_hold()].
#' @examples
#' # A low and a high wind call, written in mph and yards
#' txt <- '{"version": 1, "nominal": "low", "scenarios": [
#'   {"name": "low", "segments": ["5:90:400", "3:90:800"]},
#'   {"name": "high", "segments": ["12:90:400", "9:270:800"]}]}'
#' sc <- parse_wind_scenario_set(txt, units = "imperial")   # metric is the default
#' sc$nominal
#' high <- sc$scenarios[[2]]$segments
#' high                                               # km/h and metres
#' data.frame(mph = high$speed_kmh / 1.609344, until_yd = high$until_m / 0.9144)
#' @export
parse_wind_scenario_set <- function(text, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_wind_scenario_set(text, units)
}

#' Parse a target specification string (e.g. `"rect:18x30"`, `"circle:10"`)
#'
#' Reads a target the same way as [parse_target_size()] and every other function that takes
#' a target as text: a circle is given by its diameter, and a bare number is an error.
#'
#' @param spec A string, as the CLI's `hold-corridor --target`:
#'   * `WIDTHxHEIGHT` or `rect:WIDTHxHEIGHT`, for example `"18x30"`: `WIDTH` is the
#'     left-right size and `HEIGHT` the up-down size. `rectangle:` and `X` also work.
#'   * `circle:DIAMETER`, for example `"circle:10"`: the width of the whole circle (`circ:`
#'     also works).
#'
#'   The numbers must be above 0. They are in inches if `units` is `"imperial"` and in
#'   centimetres if `"metric"`.
#' @param units `"metric"` (the default) or `"imperial"`. It only sets the unit of the
#'   numbers in `spec`.
#' @return A list, with the sizes always in metres. For a rectangle: `shape` (`"rect"`),
#'   `width_m` (left-right) and `height_m` (up-down). For a circle: `shape` (`"circle"`) and
#'   `diameter_m` (the full width). It can be passed as `target` to [solve_robust_hold()].
#' @examples
#' # An 18 x 30 inch plate; the sizes come back in metres
#' str(parse_target_spec("rect:18x30", units = "imperial"))
#' # A 10 inch circle, and its diameter back in inches
#' parse_target_spec("circle:10", units = "imperial")$diameter_m / 0.0254
#' # Metric is the default: centimetres
#' str(parse_target_spec("50x50"))
#' @export
parse_target_spec <- function(spec, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_target_spec(spec, units)
}

#' Solve robust minimax hold corridors across named segmented-wind scenarios
#'
#' You have a few concrete guesses at the wind (a low call, a high call) and no way to say
#' which is likelier. This flies the bullet through each guess and reports, at each range,
#' how far apart the guesses put the bullet (the corridor) and the one hold that keeps the
#' worst case closest to the aim point (the minimax hold). It does not weigh the scenarios
#' or give probabilities; the corridor is only the span of the guesses you supplied.
#'
#' The rifle is zeroed once, in calm air, at `zero_distance_m`, and every scenario uses
#' that zero. A "mil" is a milliradian: 1 mil is 1 m at 1000 m, so a hold of `m` mil at
#' `r` metres is `m * r / 1000` metres on the target.
#'
#' @param scenarios The wind guesses, one of:
#'   * the list from [parse_wind_scenario_set()];
#'   * one string of JSON text in that function's format (the `units` argument then sets
#'     the unit of the SPEED and UNTIL in its segment text);
#'   * a list you build: `scenarios`, a list of at most 8 scenarios, each a list with a
#'     unique `name` and `segments` (wind segments as in [wind_segments], with the fixed
#'     units `speed_kmh`, `angle_deg`, `until_m`; a scenario needs at least one), plus
#'     optionally `nominal` (the `name` of your best guess; it is only the baseline for
#'     the comparison, never weighted) and `version` (1).
#' @param ranges_m Numeric vector of the ranges to report, in metres: at most 64, each above
#'   0, none repeated. The bullet must reach all of them.
#' @param target Optional target the corridor is judged against; `NULL` (the default) for
#'   none. Either a string `"rect:WIDTHxHEIGHT"` or `"circle:DIAMETER"`, in inches
#'   (imperial) or centimetres (metric), see [parse_target_spec()]; or a list as that
#'   function returns: `list(shape = "rect", width_m, height_m)` or
#'   `list(shape = "circle", diameter_m)`, in metres. A circle is given by its DIAMETER
#'   here, and a bare number is not accepted. The target decides which measure is minimized:
#'   with a rectangle, or with no target, each axis on its own; with a circle, the straight
#'   distance.
#' @param load A named list for the rifle and the air. Every field is optional; a missing
#'   one takes the default shown. The units are fixed (SI) whatever `units` is. Use exactly
#'   these names: a misspelt or unlisted name is not an error, it is just not read.
#'   * `muzzle_velocity_mps`: muzzle velocity, m/s. Default 800.
#'   * `bc`: ballistic coefficient, for `drag_model`, which must be given with it: a BC
#'     without its drag model is an error. Left out together with `drag_model`, 0.5 (G1).
#'   * `drag_model`: the drag model `bc` was published for: `"g1"`, `"g2"`, `"g5"`, `"g6"`,
#'     `"g7"`, `"g8"`, `"gi"`, `"gs"` or `"ra4"`; any case. Required with `bc`; the default
#'     `"g1"` goes only with the default BC. (The CLI's `hold-corridor` reads `-b` without
#'     `--drag-model` as G1.)
#'   * `mass_kg`: bullet mass, kg. Default 0.010886 (168 grains).
#'   * `diameter_m`: bullet diameter, metres. Default 0.00782.
#'   * `bullet_length_m`: bullet length, metres. Default: estimated from the mass and
#'     diameter.
#'   * `zero_distance_m`: the zero distance, metres. Default 100.
#'   * `sight_height_m`: the height of the sight above the bore, metres. Default 2 in
#'     (0.0508) if `units` is `"imperial"`, 50 mm (0.05) if `"metric"`.
#'   * `temperature_c`: temperature, degrees C. `pressure_hpa`: station pressure (a
#'     barometer reading at the site), hPa. A value you give flies as given at
#'     `altitude_m`. If you omit it, the standard atmosphere at `altitude_m` is used (15 C
#'     and 1013.25 hPa at sea level).
#'   * `humidity_pct`: relative humidity, a percentage from 0 to 100. Default 50.
#'   * `altitude_m`: site altitude above sea level, metres. Default 0.
#' @param format `NULL` (the default) for the structured list, `"table"` for a text report
#'   or `"json"` for the same report as JSON text (a character string).
#' @param units `"metric"` (the default) or `"imperial"`. It sets the unit of the SPEED and
#'   UNTIL in JSON text, of the numbers in a target string, the default sight height, and
#'   the distances and sizes printed by `format = "table"` (yards and inches, or metres and
#'   centimetres). Lists you build, `target` lists, `ranges_m` and `load` are not affected.
#' @return A list (or a string if `format` is set) with:
#'   * `version`: 1.
#'   * `ranges_m`: the ranges you asked for, metres, in your order.
#'   * `scenario_names`: the scenario names, sorted by name. Rows list the scenarios in
#'     this order, whatever order you gave them.
#'   * `nominal`: your nominal name; only present if you gave one.
#'   * `target`: your target as a list in metres; only present if you gave one.
#'   * `metric`: `"rectangular"` (each axis on its own: no target, or a rectangle) or
#'     `"circular"` (the straight distance: a circle).
#'   * `rows`: one list per range, in your order, with:
#'     * `range_m`: the range, metres.
#'     * `scenarios`: one list per scenario with `name`, `elevation_mil` and `windage_mil`.
#'       `elevation_mil` is how far the bullet is below the line of sight, as an angle:
#'       positive means hold UP. `windage_mil` is the wind drift as an angle: positive means
#'       the wind pushes the bullet to the RIGHT (a wind from the left) and negative to the
#'       left (a wind from the right). It is the drift itself, not the correction, so you
#'       aim the other way to cancel it.
#'     * `elevation_min_mil`, `elevation_max_mil`, `windage_min_mil`, `windage_max_mil`: the
#'       smallest and largest value over the scenarios, the corridor.
#'     * `minimax_elevation_mil`, `minimax_windage_mil`: the single point, in the same
#'       signs, that keeps the worst scenario as close as possible. For a rectangle it is
#'       the middle of the corridor on each axis; for a circle, the centre of the smallest
#'       circle that holds every scenario.
#'     * `worst_case_miss_mil`: how far the worst scenario is from that point, in mil: the
#'       larger of the two axes for a rectangle, the straight distance for a circle.
#'       `worst_case_elevation_miss_mil` and `worst_case_windage_miss_mil` give each axis on
#'       its own (always present).
#'     * `worst_case_scenario`: the name of the scenario farthest from that point (the first
#'       by name in a tie).
#'     * `nominal_worst_case_miss_mil`: the same worst-case distance if you held on the
#'       nominal scenario's point instead; only present if you gave a `nominal`.
#'     * `fits_target`: `TRUE` if holding at the minimax point puts every scenario inside
#'       the target at that range (touching the edge counts); only present if you gave a
#'       `target`.
#' @examples
#' txt <- paste0('{"version": 1, "nominal": "low", "scenarios": [',
#'               '{"name": "low", "segments": ["5:90:400", "3:90:800"]},',
#'               '{"name": "high", "segments": ["12:90:400", "9:270:800"]}]}')
#' sc <- parse_wind_scenario_set(txt, units = "imperial")
#' r <- solve_robust_hold(sc, ranges_m = c(300, 600), target = "rect:18x30",
#'                        load = list(muzzle_velocity_mps = 800, bc = 0.25,
#'                                    drag_model = "g7"), units = "imperial")
#' r$rows[[1]]$minimax_windage_mil
#' r$rows[[1]]$fits_target
#' @export
solve_robust_hold <- function(scenarios,
                              ranges_m,
                              target = NULL,
                              load = list(),
                              format = NULL,
                              units = c("metric", "imperial")) {
  units <- match.arg(units)
  .require_list_model(load, c("bc", "bc_value"), c("drag_model", "bc_type"))
  rust_solve_robust_hold(scenarios, as.double(ranges_m), target, load, format, units)
}
