# Engine 0.52.0 flies the "ekman_spiral" and "custom_layers" wind shear models, which through
# 0.51.0.1 flew the wind exactly as entered, bit-identical to "none". The numbers are the CLI's
# (engine 0.52.0) on the same load:
#   ballistics trajectory -v 2700 -b 0.475 -m 168 -d 0.308 --ignore-ground-impact
#     --angle A --max-range R [--wind-speed 10 --wind-direction D]
#     --enable-wind-shear --wind-shear-model M [--latitude L] [--wind-layer SPEED:ANGLE:HEIGHT]

shear_308 <- function(angle_deg, ...) {
  ballistic_inputs(muzzle_velocity = 2700, bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                   bullet_diameter = 0.308, sight_height = 2, muzzle_height = 60,
                   ground_threshold = -1e9, muzzle_angle = angle_deg * pi / 180, ...)
}
shear_points <- function(inputs, at_yd, wind = NULL) {
  tr <- solve_trajectory(inputs, wind = wind,
                         atmosphere = atmospheric_conditions(temperature = 59, pressure = 29.92),
                         units = "imperial", max_range = at_yd + 100)
  tr[["points"]]
}
# The lateral (yd) at `at_yd`, as the CLI's last row.
lateral_yd <- function(inputs, at_yd, wind = NULL) {
  pts <- shear_points(inputs, at_yd, wind)
  stats::approx(pts[["x"]], pts[["z"]], xout = at_yd)[["y"]] / 36
}
crosswind <- wind_conditions(10, pi / 2)
headwind <- wind_conditions(10, 0)
flat <- function(...) shear_308(2, enable_wind_shear = TRUE, ...)
lofted <- function(...) shear_308(10, enable_wind_shear = TRUE, ...)

test_that("ekman_spiral is the logarithmic profile, bit for bit, on a shot below its surface layer", {
  # The 2 degree shot's apex is 22 m, under the 104.5 m surface layer: CLI -4.6824 yd under
  # logarithmic and under ekman_spiral at --latitude 45 and -45.
  log_pts <- shear_points(flat(wind_shear_model = "logarithmic", latitude = 45), 1200, crosswind)
  for (lat in c(45, -45)) {
    expect_identical(shear_points(flat(wind_shear_model = "ekman_spiral", latitude = lat), 1200,
                                  crosswind), log_pts)
  }
  expect_equal(lateral_yd(flat(wind_shear_model = "ekman", latitude = 45), 1200, crosswind),
               -4.6824, tolerance = 0.0001 / 4.68)
})

test_that("ekman_spiral turns the wind above its surface layer: veering north, backing south", {
  # 10 degrees to 2500 yd (apex 260 m) into a 10 mph headwind: no lateral under logarithmic;
  # CLI -1.2951 yd at --latitude 45 (the wind aloft veers to come from the right) and +1.2951 at
  # --latitude -45.
  expect_equal(lateral_yd(lofted(wind_shear_model = "logarithmic"), 2500, headwind), 0)
  north <- lateral_yd(lofted(wind_shear_model = "ekman_spiral", latitude = 45), 2500, headwind)
  south <- lateral_yd(lofted(wind_shear_model = "ekman_spiral", latitude = -45), 2500, headwind)
  expect_equal(north, -1.2951, tolerance = 0.0001 / 1.3)
  expect_equal(south, 1.2951, tolerance = 0.0001 / 1.3)
  # The same shot in the 10 mph crosswind: CLI -29.9140 yd at 45 degrees north.
  expect_equal(lateral_yd(lofted(wind_shear_model = "ekman_spiral", latitude = 45), 2500,
                          crosswind), -29.9140, tolerance = 0.0001 / 29.9)

  # The profile at a height: logarithmic in the surface layer, then turned and strengthened to
  # the geostrophic wind, 8.55 m/s at 23.3 degrees for a 10 mph surface wind at 45 degrees.
  prof <- function(lat) {
    list(model = "ekman_spiral", latitude_deg = lat,
         surface_wind = list(speed_mps = 4.4704, direction_deg = 0))
  }
  log_prof <- list(model = "logarithmic", surface_wind = list(speed_mps = 4.4704, direction_deg = 0))
  expect_identical(wind_shear_at_altitude(prof(45), c(2, 10, 100)),
                   wind_shear_at_altitude(log_prof, c(2, 10, 100)))
  top <- function(lat) {
    w <- wind_shear_at_altitude(prof(lat), 2000)
    c(speed = sqrt(w[["wx"]]^2 + w[["wz"]]^2), from_deg = atan2(-w[["wz"]], -w[["wx"]]) * 180 / pi)
  }
  expect_equal(top(45)[["speed"]], 8.5541, tolerance = 0.0001 / 8.55)
  expect_equal(top(45)[["from_deg"]], 23.318, tolerance = 0.001 / 23.3)
  expect_equal(top(-45)[["from_deg"]], -23.318, tolerance = 0.001 / 23.3)

  # fast_integrate() and integrate_trajectory() fly it too, the same way round.
  state <- c(0, 1.524, 0, 823 * cos(pi / 18), 823 * sin(pi / 18), 0)
  head_seg <- data.frame(speed_kmh = 16.09344, angle_deg = 0, until_m = 5000)
  si <- function(...) {
    ballistic_inputs(bc_value = 0.475, bc_type = "G1", muzzle_velocity = 823,
                     bullet_mass = 0.010886, bullet_diameter = 0.0078232, muzzle_height = 1.524,
                     enable_wind_shear = TRUE, ...)
  }
  fast_z <- function(inp) {
    tr <- fast_integrate(inp, state, t_span = c(0, 8), horiz_m = 2286,
                         wind_segments = head_seg)[["trajectory"]]
    tr[["z"]][nrow(tr)]
  }
  expect_equal(fast_z(si(wind_shear_model = "logarithmic")), 0)
  expect_lt(fast_z(si(wind_shear_model = "ekman_spiral", latitude = 45)), -1)
  expect_identical(fast_z(si(wind_shear_model = "ekman_spiral", latitude = -45)),
                   -fast_z(si(wind_shear_model = "ekman_spiral", latitude = 45)))
  it_z <- function(...) {
    out <- integrate_trajectory(state, c(0, 7),
                                list(mass_kg = 0.010886, bc = 0.475, drag_model = "G1",
                                     bullet_diameter = 0.0078232, enable_wind_shear = TRUE,
                                     wind_segments = head_seg, ...))
    out[["z"]][nrow(out)]
  }
  expect_equal(it_z(wind_shear_model = "logarithmic"), 0)
  expect_lt(it_z(wind_shear_model = "ekman_spiral", latitude_deg = 45), 0)
  expect_gt(it_z(wind_shear_model = "ekman_spiral", latitude_deg = -45), 0)
})

test_that("ekman_spiral without a latitude, or near the equator, is the engine's error", {
  no_lat <- "wind shear model ekman_spiral needs the latitude"
  near <- "wind shear model ekman_spiral needs a latitude at least 5 degrees from the equator, not 3 degrees"
  expect_error(lateral_yd(flat(wind_shear_model = "ekman_spiral"), 1200, crosswind), no_lat,
               fixed = TRUE)
  expect_error(lateral_yd(flat(wind_shear_model = "ekman_spiral", latitude = 3), 1200, crosswind),
               near, fixed = TRUE)
  expect_error(lateral_yd(flat(wind_shear_model = "ekman", latitude = -3), 1200, crosswind),
               "not -3 degrees", fixed = TRUE)
  si <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", enable_wind_shear = TRUE,
                         wind_shear_model = "ekman")
  expect_error(fast_integrate(si, c(0, 0, 0, 800, 10, 0), t_span = c(0, 2)), no_lat, fixed = TRUE)
  expect_error(integrate_trajectory(c(0, 0, 0, 800, 10, 0), c(0, 1),
                                    list(enable_wind_shear = TRUE, wind_shear_model = "ekman")),
               no_lat, fixed = TRUE)
  expect_error(run_monte_carlo(si, params = list(num_simulations = 5), seed = 1), no_lat,
               fixed = TRUE)
  expect_error(wind_shear_at_altitude(list(model = "ekman_spiral"), 10), no_lat, fixed = TRUE)
  expect_error(wind_shear_at_altitude(list(model = "ekman_spiral", latitude_deg = 3), 10), near,
               fixed = TRUE)

  # The auto-zero keeps the latitude the shear reads (and still drops the shot's Coriolis).
  zeroed <- function(...) {
    tr <- solve_trajectory(ballistic_inputs(muzzle_velocity = 2700, bc_value = 0.475,
                                            bc_type = "G1", bullet_mass = 168,
                                            bullet_diameter = 0.308, target_distance = 100,
                                            enable_wind_shear = TRUE, latitude = 45, ...),
                           wind = crosswind, units = "imperial", max_range = 1000,
                           auto_zero = TRUE)
    tr[["points"]][["z"]][nrow(tr[["points"]])]
  }
  expect_identical(zeroed(wind_shear_model = "ekman_spiral"),
                   zeroed(wind_shear_model = "logarithmic"))
})

test_that("custom_layers flies wind_layers as the CLI's --wind-layer", {
  layers <- function(height, speed, direction = pi / 2) {
    data.frame(height = height, speed = speed, direction = direction)
  }
  custom <- function(l) flat(wind_shear_model = "custom_layers", wind_layers = l)
  # One layer is a constant wind of that speed: CLI --wind-layer 10:90:33, -4.4077 yd, the
  # 10 mph crosswind's.
  expect_identical(shear_points(custom(layers(33, 10)), 1200),
                   shear_points(shear_308(2), 1200, crosswind))
  expect_equal(lateral_yd(custom(layers(33, 10)), 1200), -4.4077, tolerance = 0.0001 / 4.4)
  # Two layers, 10 mph at the ground and 20 mph at 100 ft: CLI --wind-layer 10:90:0
  # --wind-layer 20:90:100, -6.4038 yd.
  expect_equal(lateral_yd(custom(layers(c(0, 100), c(10, 20))), 1200), -6.4038,
               tolerance = 0.0001 / 6.4)
  # Metric: metres and m/s, the same layers.
  metric <- solve_trajectory(
    ballistic_inputs(muzzle_velocity = 822.96, bc_value = 0.475, bc_type = "G1",
                     bullet_mass = 168 * 0.00006479891, bullet_diameter = 0.308 * 0.0254,
                     sight_height = 0.0508, muzzle_height = 1.524, ground_threshold = -1e9,
                     muzzle_angle = 2 * pi / 180, enable_wind_shear = TRUE,
                     wind_shear_model = "custom",
                     wind_layers = layers(c(0, 30.48), c(4.4704, 8.9408))),
    atmosphere = atmospheric_conditions(temperature = 15, pressure = 1013.2),
    max_range = 1200)
  expect_equal(stats::approx(metric[["points"]][["x"]], metric[["points"]][["z"]],
                             xout = 1097.28)[["y"]] / 0.9144, -6.4038, tolerance = 0.001 / 6.4)

  # The layers are the wind: with a wind, wind segments, without the model, or the model
  # without layers, it is an error.
  entered <- "custom wind layers are the wind: give the layers or an entered wind"
  expect_error(lateral_yd(custom(layers(33, 10)), 1200, crosswind), entered, fixed = TRUE)
  expect_error(solve_trajectory(custom(layers(33, 10)), units = "imperial",
                                wind_segments = data.frame(speed_kmh = 16, angle_deg = 90,
                                                           until_m = 2000)),
               entered, fixed = TRUE)
  expect_error(lateral_yd(shear_308(2, wind_layers = layers(33, 10)), 1200),
               "wind layers are given but the wind shear model is not custom_layers", fixed = TRUE)
  expect_error(lateral_yd(flat(wind_shear_model = "custom_layers"), 1200),
               "wind shear model custom_layers needs at least one wind layer", fixed = TRUE)
  expect_error(lateral_yd(custom(layers(c(10, 10), c(5, 6))), 1200),
               "wind layers 0 and 1 are both at 3.048 m", fixed = TRUE)
  expect_error(lateral_yd(custom(data.frame(height_m = 10, speed = 5, direction = 0)), 1200),
               "wind_layers has no column 'height_m'", fixed = TRUE)

  # fast_integrate() and integrate_trajectory(): one 10 mph layer is the 10 mph segment.
  state <- c(0, 1.524, 0, 823, 10, 0)
  cross_seg <- data.frame(speed_kmh = 16.09344, angle_deg = 90, until_m = 5000)
  si <- function(...) {
    ballistic_inputs(bc_value = 0.475, bc_type = "G1", muzzle_velocity = 823,
                     bullet_mass = 0.010886, bullet_diameter = 0.0078232, muzzle_height = 1.524,
                     ...)
  }
  one_si <- si(enable_wind_shear = TRUE, wind_shear_model = "custom_layers",
               wind_layers = layers(10, 4.4704))
  fz <- function(inp, segs) {
    tr <- fast_integrate(inp, state, t_span = c(0, 3), horiz_m = 1000,
                         wind_segments = segs)[["trajectory"]]
    tr[["z"]][nrow(tr)]
  }
  calm <- data.frame(speed_kmh = 0, angle_deg = 0, until_m = 5000)
  expect_equal(fz(one_si, calm), fz(si(), cross_seg), tolerance = 1e-6)
  expect_error(fz(one_si, cross_seg), entered, fixed = TRUE)
  it_z <- function(...) {
    out <- integrate_trajectory(state, c(0, 1.5), list(mass_kg = 0.010886, bc = 0.475,
                                                      drag_model = "G1", ...))
    out[["z"]][nrow(out)]
  }
  si_layer <- data.frame(altitude_m = 10, speed_mps = 4.4704, direction_deg = 90)
  expect_equal(it_z(enable_wind_shear = TRUE, wind_shear_model = "custom_layers",
                    wind_layers = si_layer),
               it_z(wind_segments = cross_seg), tolerance = 1e-6)
  expect_error(it_z(enable_wind_shear = TRUE, wind_shear_model = "custom_layers",
                    wind_layers = si_layer, wind_segments = cross_seg),
               entered, fixed = TRUE)
})

test_that("solve_v1() flies both models from the request's own fields", {
  req <- function(wind, effects, atmosphere = as_json_object()) {
    r <- solve_request_v1(drag_model = "g1", ballistic_coefficient = 0.475, max_range_m = 1000,
                          wind = wind, effects = effects, atmosphere = atmosphere)
    r$shot$muzzle_angle_rad <- 10 * pi / 180
    r
  }
  windage <- function(r) {
    s <- solve_v1(r)[["samples"]]
    s[["windage_m"]][nrow(s)]
  }
  head <- list(speed_mps = 4.4704, direction_from_rad = 0)
  log_w <- windage(req(head, list(wind_shear_model = "logarithmic")))
  north <- windage(req(head, list(wind_shear_model = "ekman_spiral"),
                       list(latitude_rad = pi / 4)))
  south <- windage(req(head, list(wind_shear_model = "ekman_spiral"),
                       list(latitude_rad = -pi / 4)))
  expect_equal(log_w, 0)
  expect_lt(north, 0)
  expect_equal(south, -north)
  expect_error(solve_v1(req(head, list(wind_shear_model = "ekman_spiral"))),
               "needs atmosphere.latitude_rad", fixed = TRUE)
  layered <- windage(req(list(layers = list(list(height_m = 10, speed_mps = 4.4704,
                                                 direction_from_rad = pi / 2))),
                         list(wind_shear_model = "custom_layers")))
  expect_equal(layered, windage(req(list(speed_mps = 4.4704, direction_from_rad = pi / 2),
                                    as_json_object())))
})

test_that("an unknown wind shear model name is refused", {
  expect_error(lateral_yd(flat(wind_shear_model = "spiral"), 1200, crosswind),
               "Unknown wind shear model 'spiral'", fixed = TRUE)
  expect_error(integrate_trajectory(c(0, 0, 0, 800, 10, 0), c(0, 1),
                                    list(enable_wind_shear = TRUE, wind_shear_model = "spiral")),
               "Unknown wind shear model 'spiral'", fixed = TRUE)
  expect_error(wind_shear_at_altitude(list(model = "spiral"), 10),
               "Unknown wind shear model 'spiral'", fixed = TRUE)
})
