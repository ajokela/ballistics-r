# Regression tests for the R <-> Rust boundary fixes (four audits). Each block asserts the
# FIXED behavior, against the 0.51.0 CLI number the audit recorded where there is one.

scen_json <- '{"version":1,"nominal":"low","scenarios":[{"name":"low","segments":["2:90:2000"]},{"name":"high","segments":["6:90:2000"]}]}'

hold_row <- function(load, ...) {
  r <- solve_robust_hold(scen_json, 800, load = load, ...)
  s <- r$rows[[1]]$scenarios[[1]]
  c(elev = s$elevation_mil, wind = s$windage_mil)
}
hold_base <- list(muzzle_velocity_mps = 800, bc = 0.25, drag_model = "G7", mass_kg = 0.011,
                  diameter_m = 0.00782, zero_distance_m = 100, sight_height_m = 0.0381,
                  humidity_pct = 50)
hold_min <- list(muzzle_velocity_mps = 800, bc = 0.25, drag_model = "G1", mass_kg = 0.011,
                 diameter_m = 0.00782, zero_distance_m = 100)

si_inputs <- function() {
  ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                   muzzle_velocity = 807.72, bullet_diameter = 0.0078232, sight_height = 0.0381)
}

# ---------------------------------------------------------------- wind / atmosphere / drag

test_that("parse_wind_segment reports explicit vertical and clock angle correctly", {
  a <- parse_wind_segment("10:90:500:2")
  expect_true(a$has_explicit_vertical)
  expect_false(a$angle_was_clock)
  b <- parse_wind_segment("10:3oc:500")
  expect_false(b$has_explicit_vertical)
  expect_true(b$angle_was_clock)
})

test_that("solve_robust_hold flies temperature_c / pressure_hpa as typed", {
  a <- hold_row(modifyList(hold_base, list(temperature_c = 15, altitude_m = 1500)))
  b <- hold_row(modifyList(hold_base, list(temperature = 15, altitude_m = 1500)))
  expect_equal(unname(a), unname(b), tolerance = 1e-12)
  # 0.53.0 CLI: -u metric hold-corridor --scenarios <scen_json> --ranges 800 -v 800 -b 0.25
  # --drag-model g7 -m 11 -d 7.82 --zero-distance 100 --sight-height 38.1 --humidity 50
  # --temperature 15 --altitude 1500 -o json (then --temperature 20 --pressure 1013.25).
  expect_equal(a[["elev"]], 7.963777655383919, tolerance = 1e-9)
  expect_equal(a[["wind"]], -2.5093301195521347, tolerance = 1e-9)
  p <- hold_row(modifyList(hold_base, list(pressure_hpa = 1013.25, temperature_c = 20, altitude_m = 1500)))
  expect_equal(p[["elev"]], 8.796460551808673, tolerance = 1e-9)
  expect_equal(p[["wind"]], -3.1594665086377978, tolerance = 1e-9)
})

test_that("solve_robust_hold defaults to a 50 mm sight (2 in imperial)", {
  a <- hold_row(hold_min)
  b <- hold_row(modifyList(hold_min, list(sight_height_m = 0.05)))
  expect_equal(unname(a), unname(b), tolerance = 1e-12)
  # 0.53.0 CLI: the same with --drag-model g1 and no sight height, humidity or air.
  expect_equal(a[["elev"]], 16.43767716553113, tolerance = 1e-9)
  expect_equal(a[["wind"]], -7.414228945784248, tolerance = 1e-9)
  # imperial default is 2 in = 0.0508 m
  ai <- hold_row(hold_min, units = "imperial")
  bi <- hold_row(modifyList(hold_min, list(sight_height_m = 0.0508)), units = "imperial")
  expect_equal(unname(ai), unname(bi), tolerance = 1e-12)
})

test_that("wind_at_position shear model aliases and validation", {
  segs <- data.frame(speed_kmh = 36, angle_deg = 90, until_m = 1000)
  w <- function(m) wind_at_position(c(100, 100, 0), segs, TRUE, m)
  expect_equal(w("log"), w("logarithmic"), tolerance = 1e-12)
  expect_equal(w("power"), w("power_law"), tolerance = 1e-12)
  expect_equal(w("log")[3], -13.989, tolerance = 1e-4)
  expect_error(w("garbage"), "unknown wind shear model 'garbage'", fixed = TRUE)
})

test_that("parse_target_spec rect imperial converts inches to metres", {
  r <- parse_target_spec("rect:18x30", "imperial")
  expect_equal(r$width_m, 0.4572, tolerance = 1e-12)
  expect_equal(r$height_m, 0.762, tolerance = 1e-12)
})

test_that("resolve_projectile_shape is case-insensitive and rejects unknown models", {
  expect_equal(resolve_projectile_shape(NULL, 0.308, 150, "g7"),
               resolve_projectile_shape(NULL, 0.308, 150, "G7"))
  expect_equal(resolve_projectile_shape(NULL, 0.308, 150, "g7"), "boat_tail")
  expect_error(resolve_projectile_shape(NULL, 0.308, 150, "zzz"), "Unknown drag model")
})

test_that("cluster_bc_predict with G1 and a velocity leaves the BC unchanged", {
  r <- cluster_bc_predict(0.308, 168, 0.475, "G1", velocity_fps = 1800)
  expect_equal(r$multiplier, 1)
  expect_equal(r$corrected_bc, 0.475, tolerance = 1e-12)
})

test_that("convert_bc_at_velocity default speed of sound matches the CLI", {
  r <- convert_bc_at_velocity(0.5, "G1", "G7", velocity_fps = 1200)
  expect_equal(r$target_bc, 0.35538795987176663, tolerance = 1e-9)
})

# ---------------------------------------------------------------- uncertainty / physics

test_that("run_monte_carlo honours params base wind and rejects giving it twice", {
  inp <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 0.010886,
                          muzzle_velocity = 823, bullet_diameter = 0.00782)
  p_base <- list(num_simulations = 60, wind_speed_std_dev = 2, target_distance = 300)
  pa <- c(p_base, list(base_wind_speed = 10, base_wind_direction = pi / 2))
  a <- run_monte_carlo(inp, params = pa, seed = 7)
  b <- run_monte_carlo(inp, wind = wind_conditions(10, pi / 2), params = p_base, seed = 7)
  c0 <- run_monte_carlo(inp, params = p_base, seed = 7)
  expect_equal(a$impacts, b$impacts, tolerance = 1e-12)
  expect_equal(a$target_arrival_count, 60)
  expect_gt(abs(mean(a$impacts$z)), 1e-3)   # the 10 m/s crosswind really acts
  expect_lt(abs(mean(c0$impacts$z)), 1e-9)  # and is absent when not given
  expect_error(run_monte_carlo(inp, wind = wind_conditions(10, pi / 2), params = pa, seed = 7),
               "not both")
})

test_that("run_monte_carlo uses the CLI geometry by default", {
  inp <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 0.010886,
                          muzzle_velocity = 823, bullet_diameter = 0.00782)
  m <- run_monte_carlo(inp, params = list(num_simulations = 200, velocity_std_dev = 3), seed = 1)
  expect_equal(mean(m$ranges), 405.14, tolerance = 1e-4)
  expect_equal(m$target_plane_cep, 0.007158, tolerance = 1e-3)
})

test_that("confidence_ellipse angle is in radians", {
  set.seed(1)
  x <- rnorm(500)
  y <- x + rnorm(500, sd = 0.01)
  expect_equal(confidence_ellipse(x, y)$angle_rad, pi / 4, tolerance = 1e-2)
})

test_that("mc_percentile takes a probability, not a percent", {
  expect_equal(mc_percentile(1:10, 0.5), 5.5)
  expect_error(mc_percentile(1:10, 50), "probability")
})

test_that("aerodynamic jump helpers use consistent units", {
  j <- aerodynamic_jump(823, crosswind_mps = 4.4704, caliber_m = 0.00782, mass_kg = 0.010886)
  sc <- sight_correction_for_jump(j)
  expect_equal(sc$elevation_rad, -j$vertical_jump_moa * pi / 10800, tolerance = 1e-12)
  expect_equal(sc$windage_rad, -j$horizontal_jump_moa * pi / 10800, tolerance = 1e-12)

  # MOA per m/s: the jump at 1 m/s of crosswind, and Litz's estimator at 1 mph scaled by
  # 1 / 0.44704, on the Sg effective_sg() gives for the same bullet in standard air.
  s <- crosswind_jump_sensitivity(823, caliber_m = 0.00782, mass_kg = 0.010886,
                                  twist_rate_calibers = 10 / 0.308)
  j1 <- aerodynamic_jump(823, crosswind_mps = 1.0, caliber_m = 0.00782, mass_kg = 0.010886,
                         twist_rate_calibers = 10 / 0.308)
  expect_equal(s, abs(j1$vertical_jump_moa), tolerance = 1e-12)
  len <- estimate_bullet_length(0.00782, 0.010886)
  sg <- effective_sg(ballistic_inputs(bullet_mass = 0.010886, muzzle_velocity = 823,
                                      bullet_diameter = 0.00782, bullet_length = len,
                                      twist_rate = 10 / 0.308 * 0.00782 / 0.0254))
  expect_equal(s, litz_crosswind_jump(sg, len / 0.00782, 1) / 0.44704, tolerance = 1e-12)

  expect_equal(quick_drop_estimate(2700, 300, 168, 0.475, "G1"), 25.0, tolerance = 1e-3)
})

test_that("pitch damping / moment of inertia type aliases and validation", {
  expect_equal(pitch_damping_coefficient(c(0.5, 2), "match"),
               pitch_damping_coefficient(c(0.5, 2), "match_boat_tail"))
  expect_equal(pitch_damping_coefficient(c(0.5, 2), "match"), c(-9, -6))
  expect_error(pitch_damping_coefficient(c(0.5, 2), "no_such_type"), "Unknown")
  expect_error(moment_of_inertia(0.010886, 0.00782, 0.0315, "spitzer"), "Unknown projectile shape")
})

test_that("imperial powder temperature and sensitivity are converted", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 168, muzzle_velocity = 2650,
                          bullet_diameter = 0.308, sight_height = 1.5, muzzle_angle = 0,
                          temperature = 95, use_powder_sensitivity = TRUE,
                          powder_temp_sensitivity = 1.0, powder_temp = 59)
  r <- solve_trajectory(inp, atmosphere = atmospheric_conditions(temperature = 95, pressure = 29.92),
                        max_range = 100, units = "imperial")
  expect_equal(r$points$velocity_magnitude[1], 2686.0, tolerance = 1e-6)
  expect_equal(r$impact_velocity, 2510.22, tolerance = 1e-4)

  # uncertainty path: powder_temp == temperature is a no-op; a hot powder temp is not
  base <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                           muzzle_velocity = 2700,
                           bullet_diameter = 0.308, target_distance = 300, temperature = 59,
                           muzzle_height = 59.055, ground_threshold = 0)
  p <- list(num_simulations = 10, velocity_std_dev = 0, target_distance = 300)
  a <- run_monte_carlo(base, params = p, seed = 1, units = "imperial")
  b <- run_monte_carlo(c(base, list(use_powder_sensitivity = TRUE, powder_temp = 59,
                                    powder_temp_sensitivity = 1.0)),
                       params = p, seed = 1, units = "imperial")
  expect_equal(mean(a$impact_velocities), mean(b$impact_velocities), tolerance = 1e-9)
  hot <- c(base, list(use_powder_sensitivity = TRUE, powder_temp = 95, powder_temp_sensitivity = 1.0))
  # powder_temp is the reference temperature: ambient 59 F is 36 F below 95 F, so
  # 1 fps/F gives 2664 fps (811.99 m/s); the unconverted values would give ~2700 fps.
  expect_equal(adjusted_muzzle_velocity(ballistics:::.to_si_inputs(hot, "imperial")),
               (2700 - 36) * 0.3048, tolerance = 1e-6)
})

test_that("errors raised inside R callbacks propagate", {
  expect_error(brent_root_find(function(x) stop("boom"), 0, 1))
  req <- solve_v1(solve_request_v1())$resolved_request
  expect_error(perturbation_bisect_axis(req, "muzzle_velocity_mps", 500, 700, 950,
                                        function(obs) stop("boom"), tolerance = 1))
})

test_that("print(compute_wez) lists P(hit) per range", {
  w <- compute_wez(velocity = 807.72, angle = 0.05, bc = 0.243, drag_model = "G7",
                   mass = 0.010886, diameter = 0.0078232, num_sims = 10, target_size = "30x50",
                   wez_start = 100, wez_end = 300, wez_step = 100)
  out <- capture.output(print(w))
  expect_true(any(grepl("p_hit", out, fixed = TRUE)))
  # One table row per range, each with its hit probability.
  expect_equal(sum(grepl("^ +[0-9]+\\.[0-9] m +[0-9.]+%", out)), 3L)
})

decision_request <- function(shot_azimuth = pi / 2) {
  list(
    schema_version = 1L,
    projectile = list(mass_kg = 0.010886, diameter_m = 0.0078232, drag_model = "G7",
                      ballistic_coefficient = 0.243),
    rifle = list(muzzle_velocity_mps = 807.72, sight_height_m = 0.0381, muzzle_height_m = 0,
                 twist_rate_m_per_turn = 0.254, twist_direction = "right"),
    shot = list(max_range_m = 1000, zero_distance_m = 100, muzzle_angle_rad = 0.00117,
                aim_azimuth_rad = 0, shot_azimuth_rad = shot_azimuth, shooting_angle_rad = 0,
                cant_angle_rad = 0, target_height_m = 0.0381, ground_threshold_m = -100),
    atmosphere = list(altitude_m = 0, temperature_k = 288.15, pressure_pa = 101325,
                      relative_humidity = 0.5),
    wind = list(speed_mps = 10, direction_from_rad = pi / 2, vertical_speed_mps = 0,
                wind_reference = "compass"),
    solver = list(method = "rk45", time_step_s = 0.001),
    effects = list(magnus = FALSE, coriolis = FALSE, enhanced_spin_drift = FALSE),
    sampling = list(interval_m = 100)
  )
}

test_that("decision support does not guess resolved vs raw requests by shape", {
  full <- decision_request()
  partial <- full
  partial$solver <- as_json_object()
  resolved <- solve_v1(full)$resolved_request
  expect_s3_class(resolved, "ballistics_resolved_request")
  expect_equal(resolved$wind$direction_from_rad, 0, tolerance = 1e-9)
  # compass wind: raw request (full or partial) resolves to the same direction as the resolved one
  expect_equal(perturbation_read_axis(full, "wind_direction"), 0, tolerance = 1e-9)
  expect_equal(perturbation_read_axis(partial, "wind_direction"), 0, tolerance = 1e-9)
  expect_equal(perturbation_read_axis(resolved, "wind_direction"), 0, tolerance = 1e-9)
  # a resolved request rebuilt some other way is marked explicitly
  plain <- unclass(resolved)
  tagged <- as_resolved_request(plain)
  expect_s3_class(tagged, "ballistics_resolved_request")
  expect_equal(perturbation_read_axis(tagged, "wind_direction"), 0, tolerance = 1e-9)

  # QNH: explain_difference(partial, full) has no atmosphere delta
  q <- decision_request(0)
  q$wind <- list(speed_mps = 0, direction_from_rad = 0, vertical_speed_mps = 0)
  q$atmosphere <- list(altitude_m = 1500, temperature_k = 278.4, pressure_pa = 101325,
                       relative_humidity = 0.5, pressure_reference = "qnh")
  qp <- q
  qp$solver <- as_json_object()
  expect_equal(perturbation_read_axis(qp, "pressure"), perturbation_read_axis(q, "pressure"),
               tolerance = 1e-9)
  d <- explain_difference(qp, q, 1000)
  groups <- vapply(d$rows[[1]]$contributions, function(cc) cc$group, "")
  atmo <- d$rows[[1]]$contributions[[which(groups == "atmosphere")]]
  expect_lt(abs(atmo$delta$drop_m), 1e-6)
})

# ---------------------------------------------------------------- solver

test_that("powder sensitivity reads the atmosphere temperature", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 800, bullet_diameter = 0.0078232, sight_height = 0.0381,
                          muzzle_angle = 0, use_powder_sensitivity = TRUE,
                          powder_temp_sensitivity = 2.0, powder_temp = 15)
  r <- solve_trajectory(inp, atmosphere = atmospheric_conditions(temperature = 35, pressure = 1013.25),
                        max_range = 100)
  expect_equal(r$impact_velocity, 780.66, tolerance = 1e-5)
  expect_equal(r$points$velocity_magnitude[1], 840, tolerance = 1e-9)
})

test_that("auto_zero carries the windage zero bias", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, target_distance = 100,
                          zero_poi_horizontal_m = 0.05, sight_offset_lateral_m = 0.03)
  r <- solve_trajectory(inp, auto_zero = TRUE, max_range = 200)
  expect_equal(approx(r$points$x, r$points$z, xout = 100)$y, 0.05, tolerance = 1e-4)
})

test_that("effective_drag_coefficient matches the annotated trajectory point", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, muzzle_angle = 0)
  s <- ballistics_solver(inp)
  r <- s$solve()
  p1 <- r$points[1, ]
  cd <- s$effective_drag_coefficient(mach = p1$velocity_magnitude / r$station_speed_of_sound_mps,
                                     velocity_mps = p1$velocity_magnitude)
  expect_equal(cd, p1$drag_coefficient, tolerance = 1e-9)
  expect_equal(cd, 0.2881671, tolerance = 1e-6)
})

test_that("fast_integrate reports apex and ground events", {
  th <- 0.01
  st <- c(0, 0, 0, 807.72 * cos(th), 807.72 * sin(th), 0)
  f <- fast_integrate(si_inputs(), st, t_span = c(0, 5), horiz_m = 1000, vert_m = 0)
  expect_equal(f$t_events$apex, 0.673, tolerance = 1e-3)
  expect_equal(f$t_events$apex, f$trajectory$t[which.max(f$trajectory$y)], tolerance = 5e-3)
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, ground_threshold = -10)
  g <- fast_integrate(inp, st, t_span = c(0, 5), horiz_m = 100000, vert_m = -1000)
  expect_length(g$t_events$ground, 1L)
  expect_equal(g$t_events$ground, tail(g$trajectory$t, 1), tolerance = 2e-3)
  expect_equal(tail(g$trajectory$y, 1), -10, tolerance = 1e-2)
})

test_that("sample_trajectory honours sight_height_m in outputs", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, muzzle_angle = 0.0015,
                          enable_trajectory_sampling = TRUE, sample_interval = 100)
  r <- solve_trajectory(inp, max_range = 500)
  p <- r$points
  traj <- list(t = p$time, x = p$x, y = p$y, z = p$z, vx = p$velocity_magnitude,
               vy = 0 * p$x, vz = 0 * p$x)
  s <- sample_trajectory(traj, outputs = list(sight_height_m = 0.0381), step_m = 100,
                         mass_kg = 0.010886)
  drop <- function(d) s$drop_m[s$distance_m == d]
  expect_equal(drop(100), -0.03255, tolerance = 1e-3)
  expect_equal(drop(300), 0.38708, tolerance = 1e-4)
  expect_equal(drop(500), 1.80225, tolerance = 1e-4)
})

test_that("compute_derivatives with a custom drag table uses the bullet's own mass and caliber", {
  tbl <- data.frame(mach = c(0.5, 1.0, 1.5, 2.5, 3.0), cd = c(0.23, 0.40, 0.36, 0.30, 0.28))
  base <- ballistic_inputs(bc_value = 0.25, bc_type = "G1", bullet_mass = 55 * 0.00006479891,
                           bullet_diameter = 0.224 * 0.0254, muzzle_velocity = 990,
                           custom_drag_table = tbl)
  a <- compute_derivatives(c(0, 0, 0), c(700, 0, 0), base)
  expect_equal(a[4], -694.127, tolerance = 1e-5)
})

test_that("fast_integrate resolves atmospheric_conditions(altitude=) to ICAO air", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, muzzle_angle = 0.002)
  st <- c(0, 0, 0, 807.72 * cos(0.002), 807.72 * sin(0.002), 0)
  end_speed <- function(f) sqrt(sum(unlist(tail(f$trajectory[, 5:7], 1))^2))
  sea <- end_speed(fast_integrate(inp, st, c(0, 3), 1000, 0, atmosphere = NULL))
  alt0 <- end_speed(fast_integrate(inp, st, c(0, 3), 1000, 0,
                                   atmosphere = atmospheric_conditions(altitude = 0)))
  alt1500 <- end_speed(fast_integrate(inp, st, c(0, 3), 1000, 0,
                                      atmosphere = atmospheric_conditions(altitude = 1500)))
  explicit <- end_speed(fast_integrate(inp, st, c(0, 3), 1000, 0,
                                       atmosphere = list(temperature_c = 5.25, pressure_hpa = 845.56,
                                                         altitude_m = 1500)))
  expect_equal(alt0, sea, tolerance = 1e-9)
  expect_gt(alt1500, sea + 10)  # thinner air: ~362 m/s vs ~320 m/s at sea level
  expect_equal(alt1500, explicit, tolerance = 1e-3)
})

test_that("imperial trajectory results use unit-named fields and keep *_m inputs metric", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 168, muzzle_velocity = 2650,
                          bullet_diameter = 0.308, sight_height = 1.5, muzzle_angle = 0.001)
  r <- solve_trajectory(inp, max_range = 2000, units = "imperial")
  expect_true(all(c("line_of_sight_height_in", "station_speed_of_sound_fps",
                    "mach_1_2_distance_yd") %in% names(r)))
  expect_equal(r$line_of_sight_height_in, 1.5, tolerance = 1e-9)
  expect_equal(r$station_speed_of_sound_fps, 1117.939, tolerance = 1e-5)
  expect_equal(r$mach_1_2_distance_yd, 823.17, tolerance = 1e-4)
  expect_length(grep("(_m|_mps)$", names(r), value = TRUE), 0L)
  # A short shot never slows to Mach 1.2: the reading is absent, under its imperial name.
  short <- solve_trajectory(inp, max_range = 300, units = "imperial")
  expect_length(grep("(_m|_mps)$", names(short), value = TRUE), 0L)
  expect_true("mach_1_2_distance_yd" %in% names(short))
  expect_null(short$mach_1_2_distance_yd)

  inp2 <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 168, muzzle_velocity = 2650,
                           bullet_diameter = 0.308, sight_height = 1.5, muzzle_angle = 0.001,
                           sight_offset_lateral_m = 0.03)
  r2 <- solve_trajectory(inp2, max_range = 100, units = "imperial")
  expect_equal(r2$points$z[1], -1.1811, tolerance = 1e-4)
})

test_that("wind segments reject unit-less keys and honour explicit units", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, muzzle_angle = 0.002)
  expect_error(solve_trajectory(inp, wind_segments = list(list(speed = 5, angle = pi / 2, until = 2000)),
                                max_range = 500), "states no unit")
  expect_error(solve_trajectory(inp, wind_segments = list(list(speed_kmh = 18, angle = pi / 2,
                                                              until_m = 2000)), max_range = 500),
               "angle")
  z500 <- function(r) approx(r$points$x, r$points$z, xout = 500)$y
  rw <- solve_trajectory(inp, wind = wind_conditions(speed = 5, direction = pi / 2), max_range = 500)
  rk <- solve_trajectory(inp, wind_segments = list(list(speed_kmh = 18, angle_deg = 90, until_m = 2000)),
                         max_range = 500)
  expect_equal(z500(rk), z500(rw), tolerance = 1e-9)
  expect_equal(z500(rk), -0.7386, tolerance = 1e-3)
})

test_that("estimate_bc imperial with list-of-pairs recovers the BC", {
  inp <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                          sight_height = 0.0381, muzzle_angle = 0)
  s <- ballistics_solver(inp)
  s$set_max_range(700)
  invisible(s$solve())
  d_m <- c(200, 400, 600)
  v_mps <- vapply(d_m, function(d) s$observation_at_range(d)$speed_mps, 0)
  d_yd <- d_m / 0.9144
  v_fps <- v_mps / 0.3048
  pts <- lapply(1:3, function(i) c(d_yd[i], v_fps[i]))
  e <- estimate_bc(807.72 / 0.3048, 0.010886 / 0.00006479891, 0.0078232 / 0.0254, pts,
                   mode = "velocity", units = "imperial")
  expect_equal(e$bc, 0.243, tolerance = 5e-3)
})

test_that("whole-number doubles are accepted for integer fields", {
  req <- solve_request_v1()
  req$schema_version <- 1
  expect_true("resolved_request" %in% names(solve_v1(req)))
  msg <- tryCatch(plan_truing_experiment(list(observation_count = 3)), error = function(e) conditionMessage(e))
  expect_false(grepl("observation_count", msg))
})

test_that("unit_convert temperature_delta and pressure round-trip", {
  expect_equal(unit_convert(10, "temperature_delta", "from_metric", "imperial"), 18, tolerance = 1e-12)
  expect_equal(unit_convert(18, "temperature_delta", "to_metric", "imperial"), 10, tolerance = 1e-12)
  x <- c(0, 5, 12.5)
  expect_equal(unit_convert(unit_convert(x, "temperature_delta", "from_metric", "imperial"),
                            "temperature_delta", "to_metric", "imperial"), x, tolerance = 1e-12)
  p <- unit_convert(29.5, "pressure", "to_metric", "imperial")
  expect_equal(unit_convert(p, "pressure", "from_metric", "imperial"), 29.5, tolerance = 1e-12)
})

# ---------------------------------------------------------------- cards / optics / truing

truing_obs <- c("300:1.6", "600:4.9", "900:9.4")
truing <- function(obs = truing_obs, drop_unit = "mil", ...) {
  multi_observation_truing(obs, drop_unit = drop_unit, bc_input = 0.243, drag_model = "G7",
                           mass_gr = 168, diameter_in = 0.308, zero_yd = 100, sight_in = 1.5,
                           temperature_f = 59, pressure_inhg = 29.92, ...)
}

test_that("multi_observation_truing applies dial_cf", {
  r <- truing(dial_cf = 0.95)
  expect_equal(r$fitted_mv_fps, 2528.262, tolerance = 1e-6)
  expect_equal(r$fitted_bc, 0.313956, tolerance = 1e-5)
  expect_equal(r$observations$observed_drop[1], 1.6, tolerance = 1e-9)
  ri <- truing("300:14.4", drop_unit = "in", dial_cf = 0.95)
  expect_equal(ri$observations$observed_drop[1], 14.4, tolerance = 1e-9)
  expect_error(truing(dial_cf = 2), "dial_cf")
})

test_that("hold_curve honours temperature_c / pressure_hpa", {
  base <- list(velocity_mps = 2650 * 0.3048, bc = 0.243, mass_kg = 168 * 0.00006479891,
               diameter_m = 0.308 * 0.0254, drag_model = "G7", sight_height_m = 2 * 0.0254,
               zero_distance_m = 100 * 0.9144)
  a <- modifyList(base, list(temperature_c = 15, pressure_hpa = 1013.25, altitude_m = 2000))
  expect_equal(hold_curve(a, 1000)$at_range(800 * 0.9144)$drop_mil, 7.4452, tolerance = 1e-4)
})

test_that("adjustment_display keeps the unit and requires a click size for clicks", {
  d <- 15 / 36
  r <- adjustment_display(d, 300, unit = "mil", click_spec = "0.1mil")
  expect_equal(r$value, 1.389, tolerance = 1e-3)
  expect_equal(r$unit_label, "MIL")
  expect_error(adjustment_display(d, 300, unit = "clicks"), "click_spec")
})

test_that("compare_loads mil column with an elevation click, and clicks need a size", {
  loads <- c("A:g7:0.243:168:2650", "B:g7:0.300:175:2600")
  x <- compare_loads(loads, zero_distance = 100, start = 100, end = 500, step = 200,
                     units = "imperial", format = "csv", adjustment_unit = "mil",
                     elevation_click = "0.1mil")
  lines <- strsplit(x$text, "\n")[[1]]
  hdr <- strsplit(lines[1], ",")[[1]]
  row300 <- strsplit(grep("^300,", lines, value = TRUE), ",")[[1]]
  expect_equal(as.numeric(row300[hdr == "A_drop_MIL"]), 1.31, tolerance = 1e-9)
  expect_error(compare_loads(loads, zero_distance = 100, start = 100, end = 500, step = 200,
                             units = "imperial", format = "csv", adjustment_unit = "clicks"),
               "graduation")
})

test_that("come_ups mil with a mil click, and the CLI default sight heights", {
  req <- list(muzzle_velocity = 2650, ballistic_coefficient = 0.243, drag_model = "g7", mass = 168,
              diameter = 0.308, sight_height = 1.5, zero_distance = 100, start = 300, end = 500,
              step = 200, units = "imperial", adjustment_unit = "mil",
              elevation_click_value = "0.1mil")
  r <- come_ups(req)
  expect_equal(unname(vapply(r$rows, function(x) x$drop_adj, 0)), c(1.399, 3.417), tolerance = 1e-3)
  expect_equal(r$units$elevation_adjustment, "MIL")

  # default sight height is the CLI's 2 in
  req$sight_height <- NULL
  req$adjustment_unit <- NULL
  req$elevation_click_value <- NULL
  r2 <- come_ups(req)
  expect_equal(r2$rows[[1]]$drop_adj, 1.305, tolerance = 1e-3)

  loads <- c("A:g7:0.243:168:2650", "B:g7:0.300:175:2600")
  x <- compare_loads(loads, zero_distance = 100, start = 100, end = 500, step = 200,
                     units = "imperial", format = "csv")
  lines <- strsplit(x$text, "\n")[[1]]
  hdr <- strsplit(lines[1], ",")[[1]]
  row300 <- strsplit(grep("^300,", lines, value = TRUE), ",")[[1]]
  expect_equal(as.numeric(row300[hdr == "A_drop_MIL"]), 1.31, tolerance = 1e-9)

  tv <- true_velocity(measured_drop_mil = 4.9, range = 600, bc = 0.243, drag_model = "G7",
                      units = "imperial")
  # 0.53.0 CLI: true-velocity --offline --measured-drop 4.9 --range 600 --bc 0.243
  # --drag-model g7 -m 168 -d 0.308 -o json (2568.42 before 0.53.0's search reproduced the drop).
  expect_equal(tv$effective_velocity_fps, 2561.2335205078125, tolerance = 1e-9)

  base <- list(velocity_mps = 2650 * 0.3048, bc = 0.243, mass_kg = 168 * 0.00006479891,
               diameter_m = 0.308 * 0.0254, drag_model = "G7", zero_distance_m = 100 * 0.9144)
  # hold_curve takes a metric load: the default is the CLI's 50 mm; 2 in (0.0508 m) is 1.3052 mil
  d300 <- function(l) hold_curve(l, 1000)$at_range(300 * 0.9144)$drop_mil
  expect_equal(d300(base), d300(modifyList(base, list(sight_height_m = 0.05))), tolerance = 1e-12)
  expect_equal(d300(modifyList(base, list(sight_height_m = 0.0508))), 1.3052, tolerance = 1e-4)
})

test_that("dope card PDF header carries the entered atmosphere", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  rows <- data.frame(range = c(100, 200, 300), drop_adj = c(0, 0.6, 1.4), wind_adj = c(0, 0, 0))
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  generate_dope_card_pdf(list(rifle_name = "R", pressure_inhg = 25.0, temperature_f = 90,
                              altitude_ft = 5000), rows, file = f)
  txt <- paste(system2("pdftotext", c("-layout", shQuote(f), "-"), stdout = TRUE), collapse = "\n")
  expect_false(grepl("DA:0 ft", txt, fixed = TRUE))
  expect_true(grepl("25\\.00/84[67]", txt))  # 25 inHg = 846.6 hPa
})

test_that("estimate_bc() gives rms_error in the unit of the points", {
  drops <- data.frame(range_yd = c(300, 500, 700), drop_in = c(14.83, 59.85, 145.63))
  # `ballistics estimate-bc -u imperial -v 2650 -m 175 -d 0.308 --drag-model g7 --zero-range 100
  # --sight-height 1.5 --data "300,14.83;500,59.85;700,145.63" -o json`: estimated_bc 0.262,
  # fit_rms 0.004 in. 0.52.0 gave the RMS in metres here (9.844e-05).
  d <- estimate_bc(velocity = 2650, mass = 175, diameter = 0.308, points = drops,
                   drag_model = "G7", mode = "drop", zero_range = 100, sight_height = 1.5,
                   units = "imperial")
  expect_equal(d$bc, 0.262)
  # 0.53.0's exact unit constants moved this from 0.003875660633; the CLI prints 3 decimals.
  expect_equal(d$rms_error, 0.0038767597283355243, tolerance = 1e-8)
  expect_equal(round(d$rms_error, 3), 0.004)
  # ... --velocity-data "0,2650;300,2154.7;600,1715.3": fit_rms 0.019 fps (0.52.0: 0.00578 m/s).
  speeds <- data.frame(range_yd = c(0, 300, 600), velocity_fps = c(2650, 2154.7, 1715.3))
  v <- estimate_bc(velocity = 2650, mass = 175, diameter = 0.308, points = speeds,
                   drag_model = "G7", mode = "velocity", units = "imperial")
  # 0.01895494048 before 0.53.0's exact m/s to fps.
  expect_equal(v$rms_error, 0.018943151716480727, tolerance = 1e-8)
  expect_equal(round(v$rms_error, 3), 0.019)
  # Metric points keep their metres and m/s.
  vm <- estimate_bc(velocity = 807.72, mass = 175 * 0.00006479891, diameter = 0.0078232,
                    points = data.frame(range_m = speeds$range_yd * 0.9144,
                                        velocity_mps = speeds$velocity_fps * 0.3048),
                    drag_model = "G7", mode = "velocity")
  expect_equal(vm$rms_error, v$rms_error * 0.3048, tolerance = 1e-6)
})

test_that("an error message with a percent sign reaches R as written", {
  # 0.52.0 handed each message to R as a printf format, so "50 %; a" printed as "50 na".
  expect_error(validate_relative_humidity(45, is_fraction = TRUE),
               "(0.5 = 50 %; a sensor reading from -0.05 to 1.05 is read as 0 or 1)",
               fixed = TRUE)
  # ... and "50 %)" as "50 )".
  expect_error(tolerance_envelope(solve_request_v1(), "relative_humidity", 600,
                                  list(radius_m = 0.25),
                                  domains = list(relative_humidity = c(20, 80))),
               "a fraction from 0 to 1 (0.5 = 50 %): a request file's", fixed = TRUE)
})
