# Angles the package takes in radians warn when they are larger than the angle can be, which is
# what an angle written in degrees looks like. In 0.53.0 `wind_angle = 90` flew a wind from
# 116.6 degrees (90 radians less 14 whole turns), 89% of a full crosswind plus a tailwind,
# with no message.

load <- function(...) {
  ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
                   bullet_diameter = 0.308, bullet_length = 1.24, twist_rate = 10,
                   enable_trajectory_sampling = TRUE, sample_interval = 500, ...)
}
at500 <- function(inp, wind = NULL) {
  sp <- solve_trajectory(inp, wind = wind, max_range = 500, auto_zero = TRUE,
                         units = "imperial")$sampled_points
  sp[sp$distance_yd == 500, c("drop_in", "wind_drift_in")]
}
# The check runs before the engine is called, so it warns even when the call then fails.
quiet <- function(expr) tryCatch(expr, error = function(e) NULL)

test_that("a wind_angle in degrees warns, and still flies as given in radians", {
  expect_warning(
    deg <- at500(load(wind_speed = 10, wind_angle = 90)),
    "wind_angle = 90 is read in radians (116.6 degrees once whole turns are taken out). If you meant 90 degrees, give 90 * pi / 180.",
    fixed = TRUE
  )
  # The same direction with the whole turns taken out flies the same shot, without a warning.
  expect_no_warning(same <- at500(load(wind_speed = 10, wind_angle = 90 - 14 * 2 * pi)))
  expect_equal(deg, same, tolerance = 1e-9)
  # pi / 2, a full-value wind from the right, is silent and drifts further.
  expect_no_warning(right <- at500(load(wind_speed = 10, wind_angle = pi / 2)))
  expect_gt(abs(right$wind_drift_in), abs(deg$wind_drift_in))
})

test_that("set on the list afterwards, the angle is checked too", {
  inp <- load(wind_speed = 10)
  inp$wind_angle <- -90
  expect_warning(at500(inp), "wind_angle = -90 is read in radians (243.4 degrees", fixed = TRUE)
})

test_that("a direction up to a full turn, and a tilt up to a quarter turn, is silent", {
  expect_no_warning(at500(load(wind_speed = 10, wind_angle = 2 * pi)))
  expect_no_warning(at500(load(wind_speed = 10, wind_angle = -2 * pi)))
  expect_no_warning(at500(load(shooting_angle = 0.3, cant_angle = 0.05)))
})

test_that("a slope, cant or aim offset over a quarter turn warns", {
  expect_warning(quiet(at500(load(shooting_angle = 30))),
                 "shooting_angle = 30 is read in radians (1718.9 degrees, more than a quarter turn)",
                 fixed = TRUE)
  expect_warning(quiet(at500(load(cant_angle = 5))),
                 "cant_angle = 5 is read in radians (286.5 degrees, more than a quarter turn)",
                 fixed = TRUE)
  expect_warning(quiet(at500(load(azimuth_angle = 2))), "azimuth_angle = 2 is read in radians",
                 fixed = TRUE)
  expect_warning(quiet(at500(load(muzzle_angle = 3))), "muzzle_angle = 3 is read in radians",
                 fixed = TRUE)
})

test_that("a compass bearing in degrees warns", {
  expect_warning(at500(load(shot_azimuth = 270)),
                 "shot_azimuth = 270 is read in radians (349.9 degrees once whole turns are taken out)",
                 fixed = TRUE)
  expect_no_warning(at500(load(shot_azimuth = 3 * pi / 2)))
})

test_that("a wind list, wind layers and Monte Carlo angles are checked", {
  expect_warning(at500(load(), wind = wind_conditions(speed = 10, direction = 90)),
                 "wind$direction = 90 is read in radians", fixed = TRUE)
  layers <- data.frame(height = c(0, 100), speed = c(4, 8), direction = c(1.5, 270))
  expect_warning(
    quiet(at500(load(enable_wind_shear = TRUE, wind_shear_model = "custom_layers",
                     wind_layers = layers))),
    "wind_layers$direction = 270 is read in radians", fixed = TRUE
  )
  inp <- load()
  inp$muzzle_angle <- calculate_zero_angle(inp, 100, units = "imperial")
  mc <- function(...) quiet(run_monte_carlo(inp, ..., seed = 1, units = "imperial"))
  expect_warning(mc(params = list(num_simulations = 5, base_wind_speed = 10,
                                  base_wind_direction = 90)),
                 "base_wind_direction = 90 is read in radians", fixed = TRUE)
  expect_warning(mc(params = list(num_simulations = 5, angle_std_dev = 0.1 * 60)),
                 "angle_std_dev = 6 is read in radians", fixed = TRUE)
  expect_warning(mc(params = list(num_simulations = 5), wind_direction_std_dev = 10),
                 "wind_direction_std_dev = 10 is read in radians", fixed = TRUE)
  expect_no_warning(mc(params = list(num_simulations = 5, angle_std_dev = 0.001745,
                                     base_wind_direction = pi / 2)))
})

test_that("every function that flies an inputs list checks it", {
  bad <- load(wind_speed = 10, wind_angle = 90)
  bad$bc_type <- "not a drag model"   # the engine refuses it at once, after the check
  calls <- list(
    solve_trajectory = function() solve_trajectory(bad),
    calculate_zero_angle = function() calculate_zero_angle(bad, 100),
    calculate_zero_range = function() calculate_zero_range(bad, 0.001),
    calculate_lead = function() calculate_lead(bad),
    lead_table = function() lead_table(bad),
    run_monte_carlo = function() run_monte_carlo(bad, params = list(num_simulations = 5)),
    run_monte_carlo_adaptive = function() run_monte_carlo_adaptive(bad),
    solve_trajectory_mc = function() solve_trajectory_mc(bad),
    apply_dsf_trajectory = function() apply_dsf_trajectory(bad, data.frame()),
    fast_integrate = function() fast_integrate(bad, c(0, 0, 0, 800, 0, 0)),
    aerodynamic_jump_launch_offset = function() aerodynamic_jump_launch_offset(bad),
    compute_derivatives = function() compute_derivatives(c(0, 0, 0), c(800, 0, 0), bad),
    ballistics_solver = function() ballistics_solver(bad),
    derivatives_interpolated_bc = function() derivatives_interpolated_bc(1, data.frame(), bad),
    effective_sg = function() effective_sg(bad),
    stability_coefficient = function() stability_coefficient(bad),
    adjusted_muzzle_velocity = function() adjusted_muzzle_velocity(bad)
  )
  for (nm in names(calls)) {
    expect_warning(quiet(calls[[nm]]()), "wind_angle = 90 is read in radians", fixed = TRUE,
                   info = nm)
  }
  # compute_wez() takes its angles as arguments.
  wez <- function(...) {
    quiet(compute_wez(800, bc = 0.262, mass = 0.0113, diameter = 0.00782,
                      drag_model = "not a drag model", ...))
  }
  expect_warning(wez(angle = 30), "angle = 30 is read in radians", fixed = TRUE)
  expect_warning(wez(cant = 5), "cant = 5 is read in radians", fixed = TRUE)
  expect_warning(wez(wind_direction = 90), "wind_direction = 90 is read in radians", fixed = TRUE)
  expect_warning(wez(wind_direction_std = 15), "wind_direction_std = 15 is read in radians",
                 fixed = TRUE)
})

test_that("the warning can be silenced, and under options(warn = 2) it is an error", {
  expect_no_warning(suppressWarnings(at500(load(wind_speed = 10, wind_angle = 90))))
  old <- options(warn = 2)
  on.exit(options(old))
  expect_error(at500(load(wind_speed = 10, wind_angle = 90)), "wind_angle = 90 is read in radians",
               fixed = TRUE)
})
