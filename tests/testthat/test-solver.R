test_that("core solver runs in metric and imperial with consistent physics", {
  inp_si <- ballistic_inputs(
    bc_value = 0.243,
    bc_type = "G7",
    bullet_mass = 0.010886,
    muzzle_velocity = 807.72,
    bullet_diameter = 0.0078232,
    bullet_length = 0.031496,
    sight_height = 0.0381,
    target_distance = 91.44,
    twist_rate = 11.25,
    enable_trajectory_sampling = TRUE,
    sample_interval = 91.44
  )
  wind_si <- wind_conditions(speed = 4.4704, direction = pi / 2)
  atmo_si <- atmospheric_conditions(temperature = 15, pressure = 1013.25, humidity = 50, altitude = 0)

  res_si <- solve_trajectory(inp_si, wind = wind_si, atmosphere = atmo_si, max_range = 914.4, auto_zero = TRUE)
  expect_s3_class(res_si, "ballistics_trajectory")
  expect_true(is.data.frame(res_si$points))
  expect_true(is.data.frame(res_si$sampled_points))
  expect_gt(res_si$max_range, 900)
  expect_gt(res_si$impact_velocity, 300)
  expect_gt(res_si$time_of_flight, 1.0)

  # Imperial parity
  inp_imp <- ballistic_inputs(
    bc_value = 0.243,
    bc_type = "G7",
    bullet_mass = 168,
    muzzle_velocity = 2650,
    bullet_diameter = 0.308,
    bullet_length = 1.24,
    sight_height = 1.5,
    target_distance = 100,
    twist_rate = 11.25,
    enable_trajectory_sampling = TRUE,
    sample_interval = 100
  )
  wind_imp <- wind_conditions(speed = 10, direction = pi / 2)
  atmo_imp <- atmospheric_conditions(temperature = 59, pressure = 29.92, humidity = 50, altitude = 0)

  res_imp <- solve_trajectory(
    inp_imp, wind = wind_imp, atmosphere = atmo_imp,
    max_range = 1000, units = "imperial", auto_zero = TRUE
  )
  expect_equal(res_imp$max_range * 0.9144, res_si$max_range, tolerance = 1e-2)
  expect_equal(res_imp$time_of_flight, res_si$time_of_flight, tolerance = 1e-3)
  expect_true("distance_yd" %in% names(res_imp$sampled_points))
})

test_that("BallisticsSolver handle, zeroing, observations, fast_integrate, RK45, derivatives work", {
  inp <- ballistic_inputs(
    bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
    muzzle_velocity = 807.72, bullet_diameter = 0.0078232, sight_height = 0.0381
  )
  z_ang <- calculate_zero_angle(inp, target_distance = 100)
  expect_gt(z_ang, 0)
  expect_lt(z_ang, 0.01)

  z_rng <- calculate_zero_range(inp, zero_angle_rad = z_ang)
  expect_equal(z_rng$far_m, 100, tolerance = 1.0)

  inp$muzzle_angle <- z_ang
  solver <- ballistics_solver(inp)
  solver$set_max_range(600)
  sol <- solver$solve()
  expect_gt(sol$max_range, 595)

  obs <- solver$observation_at_range(500)
  expect_equal(obs$distance_m, 500, tolerance = 1e-6)
  expect_gt(obs$drop_m, 0)

  grid <- solver$sample_observations(100, 100)
  expect_true(is.data.frame(grid))
  expect_gte(nrow(grid), 6)

  pos <- solver$position_at_range(300)
  expect_length(pos, 3)

  # Low-level ODE & fast_integrate & derivatives
  v0 <- 800
  state0 <- c(0, -0.0381, 0, v0 * cos(z_ang), v0 * sin(z_ang), 0)
  fi <- fast_integrate(inp, state0, t_span = c(0, 3), horiz_m = 500, query_times = c(0.1, 0.5))
  expect_true(fi$success)
  expect_true(is.data.frame(fi$trajectory))
  expect_equal(nrow(fi$interpolated), 2)

  rk45 <- integrate_trajectory(state0, c(0, 1), list(mass_kg = 0.010886, bc = 0.243, drag_model = "G7"), method = "RK45")
  expect_true(is.data.frame(rk45))
  expect_gt(nrow(rk45), 10)

  deriv <- compute_derivatives(c(0, 0, 0), c(800, 0, 0), inp)
  expect_length(deriv, 6)
  expect_lt(deriv[4], 0) # drag decelerates x
  expect_lt(deriv[5], -9) # gravity pulls y down

  # Powder curves & constants
  curve <- data.frame(temp_c = c(0, 20, 40), mv = c(790, 800, 815))
  expect_equal(interpolate_powder_curve(curve, c(10, 30)), c(795, 807.5))
  expect_equal(parse_powder_sweep("0:40:20"), c(0, 20, 40))
  consts <- ballistics_constants()
  expect_equal(consts$G_ACCEL_MPS2, 9.80665)
})

test_that("solve_v1 explicit-SI JSON contract works", {
  req <- solve_request_v1(
    mass_kg = 0.010886,
    diameter_m = 0.0078232,
    drag_model = "g7",
    ballistic_coefficient = 0.243,
    muzzle_velocity_mps = 807.72,
    max_range_m = 600.0,
    zero_distance_m = 100.0,
    sight_height_m = 0.0381,
    twist_rate_m_per_turn = 0.254
  )
  res <- solve_v1(req)
  expect_equal(res$status, "ok")
  expect_gt(res$summary$actual_range_m, 595)
  expect_gt(length(res$samples), 5)
})

test_that("integrate_trajectory() runs RK45 and RK4 and refuses Euler", {
  params <- list(mass_kg = 175 * 0.00006479891, bc = 0.262, drag_model = "G7",
                 bullet_diameter = 0.308 * 0.0254)
  state <- c(0, 0, 0, 807.72, 0.92, 0)
  # 0.52.0 ran RK45 for "Euler": the same rows, and none at t_span[2].
  expect_error(integrate_trajectory(state, c(0, 0.7), params, method = "Euler"),
               "no Euler method", fixed = TRUE)
  expect_error(integrate_trajectory(state, c(0, 0.7), params, method = "Euler"),
               "use_rk4 = FALSE", fixed = TRUE)
  expect_error(integrate_trajectory(state, c(0, 0.7), params, method = "Verlet"))
  # RK4 steps to the end of the span, in steps of a thousandth of it here (0.7 ms, below
  # max_step and 1 ms).
  rk4 <- integrate_trajectory(state, c(0, 0.7), params, method = "RK4", max_step = 0.001)
  expect_equal(utils::tail(rk4$t, 1), 0.7, tolerance = 1e-12)
  expect_equal(nrow(rk4), 1001L)
})

test_that("BallisticsSolver setters return invisibly", {
  s <- ballistics_solver(ballistic_inputs(bc_value = 0.262, bc_type = "G7"))
  # 0.52.0 printed NULL after each of these at the console.
  expect_false(withVisible(s$set_max_range(500))$visible)
  expect_false(withVisible(s$set_time_step(0.001))$visible)
  expect_false(withVisible(s$set_wind_segments(list()))$visible)
  expect_false(withVisible(s$set_atmo_segments(list()))$visible)
  expect_silent(s$set_max_range(400))
})
