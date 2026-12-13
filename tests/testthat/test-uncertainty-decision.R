test_that("Monte Carlo, adaptive MC, mc_stats, WEZ, and special math work", {
  inp <- ballistic_inputs(
    bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
    muzzle_velocity = 807.72, bullet_diameter = 0.0078232, sight_height = 0.0381
  )
  # Zeroed at the 500 m target: zeroed at 100 m from the Monte Carlo's 1.5 m bore, every trial
  # reaches the ground short of 500 m, which now warns.
  inp$muzzle_angle <- calculate_zero_angle(inp, 500)

  mc <- run_monte_carlo(
    inp,
    params = list(
      num_simulations = 50, velocity_std_dev = 3.0, angle_std_dev = 0.0003,
      bc_std_dev = 0.005, target_distance = 500
    ),
    seed = 123,
    hit_radius = 0.3
  )
  expect_s3_class(mc, "ballistics_mc")
  expect_equal(nrow(mc$impacts), 50)
  expect_true(mc$hit_probability >= 0 && mc$hit_probability <= 1)

  amc <- run_monte_carlo_adaptive(
    inp,
    params = list(velocity_std_dev = 3.0, angle_std_dev = 0.0003, target_distance = 500),
    convergence = list(level = "p95", target_half_width = 0.15, min_samples = 20, max_samples = 200, batch_size = 20),
    hit_radius_m = 0.3,
    seed = 7
  )
  expect_gte(amc$samples, 20)

  w <- welford()
  w$push(c(1, 2, 3, 4, 5))
  expect_equal(w$mean(), 3.0)
  expect_equal(w$sample_variance(), 2.5)

  cs <- confidence_sequence("p95")
  cs$update_batch(80, 100)
  b <- cs$bounds()
  expect_true(b[1] < 0.8 && b[2] > 0.8)

  wi <- wilson_interval(80, 100, "p95")
  expect_true(wi[1] < 0.8 && wi[2] > 0.8)

  # Special math
  expect_equal(special_erf(0), 0, tolerance = 1e-12)
  expect_equal(special_normal_cdf(0), 0.5, tolerance = 1e-12)
  expect_equal(special_ln_gamma(5), lgamma(5), tolerance = 1e-9)

  # WEZ
  wez <- compute_wez(
    velocity = 807.72, bc = 0.243, mass = 0.010886, diameter = 0.0078232,
    num_sims = 40, velocity_std = 3.0, wind_call_error = 1.0,
    target_size = "30x50", wez_start = 200, wez_end = 600, wez_step = 200,
    drag_model = "G7", units = "metric"
  )
  expect_s3_class(wez, "ballistics_wez")
  expect_equal(length(wez$rows), 3)
})

test_that("perturbation, explain_difference, error_budget, and tolerance_envelope work", {
  axes <- perturbation_axes()
  expect_true(is.data.frame(axes))
  expect_equal(nrow(axes), 32)

  base_req <- solve_request_v1(
    mass_kg = 0.010886,
    diameter_m = 0.0078232,
    drag_model = "g7",
    ballistic_coefficient = 0.243,
    muzzle_velocity_mps = 807.72,
    max_range_m = 800.0,
    zero_distance_m = 100.0,
    sight_height_m = 0.0381,
    twist_rate_m_per_turn = 0.254,
    wind = list(speed_mps = 4.0, direction_from_rad = pi / 2)
  )
  solved <- solve_v1(base_req)
  resolved_a <- solved$resolved_request

  obs <- perturbation_evaluate(base_req, c(300, 600))
  expect_equal(nrow(obs), 2)

  mv_read <- perturbation_read_axis(resolved_a, "muzzle_velocity_mps")
  expect_equal(mv_read, 807.72, tolerance = 1e-6)

  cd <- perturbation_central_difference(resolved_a, "muzzle_velocity_mps", c(500))
  expect_equal(nrow(cd), 1)
  expect_lt(cd$d_drop_d_x[1], 0) # faster MV -> less drop

  # Explain difference between two velocities
  req_b <- perturbation_with_axis(resolved_a, "muzzle_velocity_mps", 830.0)
  diff_rep <- explain_difference(resolved_a, req_b, c(500))
  expect_equal(length(diff_rep$rows), 1)

  # Error budget
  tgt <- list(shape = "circle", radius_m = 0.25)
  eb <- error_budget(
    resolved_a,
    sources = list(muzzle_velocity_mps = 3.0, wind_speed = 1.0),
    ranges_m = c(500),
    target = tgt
  )
  expect_s3_class(eb, "ballistics_error_budget")
  expect_equal(length(eb$rows), 1)
  expect_true(eb$rows[[1]]$p_hit > 0 && eb$rows[[1]]$p_hit <= 1)

  # Tolerance envelope
  tol <- tolerance_envelope(
    resolved_a,
    axes = c("muzzle_velocity_mps", "wind_speed"),
    range_m = 500,
    target = tgt,
    domains = list(muzzle_velocity_mps = c(700, 950), wind_speed = c(0, 15))
  )
  expect_s3_class(tol, "ballistics_tolerance")
  expect_equal(length(tol$axes), 2)

  # R closure callback via perturbation_bisect_axis
  mv_bound <- perturbation_bisect_axis(
    resolved_a,
    axis = "muzzle_velocity_mps",
    range_m = 500,
    lower = 700,
    upper = 950,
    predicate = function(obs) obs$drop_m < 1.5,
    tolerance = 1e-2
  )
  expect_true(is.numeric(mv_bound) && mv_bound > 700 && mv_bound < 950)
})

test_that("the streaming accumulators update invisibly", {
  # 0.52.0 printed NULL after every push and update at the console.
  w <- welford()
  expect_false(withVisible(w$push(c(1, 2, 3)))$visible)
  expect_silent(w$push(4))
  expect_equal(w$mean(), 2.5)
  cs <- confidence_sequence("p95")
  expect_false(withVisible(cs$update(c(TRUE, FALSE)))$visible)
  expect_false(withVisible(cs$update_batch(3, 5))$visible)
  canvas <- terminal_canvas(10, 5)
  expect_false(withVisible(canvas$set(1, 1))$visible)
})
