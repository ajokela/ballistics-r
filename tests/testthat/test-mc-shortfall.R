# Monte Carlo runs say when most trials fall short of the target (engine 0.54.0).

test_that("Monte Carlo warns when most trials fall short of the target, in the run's units", {
  load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
                           muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5)
  p <- list(num_simulations = 50, velocity_std_dev = 10, target_distance = 600)
  expect_warning(
    mc <- run_monte_carlo(load, seed = 1, units = "imperial", params = p),
    paste0("run_monte_carlo(): 100.0 % of the trials fell short of the target distance, 600 ",
           "yd: each is launched from a bore 4.9 ft above the ground at muzzle_angle 0 ",
           "(level), with no zero solved, and a trial that reaches the ground first is a miss. ",
           "Zero the rifle at the target first, as the CLI's monte-carlo --auto-zero does: ",
           "inputs$muzzle_angle <- calculate_zero_angle(inputs, 600, units = \"imperial\"). Or ",
           "raise the bore with inputs$muzzle_height."),
    fixed = TRUE
  )
  expect_identical(mc$target_shortfall_fraction, 1)
  # The remedy the warning names: zeroed at the target, every trial arrives and none warns.
  load$muzzle_angle <- calculate_zero_angle(load, 600, units = "imperial")
  expect_no_warning(zeroed <- run_monte_carlo(load, seed = 1, units = "imperial", params = p))
  expect_identical(zeroed$target_shortfall_fraction, 0)
  # An aimed shot that still falls short names its angle; a higher bore its height.
  load$muzzle_angle <- 0.001
  expect_warning(run_monte_carlo(load, seed = 1, units = "imperial", params = p),
                 "at the inputs' muzzle_angle, 0.001 rad (0.0572958 degrees)", fixed = TRUE)
  # Without a target distance, the plane is where the undisturbed bullet lands: no warning.
  load$muzzle_angle <- NULL
  expect_no_warning(run_monte_carlo(load, seed = 1, units = "imperial",
                                    params = list(num_simulations = 20, velocity_std_dev = 10)))
  # The adaptive run is metric.
  si <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175 * 0.00006479891,
                         muzzle_velocity = 2650 * 0.3048, bullet_diameter = 0.308 * 0.0254,
                         sight_height = 1.5 * 0.0254)
  expect_warning(
    run_monte_carlo_adaptive(si, seed = 1, params = list(velocity_std_dev = 3,
                                                         target_distance = 500),
                             convergence = list(target_half_width = 0.05, min_samples = 100,
                                                batch_size = 100, max_samples = 200)),
    paste0("run_monte_carlo_adaptive(): 100.0 % of the trials fell short of the target ",
           "distance, 500 m: each is launched from a bore 1.5 m above the ground"),
    fixed = TRUE
  )
  # The rule and the bore height are the engine's.
  rule <- ballistics:::rust_monte_carlo_shortfall_rule()
  expect_identical(rule, list(bore_height_m = 1.5, note_above = 0.5))
})
