# The chi-square interval for a group's true sigma (engine 0.54.0).

test_that("radial_dispersion() carries the chi-square interval for the true sigma", {
  right <- c(0.4, -0.3, 0.9, -0.6, 0.1, 0.5, -0.2, -0.8, 0.3, 0.0)
  low <- c(-0.2, 0.6, 0.1, -0.5, 0.9, -0.7, 0.3, 0.2, -0.4, -0.1)
  d <- radial_dispersion(right, low)
  expect_equal(d$rayleigh_sigma, 0.5179678, tolerance = 1e-7)
  expect_identical(d$sigma_confidence, 0.9)
  expect_equal(d$rayleigh_sigma_lower, 0.40336, tolerance = 1e-5)
  expect_equal(d$rayleigh_sigma_upper, 0.70724, tolerance = 1e-5)
  # Independently, from R's own chi-square quantiles over 2(n - 1) = 18 degrees of freedom.
  S <- sum((right - mean(right))^2 + (low - mean(low))^2)
  expect_equal(c(d$rayleigh_sigma_lower, d$rayleigh_sigma_upper),
               sqrt(S / qchisq(c(0.95, 0.05), 18)), tolerance = 1e-9)
  d95 <- radial_dispersion(right, low, sigma_confidence = 0.95)
  expect_identical(d95$sigma_confidence, 0.95)
  expect_equal(c(d95$rayleigh_sigma_lower, d95$rayleigh_sigma_upper),
               sqrt(S / qchisq(c(0.975, 0.025), 18)), tolerance = 1e-9)
  expect_identical(d95[setdiff(names(d), c("sigma_confidence", "rayleigh_sigma_lower",
                                           "rayleigh_sigma_upper"))],
                   unclass(d)[setdiff(names(d), c("sigma_confidence", "rayleigh_sigma_lower",
                                                  "rayleigh_sigma_upper"))])
  for (bad in list(0, 1, 90, -0.5, NA_real_, "0.9", c(0.9, 0.95))) {
    expect_error(radial_dispersion(right, low, sigma_confidence = bad),
                 "sigma_confidence must be one number between 0 and 1", fixed = TRUE)
  }
  expect_output(print(d), "Sigma 90% CI: 0.4034 - 0.7072", fixed = TRUE)
  expect_output(print(d95), "Sigma 95% CI: 0.386 - 0.7554", fixed = TRUE)
})

test_that("a Monte Carlo run's dispersion carries the 90% sigma interval", {
  load <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
                           muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
                           sight_height = 0.0381)
  load$muzzle_angle <- calculate_zero_angle(load, 300)
  mc <- run_monte_carlo(load, seed = 1, params = list(num_simulations = 200,
                                                      velocity_std_dev = 3,
                                                      angle_std_dev = 0.0003,
                                                      target_distance = 300))
  hit <- mc$impacts[mc$impacts$reached_target, ]
  again <- radial_dispersion(hit$z, hit$y)
  expect_identical(mc$dispersion$sigma_confidence, 0.9)
  expect_equal(mc$dispersion[c("rayleigh_sigma_lower", "rayleigh_sigma_upper")],
               again[c("rayleigh_sigma_lower", "rayleigh_sigma_upper")], tolerance = 1e-12)
})
