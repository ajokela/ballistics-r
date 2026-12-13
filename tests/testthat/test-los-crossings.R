# The exact line-of-sight crossings of a sampled trajectory (engine 0.54.0).

test_that("a sampled solve returns the exact line-of-sight crossings beside its flags", {
  load <- function(sight, zero) {
    ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                     muzzle_velocity = 2700, bullet_diameter = 0.308, sight_height = sight,
                     target_distance = zero, enable_trajectory_sampling = TRUE,
                     sample_interval = 100)
  }
  far <- solve_trajectory(load(1.5, 200), max_range = 400, units = "imperial",
                          auto_zero = TRUE)
  expect_equal(far$sampled_points$distance_yd[far$sampled_points$flags == "zero_crossing"],
               c(0, 200))
  expect_equal(far$line_of_sight_crossings_yd, c(28.1077, 200.0019), tolerance = 1e-5)
  expect_null(far$line_of_sight_crossings_m)
  # Zeroed at 100 yd with a 2 in sight, both crossings lie nearest the 100 yd sample: 0.53.0
  # flagged none, and the flag alone cannot say there are two.
  near <- solve_trajectory(load(2, 100), max_range = 300, units = "imperial", auto_zero = TRUE)
  expect_identical(near$sampled_points$flags[2], "zero_crossing,apex")
  expect_equal(near$line_of_sight_crossings_yd, c(77.463, 99.6563), tolerance = 1e-5)
  # Metric: metres, under the field's own name.
  m <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 168 * 0.00006479891,
                        muzzle_velocity = 2700 * 0.3048, bullet_diameter = 0.308 * 0.0254,
                        sight_height = 2 * 0.0254, target_distance = 100 * 0.9144,
                        enable_trajectory_sampling = TRUE, sample_interval = 100 * 0.9144)
  metric <- solve_trajectory(m, max_range = 300 * 0.9144, auto_zero = TRUE)
  expect_equal(metric$line_of_sight_crossings_m / 0.9144, near$line_of_sight_crossings_yd,
               tolerance = 1e-9)
  # Without sampling there are none.
  plain <- solve_trajectory(modifyList(load(2, 100), list(enable_trajectory_sampling = FALSE)),
                            max_range = 300, units = "imperial", auto_zero = TRUE)
  expect_identical(plain$line_of_sight_crossings_yd, numeric(0))
})

test_that("sample_trajectory() gives the exact crossings as an attribute", {
  v0 <- 2650 * 0.3048
  angle <- 1.137 / 1000
  mass <- 175 * 0.00006479891
  tr <- integrate_trajectory(c(0, 0, 0, v0 * cos(angle), v0 * sin(angle), 0), t_span = c(0, 0.7),
                             params = list(mass_kg = mass, bc = 0.262, drag_model = "G7",
                                           bullet_diameter = 0.308 * 0.0254))
  smp <- sample_trajectory(tr, outputs = list(sight_height_m = 1.5 * 0.0254,
                                              target_distance_horiz_m = 500 * 0.9144),
                           step_m = 100 * 0.9144, mass_kg = mass)
  expect_s3_class(smp, "data.frame")
  # Both crossings (59.29 and 98.22 yd) lie nearest the 100 yd sample; 0.53.0 flagged none.
  expect_equal(attr(smp, "line_of_sight_crossings_m") / 0.9144, c(59.2857, 98.2205),
               tolerance = 1e-5)
  expect_identical(smp$flags[2], "zero_crossing,apex")
})
