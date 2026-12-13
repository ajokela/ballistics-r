# Below 1120 ft/s Miller's velocity correction keeps its 1120 ft/s value (engine 0.54.0). Through
# 0.53.0 it kept falling, so a subsonic load read less stable than it is.

# A 300 BLK 220 gr .308, 1.5 in long, from a 1:8 in twist at 1000 ft/s.
blk <- ballistic_inputs(muzzle_velocity = 1000 * 0.3048, bc_value = 0.6, bc_type = "G1",
                        bullet_mass = 220 * 0.00006479891, bullet_diameter = 0.308 * 0.0254,
                        bullet_length = 1.5 * 0.0254, twist_rate = 8)

test_that("every Miller stability function holds the velocity correction at 1120 ft/s", {
  # 0.53.0: 1.973349 from each of the three.
  expect_equal(effective_sg(blk), 2.04932, tolerance = 1e-6)
  expect_identical(stability_coefficient(blk), effective_sg(blk))
  expect_equal(dynamic_stability_spin(220, 1000 * 0.3048, 2 * pi * 1000 * 12 / 8, 0.308, 1.5),
               effective_sg(blk), tolerance = 1e-12)
  # 0.53.0: 1.726956.
  expect_equal(advanced_stability(220, 1000, 8, 0.308, 1.5), 1.793442, tolerance = 1e-6)
  # The CLI's `stability -m 220 -d 0.308 -l 1.5 -t 8 -v 1000`; 0.53.0 gave 1.97, 9.2 and 11.2.
  row <- read.csv(text = stability_report(220, 0.308, 1.5, 8, 1000, units = "imperial",
                                          format = "csv"))
  expect_identical(row$sg, 2.05)
  expect_identical(row$min_twist_sg1.5, 9.4)
  expect_identical(row$min_twist_sg1.0, 11.5)
  # At and above 1120 ft/s nothing moves: the two speeds give one velocity term.
  at_floor <- blk
  at_floor$muzzle_velocity <- 1120 * 0.3048
  expect_equal(effective_sg(blk), effective_sg(at_floor), tolerance = 1e-12)
})

test_that("a subsonic solve flies the floored Sg in its spin drift and jump", {
  inp <- ballistic_inputs(muzzle_velocity = 1000, bc_value = 0.6, bc_type = "G1",
                          bullet_mass = 220, bullet_diameter = 0.308, bullet_length = 1.5,
                          twist_rate = 8, sight_height = 1.5, use_enhanced_spin_drift = TRUE)
  inp$muzzle_angle <- calculate_zero_angle(inp, 100, units = "imperial")
  # 0.53.0: 1.654107 in at 200 yd.
  drift <- solve_trajectory(inp, max_range = 200, units = "imperial")$points$z
  expect_equal(tail(drift, 1), 1.693707, tolerance = 1e-6)
  inp$use_enhanced_spin_drift <- FALSE
  inp$enable_aerodynamic_jump <- TRUE
  inp$wind_speed <- 10
  inp$wind_angle <- pi / 2
  # 0.53.0: 0.4004517 MOA in a 10 mph wind from the right.
  jump <- solve_trajectory(inp, max_range = 200, units = "imperial")$aerodynamic_jump
  expect_equal(jump[[1]], 0.4080489, tolerance = 1e-6)
})
