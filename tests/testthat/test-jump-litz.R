# aerodynamic_jump() and crosswind_jump_sensitivity() run the solvers' jump (engine 0.54.0):
# Litz's estimator on the bullet's Miller Sg.

test_that("aerodynamic_jump() gives the jump the solvers fly: Litz's estimator on the Miller Sg", {
  v <- 2650 * 0.3048
  d <- 0.308 * 0.0254
  m <- 175 * 0.00006479891
  jump <- function(twist, len = 1.24 * 0.0254, ...) {
    aerodynamic_jump(muzzle_velocity_mps = v, crosswind_mps = 10 * 0.44704, caliber_m = d,
                     mass_kg = m, twist_rate_inches = twist, bullet_length_m = len,
                     ...)$vertical_jump_moa
  }
  # 175 gr .308, 1.24 in, 10 mph from the right. 0.53.0 gave 0.0722, 0.0704 and 0.0683 MOA.
  expect_equal(round(jump(8), 4), 0.6008)
  expect_equal(round(jump(10), 4), 0.4649)
  expect_equal(round(jump(14), 4), 0.3466)
  # Left out, the length is the engine's estimate (1.222 in): 0.477 MOA.
  expect_equal(round(jump(10, len = NULL), 3), 0.477)
  # The same jump a solve flies for the same bullet.
  load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = m,
                           muzzle_velocity = v, bullet_diameter = d,
                           bullet_length = 1.24 * 0.0254, twist_rate = 10,
                           wind_speed = 10 * 0.44704, wind_angle = pi / 2,
                           enable_aerodynamic_jump = TRUE)
  expect_equal(jump(10), aerodynamic_jump_launch_offset(load) * 180 / pi * 60, tolerance = 1e-6)
  expect_equal(jump(10), solve_trajectory(load, max_range = 100)$aerodynamic_jump$vertical_jump_moa,
               tolerance = 1e-9)
  # A wind from the left, or a left-hand twist, jumps down; the estimator has no other parts.
  j <- aerodynamic_jump(v, crosswind_mps = -10 * 0.44704, caliber_m = d, mass_kg = m,
                        twist_rate_inches = 10, bullet_length_m = 1.24 * 0.0254)
  expect_equal(j$vertical_jump_moa, -jump(10), tolerance = 1e-12)
  expect_identical(c(j$horizontal_jump_moa, j$magnus_component_moa, j$yaw_component_moa),
                   c(0, 0, 0))
  expect_equal(jump(10, is_right_twist = FALSE), -jump(10), tolerance = 1e-12)
  # Thinner air raises Sg, and so the jump.
  expect_gt(jump(10, air_density_kg_m3 = 1.0), jump(10))
  # A tip raises Sg too; it needs the length and must be shorter than it.
  expect_gt(jump(10, plastic_tip_length_m = 0.1 * 0.0254), jump(10))
  expect_error(jump(10, len = NULL, plastic_tip_length_m = 0.003),
               paste0("aerodynamic_jump(): plastic_tip_length_m = 0.003 m without ",
                      "bullet_length_m: a plastic tip length needs the bullet's whole length"),
               fixed = TRUE)
  expect_error(jump(10, plastic_tip_length_m = 0.04), "must be shorter than the bullet",
               fixed = TRUE)
})

test_that("the jump helpers warn for the arguments Litz's estimator does not use", {
  v <- 2650 * 0.3048
  d <- 0.308 * 0.0254
  m <- 175 * 0.00006479891
  base <- aerodynamic_jump(v, crosswind_mps = 4.4704, caliber_m = d, mass_kg = m,
                           twist_rate_inches = 10)
  expect_warning(
    got <- aerodynamic_jump(v, crosswind_mps = 4.4704, caliber_m = d, mass_kg = m,
                            twist_rate_inches = 10, initial_yaw_rad = 0.01),
    "aerodynamic_jump() ignores initial_yaw_rad: Litz's estimator has no yaw term. Leave it out.",
    fixed = TRUE
  )
  expect_identical(got, base)
  expect_warning(aerodynamic_jump(v, crosswind_mps = 4.4704, caliber_m = d, mass_kg = m,
                                  twist_rate_inches = 10, barrel_length_m = 0.5),
                 "ignores barrel_length_m: Litz's estimator has no barrel term", fixed = TRUE)
  expect_warning(crosswind_jump_sensitivity(v, spin_rate(v, 10)$rad_s, d, m,
                                            twist_rate_inches = 10),
                 "crosswind_jump_sensitivity() ignores spin_rate_rad_s: the twist and the velocity set the spin",
                 fixed = TRUE)
  expect_no_warning(aerodynamic_jump(v, NULL, 4.4704, d, m, twist_rate_inches = 10))
})

test_that("crosswind_jump_sensitivity() is the solvers' jump per m/s of crosswind", {
  v <- 2650 * 0.3048
  d <- 0.308 * 0.0254
  m <- 175 * 0.00006479891
  stated <- crosswind_jump_sensitivity(v, caliber_m = d, mass_kg = m, twist_rate_inches = 10,
                                       bullet_length_m = 1.24 * 0.0254)
  estimated <- crosswind_jump_sensitivity(v, caliber_m = d, mass_kg = m, twist_rate_inches = 10)
  # 0.53.0: 0.0154 MOA per m/s (0.0069 per mph).
  expect_equal(round(stated * 0.44704, 4), 0.0465)
  expect_equal(round(estimated * 0.44704, 4), 0.0477)
  expect_equal(round(stated, 4), 0.1040)
  expect_equal(stated * 10 * 0.44704,
               aerodynamic_jump(v, crosswind_mps = 10 * 0.44704, caliber_m = d, mass_kg = m,
                                twist_rate_inches = 10,
                                bullet_length_m = 1.24 * 0.0254)$vertical_jump_moa,
               tolerance = 1e-12)
})
