# crosswind_jump_sensitivity() and aerodynamic_jump() take the twist in inches per turn too.

test_that("the jump functions take the twist in inches, the same bits as in calibers", {
  sr <- spin_rate(823, 10)$rad_s
  # An exact conversion: 8 in per turn on a 0.25 in bullet is 32 calibers, with no rounding
  # (8 * 0.0254 and 0.25 * 0.0254 are the same double scaled by powers of two).
  cal <- 0.25 * 0.0254
  expect_identical(8 * 0.0254 / cal, 32)
  expect_identical(
    crosswind_jump_sensitivity(823, sr, cal, 0.0065, twist_rate_inches = 8),
    crosswind_jump_sensitivity(823, sr, cal, 0.0065, twist_rate_calibers = 32)
  )
  expect_identical(
    aerodynamic_jump(823, sr, 4.4704, cal, 0.0065, twist_rate_inches = 8),
    aerodynamic_jump(823, sr, 4.4704, cal, 0.0065, twist_rate_calibers = 32)
  )
  # Any twist: inches convert with the bullet's diameter, as written in the help.
  d <- 0.308 * 0.0254
  for (t in c(7, 8.5, 10, 12, 14)) {
    expect_identical(
      crosswind_jump_sensitivity(823, sr, d, 0.010886, twist_rate_inches = t),
      crosswind_jump_sensitivity(823, sr, d, 0.010886, twist_rate_calibers = t * 0.0254 / d)
    )
    expect_identical(
      aerodynamic_jump(823, sr, 4.4704, d, 0.010886, twist_rate_inches = t),
      aerodynamic_jump(823, sr, 4.4704, d, 0.010886, twist_rate_calibers = t * 0.0254 / d)
    )
  }
  # Positional calls written before twist_rate_inches still work.
  expect_identical(
    crosswind_jump_sensitivity(823, sr, 0.00782, 0.010886, 10 / 0.308, TRUE),
    crosswind_jump_sensitivity(823, sr, 0.00782, 0.010886, twist_rate_calibers = 10 / 0.308)
  )
  expect_identical(
    aerodynamic_jump(823, sr, 4.4704, 0.00782, 0.010886, 0.6, 32.5, TRUE, 0, 1.225),
    aerodynamic_jump(823, sr, 4.4704, 0.00782, 0.010886, barrel_length_m = 0.6)
  )
})

test_that("the jump functions refuse both twists, and crosswind_jump_sensitivity() neither", {
  sr <- spin_rate(823, 10)$rad_s
  expect_error(crosswind_jump_sensitivity(823, sr, 0.00782, 0.010886),
               "needs the barrel twist: give twist_rate_inches")
  expect_error(crosswind_jump_sensitivity(823, sr, 0.00782, 0.010886,
                                          twist_rate_calibers = 32.5, twist_rate_inches = 10),
               "got both twist_rate_calibers and twist_rate_inches")
  expect_error(crosswind_jump_sensitivity(823, sr, 0.00782, 0.010886, twist_rate_inches = "10"),
               "twist_rate_inches must be one number")
  expect_error(aerodynamic_jump(823, sr, 4.4704, 0.00782, 0.010886,
                                twist_rate_calibers = 32.5, twist_rate_inches = 10),
               "got both twist_rate_calibers and twist_rate_inches")
  # aerodynamic_jump() keeps its 32.5-caliber default when neither is given.
  expect_identical(aerodynamic_jump(823, sr, 4.4704, 0.00782, 0.010886),
                   aerodynamic_jump(823, sr, 4.4704, 0.00782, 0.010886,
                                    twist_rate_calibers = 32.5))
})
