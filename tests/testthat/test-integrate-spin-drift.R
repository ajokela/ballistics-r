# integrate_trajectory()'s enable_spin_drift adds the Litz spin drift, and its params take a
# plastic tip (engine 0.54.0). Through 0.53.0 the switch only turned the Magnus force off.

# A 175 gr .308, 1.24 in long, from a 1:10 twist, G7 0.262 at 2650 ft/s, launched level and
# flown to 900 m.
v0 <- 2650 * 0.3048
launch <- c(0, 0, 0, v0, 0, 0)
p308 <- list(mass_kg = 175 * 0.00006479891, bc = 0.262, drag_model = "G7",
             bullet_diameter = 0.308 * 0.0254, bullet_length = 1.24 * 0.0254, twist_rate = 10,
             target_distance_m = 900)
fly <- function(extra = list(), method = "RK45") {
  integrate_trajectory(launch, c(0, 5), c(p308, extra), method, 1e-6, 0.01)
}
# The bullet's launch Sg in standard air, as effective_sg() forms it.
sg_308 <- function(tip = NULL) {
  effective_sg(ballistic_inputs(bullet_mass = p308$mass_kg, muzzle_velocity = v0,
                                bullet_diameter = p308$bullet_diameter,
                                bullet_length = p308$bullet_length, twist_rate = 10,
                                plastic_tip_length = tip))
}
# Litz's drift in metres for `sg` after `t` seconds, positive right.
litz_m <- function(sg, t) 1.25 * (sg + 1.2) * t^1.83 * 0.0254

test_that("enable_spin_drift adds the Litz drift of the launch Sg to every row", {
  sg <- sg_308()
  expect_equal(sg, 2.415598, tolerance = 1e-6)
  for (method in c("RK45", "RK4")) {
    plain <- fly(method = method)
    spun <- fly(list(enable_spin_drift = TRUE), method)
    expect_identical(plain$z[nrow(plain)], 0)
    expect_equal(spun$z - plain$z, litz_m(sg, spun$t), tolerance = 1e-9, label = method)
    for (axis in c("t", "x", "y", "vx", "vy", "vz")) {
      expect_identical(spun[[axis]], plain[[axis]], label = paste(method, axis))
    }
    # 0.53.0 ended at 0 m sideways; the drift is now 0.284 m right at 900 m.
    expect_identical(tail(spun$x, 1), 900)
    expect_equal(tail(spun$z, 1), 0.284408, tolerance = 1e-5, label = method)
  }
  # A left-hand twist drifts left by as much.
  left <- fly(list(enable_spin_drift = TRUE, is_twist_right = FALSE))
  expect_equal(left$z, -fly(list(enable_spin_drift = TRUE))$z, tolerance = 1e-12)
})

test_that("the spin drift adds to the Coriolis drift, and keeps the Magnus force off", {
  omega <- 7.292115e-5 * c(cos(pi / 4), sin(pi / 4), 0)  # 45 degrees N, shooting north
  coriolis <- fly(list(enable_coriolis = TRUE, omega_vector = omega))
  both <- fly(list(enable_coriolis = TRUE, omega_vector = omega, enable_spin_drift = TRUE))
  spun <- fly(list(enable_spin_drift = TRUE))
  expect_gt(tail(coriolis$z, 1), 0.06)
  expect_identical(both$t, coriolis$t)
  expect_equal(both$z - coriolis$z, litz_m(sg_308(), both$t), tolerance = 1e-12)
  # As in every solve: with the spin drift on, enable_magnus flies no Magnus force.
  expect_identical(fly(list(enable_spin_drift = TRUE, enable_magnus = TRUE)), spun)
})

test_that("params$plastic_tip_length raises the spin drift's Sg, and is refused as elsewhere", {
  tip <- 0.12 * 0.0254
  sg_tip <- sg_308(tip)
  tipped <- fly(list(enable_spin_drift = TRUE, plastic_tip_length = tip))
  expect_equal(tipped$z - fly()$z, litz_m(sg_tip, tipped$t), tolerance = 1e-9)
  expect_gt(tail(tipped$z, 1), tail(fly(list(enable_spin_drift = TRUE))$z, 1))
  expect_error(fly(list(plastic_tip_length = 0.04)),
               paste0("plastic_tip_length = 0.04 m with bullet_length = 0.03149[0-9]* m: the ",
                      "plastic tip must be shorter than the bullet"))
  no_length <- p308
  no_length$bullet_length <- NULL
  expect_error(integrate_trajectory(launch, c(0, 5), c(no_length, plastic_tip_length = tip)),
               "a plastic tip length needs the bullet's whole length", fixed = TRUE)
  # A misspelt name warns, naming the field.
  expect_warning(fly(list(tip_length = tip)), "Did you mean `plastic_tip_length`?", fixed = TRUE)
})
