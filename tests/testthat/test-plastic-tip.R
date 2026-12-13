# The plastic tip of engine 0.54.0: `plastic_tip_length` in the inputs list and the stability
# report, refused as the engine refuses it, and the Courtney & Miller correction it applies.

# A tipped 178 gr .308, 1.40 in long with a 0.12 in plastic tip, 2650 ft/s from a 1:10 twist.
tipped_si <- function(tip_in = NULL) {
  ballistic_inputs(bullet_mass = 178 * 0.00006479891, muzzle_velocity = 2650 * 0.3048,
                   bullet_diameter = 0.308 * 0.0254, bullet_length = 1.40 * 0.0254,
                   twist_rate = 10,
                   plastic_tip_length = if (is.null(tip_in)) NULL else tip_in * 0.0254)
}

test_that("stability_report() takes the plastic tip: Sg 1.73 without it, 2.05 with it, as the CLI", {
  # `ballistics stability -m 178 -d 0.308 -l 1.40 -t 10 -v 2650` prints "Stability Factor (Sg):
  # 1.73"; with `--plastic-tip-length 0.12` it prints 2.05 and a "Plastic Tip: 0.120" line.
  plain <- stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial")
  tip <- stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                          plastic_tip_length = 0.12)
  expect_match(plain, "Stability Factor (Sg):           1.73", fixed = TRUE)
  expect_no_match(plain, "Plastic Tip", fixed = TRUE)
  expect_match(tip, "Stability Factor (Sg):           2.05", fixed = TRUE)
  expect_match(tip, "Plastic Tip:                0.120   \"", fixed = TRUE)
  expect_match(tip, "Min Twist (Sg=1.5):           1:11.7\"", fixed = TRUE)
  # The CLI's -o json and -o csv for the tipped bullet.
  js <- stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                         plastic_tip_length = 0.12, format = "json")
  expect_match(js, "\"plastic_tip_length\": 0.12,", fixed = TRUE)
  expect_match(js, "\"stability_factor\": 2.05,", fixed = TRUE)
  expect_match(js, "\"min_twist_sg_1_5\": 11.69,", fixed = TRUE)
  expect_match(js, "\"min_twist_sg_1_0\": 14.32,", fixed = TRUE)
  expect_no_match(stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                                   format = "json"), "plastic_tip_length", fixed = TRUE)
  expect_identical(
    stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                     plastic_tip_length = 0.12, format = "csv"),
    paste0("sg,status,twist_rate,min_twist_sg1.5,min_twist_sg1.0,length,velocity,",
           "plastic_tip_length\n2.05,Fully Stable,10.0,11.7,14.3,1.400,2650,0.120\n")
  )
  # A tip of 0 is no tip; metric takes millimetres.
  expect_identical(stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                                    plastic_tip_length = 0), plain)
  expect_match(stability_report(178 * 0.06479891, 0.308 * 25.4, 1.40 * 25.4, 254,
                                2650 * 0.3048, plastic_tip_length = 0.12 * 25.4),
               "Stability Factor (Sg):           2.05", fixed = TRUE)
})

test_that("a plastic tip the engine cannot fly is refused, in the caller's names and unit", {
  expect_error(stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
                                plastic_tip_length = 1.40),
               paste0("stability_report(): plastic_tip_length = 1.4 in with length = 1.4 in: ",
                      "the plastic tip must be shorter than the bullet (its length includes ",
                      "the tip)"), fixed = TRUE)
  expect_error(stability_report(178, 7.82, 35.56, 254, 808, plastic_tip_length = -1),
               "plastic_tip_length = -1 mm with length = 35.56 mm: the plastic tip length must not be negative",
               fixed = TRUE)
  load <- ballistic_inputs(bc_value = 0.5, bc_type = "G1", bullet_mass = 178,
                           muzzle_velocity = 2650, bullet_diameter = 0.308,
                           bullet_length = 1.40, plastic_tip_length = 1.45)
  expect_error(solve_trajectory(load, max_range = 100, units = "imperial"),
               paste0("plastic_tip_length = 1.45 in with bullet_length = 1.4 in: the plastic ",
                      "tip must be shorter than the bullet"), fixed = TRUE)
  # An estimated length is a metal bullet's: a tip needs the stated one.
  load$bullet_length <- NULL
  load$plastic_tip_length <- 0.12
  expect_error(calculate_zero_angle(load, 100, units = "imperial"),
               paste0("plastic_tip_length = 0.12 in without bullet_length: a plastic tip ",
                      "length needs the bullet's whole length, tip included"), fixed = TRUE)
  expect_error(run_monte_carlo(load, units = "imperial", seed = 1,
                               params = list(num_simulations = 5)),
               "plastic_tip_length = 0.12 in without bullet_length", fixed = TRUE)
  # SI-only functions refuse in the engine's words, in metres.
  expect_error(effective_sg(modifyList(tipped_si(), list(plastic_tip_length = 0.04))),
               paste0("plastic_tip_length = 0.04 m with bullet_length = 0.0355[0-9]* m: the ",
                      "plastic tip must be shorter than the bullet"))
  expect_error(stability_coefficient(modifyList(tipped_si(), list(plastic_tip_length = NaN))),
               "the plastic tip length must be a finite number", fixed = TRUE)
})

test_that("the inputs list's plastic_tip_length is courtney_miller_plastic_tip()'s correction", {
  sg0 <- effective_sg(tipped_si())
  sg1 <- effective_sg(tipped_si(0.12))
  expect_equal(sg0, 1.728864, tolerance = 1e-6)
  expect_equal(sg1, 2.049648, tolerance = 1e-6)
  expect_equal(courtney_miller_plastic_tip(sg0, 0.308, 1.40, 0.12), sg1, tolerance = 1e-14)
  expect_identical(stability_coefficient(tipped_si(0.12)), sg1)
  # The factor (1 + L^2) / (1 + Lm^2), lengths in calibers.
  L <- 1.40 / 0.308
  Lm <- 1.28 / 0.308
  expect_equal(sg1 / sg0, (1 + L^2) / (1 + Lm^2), tolerance = 1e-12)
  # The advanced model's Sg for a hunting nose takes the same factor: 1.59 to 1.89.
  adv <- advanced_stability(178, 2650, 10, caliber_inches = 0.308, length_inches = 1.40,
                            bullet_type = "hunting")
  expect_equal(round(adv, 2), 1.59)
  expect_equal(round(courtney_miller_plastic_tip(adv, 0.308, 1.40, 0.12), 2), 1.89)
  # It refuses what the inputs field refuses (through 0.53.0 it returned the Sg unchanged).
  expect_error(courtney_miller_plastic_tip(1.5, 0.308, 1.40, 1.40),
               paste0("courtney_miller_plastic_tip(): tip_length_inches = 1.4 in with ",
                      "total_length_inches = 1.4 in: the plastic tip must be shorter than ",
                      "the bullet"), fixed = TRUE)
  expect_error(courtney_miller_plastic_tip(1.5, 0.308, 1.40, -0.1),
               "the plastic tip length must not be negative", fixed = TRUE)
  expect_error(courtney_miller_plastic_tip(1.5, 0.308, 0, 0.1),
               "a plastic tip length needs the bullet's whole length", fixed = TRUE)
  expect_identical(courtney_miller_plastic_tip(1.5, 0.308, 1.40, 0), 1.5)
})

test_that("every solve flies the tip: the spin drift rises with Sg, the same in both unit systems", {
  imp <- function(tip) {
    ballistic_inputs(bc_value = 0.24, bc_type = "G7", bullet_mass = 178,
                     muzzle_velocity = 2650, bullet_diameter = 0.308, bullet_length = 1.40,
                     twist_rate = 10, sight_height = 1.5, use_enhanced_spin_drift = TRUE,
                     plastic_tip_length = tip)
  }
  drift <- function(tr) tail(tr$points$z, 1)
  plain <- solve_trajectory(imp(NULL), max_range = 800, units = "imperial", auto_zero = TRUE)
  tip <- solve_trajectory(imp(0.12), max_range = 800, units = "imperial", auto_zero = TRUE)
  expect_gt(drift(tip), drift(plain))
  # Litz's drift goes as Sg + 1.2: the ratio is the tip's.
  expect_equal(drift(tip) / drift(plain), (2.049648 + 1.2) / (1.728864 + 1.2), tolerance = 1e-3)
  si <- imp(0.12)
  si[c("bullet_mass", "muzzle_velocity", "bullet_diameter", "bullet_length",
       "plastic_tip_length", "sight_height")] <- list(
    178 * 0.00006479891, 2650 * 0.3048, 0.308 * 0.0254, 1.40 * 0.0254, 0.12 * 0.0254,
    1.5 * 0.0254)
  si$target_distance <- 100 * 0.9144
  metric <- solve_trajectory(si, max_range = 800 * 0.9144, auto_zero = TRUE)
  expect_equal(drift(metric) / 0.0254, drift(tip), tolerance = 1e-9)
  # solve_request_v1() carries it as projectile.plastic_tip_length_m.
  req <- solve_request_v1(length_m = 1.40 * 0.0254, plastic_tip_length_m = 0.12 * 0.0254)
  expect_equal(req$projectile$plastic_tip_length_m, 0.12 * 0.0254)
  expect_equal(solve_v1(req)$status, "ok")
  expect_error(solve_v1(solve_request_v1(plastic_tip_length_m = 0.003)),
               "a plastic tip length needs projectile.length_m", fixed = TRUE)
})

test_that("a misspelt tip name warns, naming plastic_tip_length", {
  load <- tipped_si()
  load$tip_length <- 0.003
  expect_warning(effective_sg(load), "Did you mean `plastic_tip_length`?", fixed = TRUE)
})

test_that("stability_report() refuses a length that is not a finite length above 0", {
  # 0.53.0 printed "Stability Factor (Sg): 0.00" for a length of 0 and -4.54 for -1 in.
  expect_error(stability_report(178, 0.308, 0, 10, 2650, units = "imperial"),
               "stability_report(): length = 0 in: the bullet length must be greater than 0",
               fixed = TRUE)
  expect_error(stability_report(178, 7.82, -1, 254, 808),
               "stability_report(): length = -1 mm: the bullet length must not be negative",
               fixed = TRUE)
  expect_error(stability_report(178, 0.308, Inf, 10, 2650, units = "imperial"),
               "the bullet length must be a finite number", fixed = TRUE)
})

test_that("a saved profile carries a plastic tip, checked against its length", {
  prof <- list(name = "308 178 tipped", units = "imperial", velocity = 2650, bc = 0.24,
               drag_model = "G7", mass = 178, diameter = 0.308, bullet_length = 1.40,
               twist_rate = 10, sight_height = 1.5, zero_distance = 100)
  expect_true(validate_profile(c(prof, plastic_tip_length = 0.12))$valid)
  expect_identical(
    validate_profile(c(prof, plastic_tip_length = 1.5))$warnings,
    paste0("profile field plastic_tip_length = 1.5 in with bullet_length = 1.4 in: the ",
           "plastic tip must be shorter than the bullet (its length includes the tip)")
  )
  no_length <- prof[setdiff(names(prof), "bullet_length")]
  expect_match(validate_profile(c(no_length, plastic_tip_length = 0.12))$warnings,
               "a plastic tip length needs the bullet's whole length", fixed = TRUE)
  expect_identical(validate_profile(c(no_length, bullet_length = -1))$warnings,
                   "profile field bullet_length = -1 in: the bullet length must not be negative")
  # The .a7p format has no tip field: an export says the tip is not carried.
  tip <- Filter(function(e) e$field == "plastic_tip_length",
                export_a7p(c(prof, plastic_tip_length = 0.12))$not_carried)
  expect_length(tip, 1L)
  expect_true(tip[[1]]$populated)
  expect_match(tip[[1]]$reason, "the format has no plastic-tip field", fixed = TRUE)
})
