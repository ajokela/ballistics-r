# calculate_lead() and lead_table(): the CLI `lead`'s output options (SMOA, IPHY, clicks, the
# windage CF, the target length and its table of ranges), each pinned to what the 0.53.0 CLI
# prints for the same inputs (run with an empty HOME, so no saved settings apply).

imp_load <- function() {
  ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175, muzzle_velocity = 2650,
                   bullet_diameter = 0.308)
}
met_load <- function() {
  ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 11.34, muzzle_velocity = 808,
                   bullet_diameter = 7.82)
}

digits17 <- function(x) sprintf("%.17g", x)

# A lead_table() as the CLI's `lead -o csv` prints it: the dial column to 3 decimals, the
# leads and bodies to 2, the intercept to 1, a failed row with its error and no numbers.
lead_csv <- function(t) {
  has_b <- "bodies" %in% names(t)
  rows <- vapply(seq_len(nrow(t)), function(i) {
    if (!is.na(t$error[i])) {
      return(paste0(sprintf("%.0f", t[[1]][i]), strrep(",", if (has_b) 7L else 6L), t$error[i]))
    }
    cells <- c(sprintf("%.0f", t[[1]][i]), sprintf("%.3f", t$tof_s[i]),
               sprintf("%.2f", t[[3]][i]), sprintf("%.3f", t[[4]][i]),
               sprintf("%.1f", t[[5]][i]), as.character(t$iterations[i]))
    if (has_b) cells <- c(cells, sprintf("%.2f", t$bodies[i]))
    paste0(paste(cells, collapse = ","), ",")
  }, character(1))
  c(paste(names(t), collapse = ","), rows)
}

test_that("calculate_lead() keeps its 0.52.0 fields and numbers, and adds SMOA and IPHY", {
  r <- calculate_lead(imp_load(), speed = 5, range = 500, units = "imperial")
  expect_identical(names(r)[1:8], c("time_of_flight_s", "lead_m", "lead_mil", "lead_moa",
                                    "corrected_range_m", "iterations", "lead_in",
                                    "corrected_range_yd"))
  expect_identical(names(r)[9:10], c("lead_smoa", "lead_iphy"))
  # ballistics lead -v 2650 -b 0.262 --drag-model g7 -m 175 -d 0.308 --target-speed 5
  # --start 500 --end 500 -o json: tof_s, lead_mil, lead_moa and lead (yd), to every digit.
  # Compared as 17 significant digits, which name one double: R's parser can read a 17-digit
  # literal one unit in the last place off. (The JSON prints tof_s as 0.6767692686782263.)
  expect_identical(digits17(c(r$time_of_flight_s, r$lead_mil, r$lead_moa, r$lead_m / 0.9144)),
                   c("0.67676926867822629", "3.3086497579824394", "11.375137867943627",
                     "1.6543248789912197"))
  expect_identical(r$iterations, 0L)
  # ... -o csv prints 0.677 s and 3.309 mil; --adjustment-unit smoa and iphy both 11.911
  expect_identical(sprintf("%.3f", c(r$time_of_flight_s, r$lead_mil, r$lead_smoa, r$lead_iphy)),
                   c("0.677", "3.309", "11.911", "11.911"))
  expect_identical(r$lead_smoa, r$lead_iphy)
  expect_null(r$lead_clicks)
  expect_null(r$bodies)
})

test_that("calculate_lead() divides every dial unit by windage_cf, and gives clicks and bodies", {
  r <- calculate_lead(imp_load(), speed = 5, range = 500, units = "imperial", windage_cf = 0.97,
                      windage_click_value = "0.25moa", target_length = 30)
  # ballistics lead ... --start 500 --end 500 --windage-cf 0.97 --target-length 30, -o json
  # and with --adjustment-unit smoa / clicks --windage-click-value 0.25moa
  expect_identical(sprintf("%.3f", c(r$lead_mil, r$lead_smoa)), c("3.411", "12.280"))
  expect_identical(r$lead_clicks, 47L)
  expect_identical(sprintf("%.2f", r$bodies), "1.99")
  # The linear lead is never divided by the CF.
  plain <- calculate_lead(imp_load(), speed = 5, range = 500, units = "imperial")
  expect_identical(r$lead_m, plain$lead_m)
  expect_identical(r$lead_mil, plain$lead_mil / 0.97)
  expect_identical(r$bodies, plain$lead_m / (30 * 0.0254))
})

test_that("lead_table() prints the CLI lead table in every unit (imperial)", {
  # the default table, in MIL: ballistics lead -v 2650 -b 0.262 --drag-model g7 -m 175 -d 0.308 --target-speed 5 -o csv
  expect_identical(lead_csv(lead_table(imp_load(), 5, units = "imperial")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_mil,intercept_yd,iterations,error",
                       "100,0.117,0.29,2.862,100.0,0,",
                       "200,0.242,0.59,2.962,200.0,0,",
                       "300,0.377,0.92,3.070,300.0,0,",
                       "400,0.521,1.27,3.185,400.0,0,",
                       "500,0.677,1.65,3.309,500.0,0,",
                       "600,0.845,2.07,3.442,600.0,0,"))
  # MOA: ... --adjustment-unit moa
  expect_identical(lead_csv(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "moa")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_moa,intercept_yd,iterations,error",
                       "100,0.117,0.29,9.839,100.0,0,",
                       "200,0.242,0.59,10.184,200.0,0,",
                       "300,0.377,0.92,10.554,300.0,0,",
                       "400,0.521,1.27,10.950,400.0,0,",
                       "500,0.677,1.65,11.375,500.0,0,",
                       "600,0.845,2.07,11.834,600.0,0,"))
  # SMOA: ... --adjustment-unit smoa
  expect_identical(lead_csv(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "smoa")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_smoa,intercept_yd,iterations,error",
                       "100,0.117,0.29,10.302,100.0,0,",
                       "200,0.242,0.59,10.664,200.0,0,",
                       "300,0.377,0.92,11.051,300.0,0,",
                       "400,0.521,1.27,11.466,400.0,0,",
                       "500,0.677,1.65,11.911,500.0,0,",
                       "600,0.845,2.07,12.392,600.0,0,"))
  # IPHY: ... --adjustment-unit iphy
  expect_identical(lead_csv(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "iphy")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_iphy,intercept_yd,iterations,error",
                       "100,0.117,0.29,10.302,100.0,0,",
                       "200,0.242,0.59,10.664,200.0,0,",
                       "300,0.377,0.92,11.051,300.0,0,",
                       "400,0.521,1.27,11.466,400.0,0,",
                       "500,0.677,1.65,11.911,500.0,0,",
                       "600,0.845,2.07,12.392,600.0,0,"))
  # clicks: ... --adjustment-unit clicks --windage-click-value 0.25moa
  expect_identical(lead_csv(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "clicks",
                     windage_click_value = "0.25moa")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_clicks,intercept_yd,iterations,error",
                       "100,0.117,0.29,39.000,100.0,0,",
                       "200,0.242,0.59,41.000,200.0,0,",
                       "300,0.377,0.92,42.000,300.0,0,",
                       "400,0.521,1.27,44.000,400.0,0,",
                       "500,0.677,1.65,46.000,500.0,0,",
                       "600,0.845,2.07,47.000,600.0,0,"))
  # MIL with windage_cf and target_length: ... --start 200 --end 500 --windage-cf 0.97 --target-length 30
  expect_identical(lead_csv(lead_table(imp_load(), 5, start = 200, end = 500, units = "imperial",
                     windage_cf = 0.97, target_length = 30)),
                   c(
                       "range_yd,tof_s,lead_yd,lead_mil,intercept_yd,iterations,bodies,error",
                       "200,0.242,0.59,3.054,200.0,0,0.71,",
                       "300,0.377,0.92,3.165,300.0,0,1.11,",
                       "400,0.521,1.27,3.283,400.0,0,1.53,",
                       "500,0.677,1.65,3.411,500.0,0,1.99,"))
  # SMOA with windage_cf and target_length: ... --start 200 --end 500 --windage-cf 0.97 --target-length 30 --adjustment-unit smoa
  expect_identical(lead_csv(lead_table(imp_load(), 5, start = 200, end = 500, units = "imperial",
                     windage_cf = 0.97, target_length = 30, adjustment_unit = "smoa")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_smoa,intercept_yd,iterations,bodies,error",
                       "200,0.242,0.59,10.994,200.0,0,0.71,",
                       "300,0.377,0.92,11.393,300.0,0,1.11,",
                       "400,0.521,1.27,11.820,400.0,0,1.53,",
                       "500,0.677,1.65,12.280,500.0,0,1.99,"))
  # clicks with windage_cf and target_length: ... --start 200 --end 500 --windage-cf 0.97 --target-length 30 --adjustment-unit clicks --windage-click-value 0.25moa
  expect_identical(lead_csv(lead_table(imp_load(), 5, start = 200, end = 500, units = "imperial",
                     windage_cf = 0.97, target_length = 30, adjustment_unit = "clicks",
                     windage_click_value = "0.25moa")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_clicks,intercept_yd,iterations,bodies,error",
                       "200,0.242,0.59,42.000,200.0,0,0.71,",
                       "300,0.377,0.92,44.000,300.0,0,1.11,",
                       "400,0.521,1.27,45.000,400.0,0,1.53,",
                       "500,0.677,1.65,47.000,500.0,0,1.99,"))
  # a target walking away at 45 degrees: ... --target-angle 45 --start 150 --end 475 --step 75
  expect_identical(lead_csv(lead_table(imp_load(), 5, angle_deg = 45, start = 150, end = 475, step = 75,
                     units = "imperial")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_mil,intercept_yd,iterations,error",
                       "150,0.179,0.31,2.059,150.3,2,",
                       "225,0.276,0.48,2.114,225.5,2,",
                       "300,0.378,0.65,2.171,300.7,2,",
                       "375,0.485,0.84,2.232,375.8,2,",
                       "450,0.599,1.04,2.296,451.0,2,"))
  # rows past the solved span: ... --start 2000 --end 3000 --step 500
  expect_identical(lead_csv(lead_table(imp_load(), 5, start = 2000, end = 3000, step = 500, units = "imperial")),
                   c(
                       "range_yd,tof_s,lead_yd,lead_mil,intercept_yd,iterations,error",
                       "2000,4.864,11.89,5.945,2000.0,0,",
                       "2500,,,,,,intercept range 2286.0 m lies beyond the solved trajectory span (1931.7 m)",
                       "3000,,,,,,intercept range 2743.2 m lies beyond the solved trajectory span (1931.7 m)"))
})

test_that("lead_table() prints the CLI lead table in every unit (metric)", {
  m <- function(...) {
    lead_table(met_load(), 2, angle_deg = 135, start = 100, end = 700, step = 150,
               units = "metric", target_length = 500, windage_cf = 1.03, ...)
  }
  # ballistics -u metric lead -v 808 -b 0.262 --drag-model g7 -m 11.34 -d 7.82 --target-speed 2
  # --start 100 --end 700 --step 150 --target-angle 135 --target-length 500 --windage-cf 1.03
  # MIL: ... -o csv
  expect_identical(lead_csv(m()),
                   c(
                       "range_m,tof_s,lead_m,lead_mil,intercept_m,iterations,bodies,error",
                       "100,0.128,0.18,1.763,99.8,2,0.36,",
                       "250,0.339,0.48,1.867,249.5,2,0.96,",
                       "400,0.576,0.82,1.983,399.2,2,1.63,",
                       "550,0.845,1.19,2.114,548.8,2,2.39,",
                       "700,1.151,1.63,2.263,698.4,2,3.26,"))
  # MOA: ... --adjustment-unit moa -o csv
  expect_identical(lead_csv(m(adjustment_unit = "moa")),
                   c(
                       "range_m,tof_s,lead_m,lead_moa,intercept_m,iterations,bodies,error",
                       "100,0.128,0.18,6.060,99.8,2,0.36,",
                       "250,0.339,0.48,6.418,249.5,2,0.96,",
                       "400,0.576,0.82,6.817,399.2,2,1.63,",
                       "550,0.845,1.19,7.267,548.8,2,2.39,",
                       "700,1.151,1.63,7.781,698.4,2,3.26,"))
  # IPHY: ... --adjustment-unit iphy -o csv
  expect_identical(lead_csv(m(adjustment_unit = "iphy")),
                   c(
                       "range_m,tof_s,lead_m,lead_iphy,intercept_m,iterations,bodies,error",
                       "100,0.128,0.18,6.346,99.8,2,0.36,",
                       "250,0.339,0.48,6.720,249.5,2,0.96,",
                       "400,0.576,0.82,7.138,399.2,2,1.63,",
                       "550,0.845,1.19,7.610,548.8,2,2.39,",
                       "700,1.151,1.63,8.148,698.4,2,3.26,"))
  # clicks: ... --adjustment-unit clicks --windage-click-value 0.1mil -o csv
  expect_identical(lead_csv(m(adjustment_unit = "clicks", windage_click_value = "0.1mil")),
                   c(
                       "range_m,tof_s,lead_m,lead_clicks,intercept_m,iterations,bodies,error",
                       "100,0.128,0.18,18.000,99.8,2,0.36,",
                       "250,0.339,0.48,19.000,249.5,2,0.96,",
                       "400,0.576,0.82,20.000,399.2,2,1.63,",
                       "550,0.845,1.19,21.000,548.8,2,2.39,",
                       "700,1.151,1.63,23.000,698.4,2,3.26,"))
  # -o json, to every digit: the dial lead (divided by the CF), bodies and the intercept
  # (printed 1.7627229100351673, 3.256192980563933 and 399.1847453863309)
  t <- m()
  expect_identical(digits17(c(t$lead_mil[1], t$bodies[5], t$intercept_m[3])),
                   c("1.7627229100351673", "3.2561929805639331", "399.18474538633092"))
})

test_that("lead_table() and calculate_lead() refuse what the CLI lead refuses", {
  expect_error(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "clicks"),
               "adjustment_unit = \"clicks\" requires a turret click graduation", fixed = TRUE)
  # A malformed graduation, whatever the unit, in the CLI's words
  expect_error(lead_table(imp_load(), 5, units = "imperial", windage_click_value = "0.25"),
               "click value '0.25' needs a unit suffix: mil, moa, smoa, or iphy", fixed = TRUE)
  expect_error(calculate_lead(imp_load(), 5, units = "imperial", windage_click_value = "0.25"),
               "click value '0.25' needs a unit suffix", fixed = TRUE)
  for (cf in c(0.5, 1.5, NaN)) {
    expect_error(calculate_lead(imp_load(), 5, units = "imperial", windage_cf = cf),
                 "windage_cf must be a tracking correction factor strictly between 0.5 and 1.5",
                 fixed = TRUE)
    expect_error(lead_table(imp_load(), 5, units = "imperial", windage_cf = cf),
                 "windage_cf must be a tracking correction factor", fixed = TRUE)
  }
  expect_error(calculate_lead(imp_load(), 5, units = "imperial", target_length = 0),
               "target_length must be a number from 0.001 to 10000 (inches); got 0", fixed = TRUE)
  expect_error(lead_table(met_load(), 2, target_length = 20000),
               "target_length must be a number from 0.001 to 10000 (mm)", fixed = TRUE)
  expect_error(lead_table(imp_load(), 5, units = "imperial", step = 0),
               "step must be a number from 0.001 to 100000", fixed = TRUE)
  expect_error(lead_table(imp_load(), 5, units = "imperial", adjustment_unit = "furlongs"),
               "should be one of")
})

test_that("each lead_table() row is calculate_lead() at that range", {
  t <- lead_table(imp_load(), 5, angle_deg = 45, start = 150, end = 475, step = 75,
                  units = "imperial", adjustment_unit = "smoa", target_length = 30,
                  windage_cf = 1.02)
  for (i in seq_len(nrow(t))) {
    r <- calculate_lead(imp_load(), 5, angle_deg = 45, range = t$range_yd[i], units = "imperial",
                        target_length = 30, windage_cf = 1.02)
    expect_identical(t$tof_s[i], r$time_of_flight_s)
    expect_identical(t$lead_smoa[i], r$lead_smoa)
    expect_identical(t$intercept_yd[i], r$corrected_range_yd)
    expect_identical(t$bodies[i], r$bodies)
    expect_identical(t$iterations[i], r$iterations)
  }
  expect_true(all(is.na(t$error)))
  # An empty range list is a table with no rows, as the CLI prints one.
  expect_identical(nrow(lead_table(imp_load(), 5, start = 700, end = 600, units = "imperial")), 0L)
})
