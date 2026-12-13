# Behaviour the package gets from ballistics-engine 0.53.0, each pinned to what the 0.53.0
# CLI prints for the same inputs (run with an empty HOME, so no saved settings apply).

test_that("stability_report() flies standard air at the altitude when the air is left out", {
  imp <- function(...) {
    stability_report(mass = 175, diameter = 0.308, length = 1.24, twist_rate = 10,
                     velocity = 2650, units = "imperial", ...)
  }
  hdr <- "sg,status,twist_rate,min_twist_sg1.5,min_twist_sg1.0,length,velocity\n"
  # ballistics stability --mass 175 --diameter 0.308 --length 1.24 --twist-rate 10
  # --velocity 2650 --altitude 5000 -o csv. The binding flew sea-level air here: 2.42.
  expect_identical(imp(altitude = 5000, format = "csv"),
                   paste0(hdr, "2.80,Fully Stable,10.0,13.7,16.7,1.240,2650\n"))
  # ... -o json
  expect_identical(imp(altitude = 5000, format = "json"), paste0(
    "{\n",
    "  \"bullet_diameter\": 0.308,\n",
    "  \"bullet_length\": 1.24,\n",
    "  \"bullet_mass\": 175.0,\n",
    "  \"min_twist_sg_1_0\": 16.74,\n",
    "  \"min_twist_sg_1_5\": 13.67,\n",
    "  \"muzzle_velocity\": 2650.0,\n",
    "  \"stability_factor\": 2.8,\n",
    "  \"status\": \"Fully Stable\",\n",
    "  \"twist_rate\": 10.0,\n",
    "  \"twist_rate_unit\": \"in/turn\",\n",
    "  \"units\": \"imperial\"\n",
    "}\n"))
  expect_match(imp(altitude = 5000), "Stability Factor (Sg):           2.80", fixed = TRUE)
  # A reading is flown as given; the other value is still the standard one at the altitude
  # (--temperature 41 --altitude 5000, and --temperature 59 --pressure 29.92 --altitude 5000).
  expect_identical(imp(temperature = 41, altitude = 5000, format = "csv"),
                   imp(altitude = 5000, format = "csv"))
  expect_identical(imp(temperature = 59, pressure = 29.92, altitude = 5000, format = "csv"),
                   paste0(hdr, "2.42,Fully Stable,10.0,12.7,15.5,1.240,2650\n"))
  expect_identical(imp(format = "csv"), imp(temperature = 59, pressure = 29.92, format = "csv"))
  # ballistics -u metric stability --mass 11.34 --diameter 7.82 --length 31.5
  # --twist-rate 254 --velocity 808 --altitude 1524 -o csv
  expect_identical(stability_report(11.34, 7.82, 31.5, 254, 808, altitude = 1524,
                                    format = "csv"),
                   paste0(hdr, "2.80,Fully Stable,254.0,347.1,425.1,31.500,808\n"))
})

test_that("compare_loads() flies use_bc_segments, bc_reference_standard and dsf_points", {
  base <- list(bc = 0.262, drag_model = "G7", mass = 175, velocity = 2650, diameter = 0.308)
  dsf <- data.frame(mach = c(0.9, 1.0), dsf = c(1.04, 1.02))
  loads <- list(c(list(name = "plain"), base),
                c(list(name = "seg"), base, list(use_bc_segments = TRUE)),
                c(list(name = "asm"), base, list(bc_reference_standard = "asm")),
                c(list(name = "dsf"), base, list(dsf_points = dsf_table(dsf))))
  run <- function(loads, ...) {
    compare_loads(loads, zero_distance = 100, wind_speed = 10, wind_direction = 90,
                  temperature = 59, pressure = 29.92, humidity = 50, altitude = 0,
                  units = "imperial", format = "csv", ...)
  }
  # ballistics compare --load plain:g7:0.262:175:2650:0.308 --profile seg --profile asm
  # --profile dsf --zero-distance 100 --start 100 --end 1200 --step 550 --temperature 59
  # --pressure 29.92 --humidity 50 --altitude 0 --wind-speed 10 --wind-direction 90 -o csv,
  # the three profiles being `base` with use_bc_segments true, bc_reference
  # army-standard-metro, and the dsf_points above.
  r <- run(loads, start = 100, end = 1200, step = 550)
  tab <- utils::read.csv(text = r$text)
  col <- function(what) {
    unlist(tab[tab$range_yd == 1200, paste0(c("plain_", "seg_", "asm_", "dsf_"), what)],
           use.names = FALSE)
  }
  expect_identical(col("drop_in"), c(657.66, 669.98, 669.29, 679.99))
  expect_identical(col("drift_in"), c(-152.47, -157.05, -156.37, -152.47))
  expect_identical(col("velocity_fps"), c(1040L, 1027L, 1031L, 1040L))
  expect_identical(unlist(tab[tab$range_yd == 650, c("plain_drop_in", "seg_drop_in",
                                                     "asm_drop_in", "dsf_drop_in")],
                          use.names = FALSE),
                   c(116.87, 117.49, 117.84, 116.87))
  expect_identical(r$notes, "load 'dsf': its DSF table (2 points, Mach 0.90-1.00) scales the drop")
  # The zero row reads 0.00 (engine 0.53.0's csv printed -0.00 there).
  expect_false(grepl("-0.00", r$text, fixed = TRUE))
  # The DSF table as a data.frame flies the same.
  loads[[4]][["dsf_points"]] <- dsf
  expect_identical(run(loads, start = 100, end = 1200, step = 550)$text, r$text)
  expect_error(run(list(c(base, list(dsf_points = data.frame(mach = 1, dsf = -1))))),
               "dsf_points is not a DSF table")

  # The estimator knows G1 and G7: a G8 load is estimated as G1, and the CLI says so
  # (`compare --profile g8seg --load plain8:g8:0.262:175:2650:0.308 ... --start 100
  # --end 1000 --step 300`; g8seg is `seg` with drag_model G8).
  g8 <- modifyList(base, list(drag_model = "G8"))
  r8 <- run(list(c(list(name = "plain8"), g8),
                 c(list(name = "g8seg"), g8, list(use_bc_segments = TRUE))),
            start = 100, end = 1000, step = 300)
  t8 <- utils::read.csv(text = r8$text)
  expect_identical(unlist(t8[t8$range_yd == 1000, c("plain8_drop_in", "g8seg_drop_in")],
                          use.names = FALSE),
                   c(416.03, 457.58))
  expect_identical(r8$notes, paste("load 'g8seg': the use_bc_segments estimator supports",
                                   "G1/G7 only; treating drag model 'G8' as G1"))
})

test_that("run_monte_carlo()'s dispersion is the CLI's, for the same seed", {
  # ballistics -u metric monte-carlo -v 800 -b 0.25 --drag-model g7 -m 11 -d 7.82 -n 200
  # --velocity-std 3 --angle-std 0.05 --bc-std 0.005 --wind-std 1 --target-distance 300
  # --seed 42 -o json. The CLI spreads the azimuth by half of --angle-std (degrees).
  a <- 0.05 * (pi / 180)
  r <- run_monte_carlo(
    ballistic_inputs(muzzle_velocity = 800, bc_value = 0.25, bc_type = "G7",
                     bullet_mass = 0.011, bullet_diameter = 0.00782),
    params = list(num_simulations = 200, velocity_std_dev = 3, angle_std_dev = a,
                  bc_std_dev = 0.005, wind_speed_std_dev = 1, target_distance = 300,
                  azimuth_std_dev = a * 0.5),
    seed = 42)
  d <- r$dispersion
  expect_s3_class(d, "ballistics_dispersion")
  expect_identical(d$n, 200L)
  cli <- c(center_x = -0.0003445832913935028, center_y = 0.0104511270488327,
           mean_radius = 0.2539614094143693, r50 = 0.22571194374333914,
           r90 = 0.48168651450980526, r95 = 0.5281244775367026, r99 = 0.596867066075861,
           rayleigh_sigma = 0.20670508546463606, rayleigh_mean_radius = 0.2590664058678371,
           rayleigh_r50 = 0.24337663933098025, rayleigh_r90 = 0.44358209086834494,
           rayleigh_r95 = 0.5059617178316702, rayleigh_r99 = 0.6273198089318281)
  for (k in names(cli)) expect_equal(d[[k]], cli[[k]], tolerance = 1e-9, info = k)
  expect_identical(d$measured_supported, c(r50 = TRUE, r90 = TRUE, r95 = TRUE, r99 = FALSE))
  # The CLI's "cep", the median miss about the aim point rather than the group's centre.
  expect_equal(r$target_plane_cep, 0.23167984336403774, tolerance = 1e-9)
  printed <- paste(utils::capture.output(print(r)), collapse = "\n")
  expect_match(printed, "Miss radii about the group's centre: R50 0.2257 m, R95 0.5281 m",
               fixed = TRUE)
  # The CLI's summary prints "Std Dev Velocity: 19.89 m/s", the population SD; its JSON
  # std_impact_velocity is 19.890875141545074. stats::sd() (n - 1) would print 19.94.
  expect_match(printed, "Impact velocity: mean 578.2 m/s, SD 19.89 m/s", fixed = TRUE)
  expect_equal(ballistics:::.population_sd(r$impact_velocities), 19.890875141545074,
               tolerance = 1e-12)

  # Fewer than two arrivals: no dispersion, as the CLI's JSON null.
  expect_warning(
    none <- run_monte_carlo(ballistic_inputs(muzzle_velocity = 800, bc_value = 0.25,
                                             bc_type = "G7"),
                            params = list(num_simulations = 5, target_distance = 5000),
                            seed = 1),
    "100.0 % of the trials fell short of the target distance, 5000 m", fixed = TRUE
  )
  expect_s3_class(none, "ballistics_mc")
  expect_null(none$dispersion)
})

test_that("the package's inHg is the engine's, and an omitted truing pressure is 1013.25 hPa", {
  expect_identical(ballistics:::.HPA_PER_INHG, unit_convert(1, "pressure", "to_metric", "imperial"))
  expect_identical(unit_convert(unit_convert(29.5, "pressure", "to_metric", "imperial"),
                                "pressure", "from_metric", "imperial"), 29.5)
  # ballistics true-velocity --offline --measured-drop 3.65 --range 600 --bc 0.475 -m 168
  # -d 0.308 -o json: effective_velocity 2901.9012451171875 (29.92 inHg gave 2901.855).
  tv <- function(...) true_velocity(3.65, 600, 0.475, drag_model = "G1", ...)
  expect_identical(tv(units = "metric"), tv(units = "metric", pressure = 1013.25))
  expect_equal(tv(units = "imperial")$effective_velocity_fps, 2901.9012451171875,
               tolerance = 1e-12)
})

test_that("the sampled zero_crossing flag marks the sample nearest each crossing", {
  load <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                           muzzle_velocity = 2700, bullet_diameter = 0.308, sight_height = 1.5,
                           target_distance = 200, enable_trajectory_sampling = TRUE,
                           sample_interval = 100)
  sp <- solve_trajectory(load, units = "imperial", auto_zero = TRUE, max_range = 400)$sampled_points
  # ballistics trajectory -v 2700 -b 0.475 --drag-model g1 -m 168 -d 0.308 --sight-height 1.5
  # --auto-zero 200 --max-range 400 --sample-trajectory --sample-interval 91.44 -o csv flags
  # 0 and 200 yd (and 300 yd is 8.44 in low); 0.52.0 flagged 100 and 300 yd.
  expect_identical(sp$distance_yd[grepl("zero_crossing", sp$flags)], c(0, 200))
  expect_identical(sprintf("%.2f", sp$drop_in[sp$distance_yd == 300]), "8.44")
})

test_that("use_bc_segments without a ladder flies the estimated ladder on every path", {
  si <- function(seg) {
    ballistic_inputs(bc_value = 0.326, bc_type = "G7", bullet_mass = 140 * 0.00006479891,
                     muzzle_velocity = 2710 * 0.3048, bullet_diameter = 0.264 * 0.0254,
                     use_bc_segments = seg)
  }
  at500 <- function(seg) {
    s <- ballistics_solver(si(seg)); s$set_max_range(500 * 0.9144)
    s$solve()$impact_velocity / 0.3048
  }
  fi500 <- function(seg) {
    v0 <- 2710 * 0.3048
    fl <- fast_integrate(si(seg), initial_state = c(0, 0, 0, v0, 0, 0), t_span = c(0, 2),
                         horiz_m = 500 * 0.9144)
    last <- utils::tail(fl$trajectory, 1)
    sqrt(last$vx^2 + last$vy^2 + last$vz^2) / 0.3048
  }
  # 0.52.0 flew the plain BC there: 2051.11 ft/s at 500 yd on both paths. The CLI's
  # `trajectory --use-bc-segments` (RK45) gives 2044.81.
  expect_identical(sprintf("%.2f", c(at500(FALSE), fi500(FALSE))), c("2051.11", "2051.11"))
  expect_identical(sprintf("%.2f", c(at500(TRUE), fi500(TRUE))), c("2044.72", "2044.72"))
})
