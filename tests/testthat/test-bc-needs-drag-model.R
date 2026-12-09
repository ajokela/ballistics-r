# A BC means nothing without the drag model it was published for, so every entry point that
# takes a BC refuses one given without its model, and a call that gives neither flies the
# documented default pair. The pinned numbers are this package's output before the change,
# for the same calls with the model named: naming it changes nothing. Engine 0.53.0 moved
# some in their last digits (its exact unit constants, the 1013.25 hPa default pressure, the
# RK45 end row, the true-velocity search); those are re-pinned to the 0.53.0 CLI's number
# for the same shot where the CLI has one, and say so.

bc_refusal <- function(bc_key, value, model_key) {
  paste0(bc_key, " ", value, " was given without ", model_key,
         "; a BC means nothing without the drag model it was published for, so pass ",
         model_key, " (g1, g2, g5, g6, g7, g8, gi, gs or ra4).")
}
expect_bc_refused <- function(object, bc_key, value, model_key) {
  expect_error(object, bc_refusal(bc_key, value, model_key), fixed = TRUE)
}

ladder <- data.frame(velocity_min = c(0, 2000), velocity_max = c(2000, 5000),
                     bc_value = c(0.45, 0.475))
state <- c(0, 1.5, 0, 823, 30, 0)

test_that("ballistic_inputs() and every inputs list need bc_type with a BC", {
  expect_bc_refused(ballistic_inputs(bc_value = 0.475), "bc_value", "0.475", "bc_type")
  expect_bc_refused(ballistic_inputs(bc_segments_data = ladder), "bc_segments_data",
                    "c(0.45, 0.475)", "bc_type")
  # A list built by hand is refused by every function that reads one.
  hand <- list(bc_value = 0.475, muzzle_velocity = 800)
  expect_bc_refused(solve_trajectory(hand), "bc_value", "0.475", "bc_type")
  expect_bc_refused(ballistics_solver(hand), "bc_value", "0.475", "bc_type")
  expect_bc_refused(calculate_zero_angle(hand, 100), "bc_value", "0.475", "bc_type")
  expect_bc_refused(run_monte_carlo(hand, seed = 1, params = list(num_simulations = 5)),
                    "bc_value", "0.475", "bc_type")
  expect_bc_refused(solve_trajectory(list(bc_segments_data = ladder)), "bc_segments_data",
                    "c(0.45, 0.475)", "bc_type")
  expect_bc_refused(solve_trajectory(list(bc_segments = data.frame(mach = c(1, 2),
                                                                   bc = c(0.45, 0.475)))),
                    "bc_segments", "c(0.45, 0.475)", "bc_type")

  # Named, the BC flies as before.
  tof <- function(inputs) {
    solve_trajectory(inputs, units = "imperial", max_range = 600)[["time_of_flight"]]
  }
  load <- function(...) {
    ballistic_inputs(muzzle_velocity = 2700, bullet_mass = 168, bullet_diameter = 0.308, ...)
  }
  # 0.53.0 CLI: trajectory -v 2700 -b 0.475 --drag-model g1 -m 168 -d 0.308 --max-range 600
  # --bore-height 0 --ignore-ground-impact -o json, time_of_flight (and -b 0.243 g7, -b 0.5).
  expect_equal(tof(load(bc_value = 0.475, bc_type = "G1")), 0.84705512366908797,
               tolerance = 1e-12)
  expect_equal(tof(load(bc_value = 0.243, bc_type = "g7")), 0.84337281614866721,
               tolerance = 1e-12)
  # Neither: the default pair, BC 0.5 G1, in the list and in a list without either field.
  expect_identical(ballistic_inputs()[c("bc_value", "bc_type")],
                   list(bc_value = 0.5, bc_type = "G1"))
  bare <- load()
  expect_equal(tof(bare), 0.83591396520871708, tolerance = 1e-12)
  expect_identical(tof(bare[setdiff(names(bare), c("bc_value", "bc_type"))]), tof(bare))
  # Changing the BC of a list keeps its model.
  g7 <- load(bc_value = 0.243, bc_type = "G7")
  g7[["bc_value"]] <- 0.25
  expect_identical(tof(g7), tof(load(bc_value = 0.25, bc_type = "G7")))
})

test_that("compute_derivatives() needs the inputs' bc_type with bc_used", {
  expect_bc_refused(compute_derivatives(c(0, 0, 0), c(800, 0, 0), list(muzzle_velocity = 800),
                                        bc_used = 0.4),
                    "bc_used", "0.4", "bc_type")
  g7 <- ballistic_inputs(bc_value = 0.243, bc_type = "G7")
  # 0.53.0's exact m/s to fps moved this from -404.70630034642141 (no CLI command for it).
  expect_equal(compute_derivatives(c(0, 0, 0), c(800, 0, 0), g7, bc_used = 0.3)[4],
               -404.70627444521926, tolerance = 1e-12)
  expect_identical(compute_derivatives(c(0, 0, 0), c(800, 0, 0), g7),
                   compute_derivatives(c(0, 0, 0), c(800, 0, 0), g7, bc_used = 0.243))
})

test_that("solve_request_v1() needs drag_model with ballistic_coefficient", {
  expect_bc_refused(solve_request_v1(ballistic_coefficient = 0.475), "ballistic_coefficient",
                    "0.475", "drag_model")
  drop_500 <- function(req) {
    s <- solve_v1(req)[["samples"]]
    s[["drop_m"]][s[["distance_m"]] == 500]
  }
  # 0.53.0 CLI: solve-json on the same request, drop_m at 500 m.
  expect_equal(drop_500(solve_request_v1(ballistic_coefficient = 0.475, drag_model = "g1")),
               1.9312595838143278, tolerance = 1e-12)
  # Neither: G7 0.243.
  req <- solve_request_v1()
  expect_identical(req[["projectile"]][c("drag_model", "ballistic_coefficient")],
                   list(drag_model = "G7", ballistic_coefficient = 0.243))
  expect_equal(drop_500(req), 1.9171807944028356, tolerance = 1e-12)
  # Setting the BC on a request keeps its model, and setting the model keeps the BC.
  bc_set <- perturbation_with_axis(req, "ballistic_coefficient", 0.3)[["projectile"]]
  expect_identical(bc_set[c("drag_model", "ballistic_coefficient")],
                   list(drag_model = "G7", ballistic_coefficient = 0.3))
  model_set <- perturbation_with_axis(req, "drag_model", "G1")[["projectile"]]
  expect_identical(model_set[c("drag_model", "ballistic_coefficient")],
                   list(drag_model = "G1", ballistic_coefficient = 0.243))
})

test_that("integrate_trajectory() needs params$drag_model with a BC", {
  expect_bc_refused(integrate_trajectory(state, c(0, 1.5), list(mass_kg = 0.010886, bc = 0.475)),
                    "bc", "0.475", "drag_model")
  expect_bc_refused(integrate_trajectory(state, c(0, 1.5), list(bc_segments_data = ladder)),
                    "bc_segments_data", "c(0.45, 0.475)", "drag_model")
  it <- integrate_trajectory(state, c(0, 1.5),
                             list(mass_kg = 0.010886, bc = 0.475, drag_model = "G1"))
  # 0.53.0's RK45 ends with the state at t = 1.5 s (the last 20 m save was at 835.468 m).
  expect_equal(it[["x"]][nrow(it)], 839.1793764644799, tolerance = 1e-12)
  # Neither: 0.5 G1.
  expect_identical(integrate_trajectory(state, c(0, 1.5), list(mass_kg = 0.010886)),
                   integrate_trajectory(state, c(0, 1.5),
                                        list(mass_kg = 0.010886, bc = 0.5, drag_model = "G1")))
})

test_that("the truing functions need drag_model with a BC; G1 goes with their default BCs", {
  expect_bc_refused(true_velocity(3.65, 600, 0.475, units = "imperial"), "bc", "0.475",
                    "drag_model")
  # 0.53.0 CLI: true-velocity --offline --measured-drop 3.65 --range 600 --bc 0.475 -m 168
  # -d 0.308 -o json.
  expect_equal(true_velocity(3.65, 600, 0.475, drag_model = "G1",
                             units = "imperial")[["effective_velocity_fps"]],
               2901.9012451171875, tolerance = 1e-9)

  cc <- function(...) {
    correct_chrono_velocity(2650, screen_distance_m = 3.048, units = "imperial",
                            ...)[["muzzle_velocity_fps"]]
  }
  expect_bc_refused(cc(bc = 0.475), "bc", "0.475", "drag_model")
  expect_bc_refused(cc(bc_segments = ladder), "bc_segments", "c(0.45, 0.475)", "drag_model")
  # 0.53.0 CLI: the same with --chrono-velocity 2650 --chrono-distance 10, effective_velocity
  # less velocity_adjustment (and --bc 0.5 for the default).
  expect_equal(cc(bc = 0.475, drag_model = "G1"), 2656.3945991892583, tolerance = 1e-12)
  expect_equal(cc(), 2656.0746807846463, tolerance = 1e-12)
  expect_identical(cc(), cc(bc = 0.5, drag_model = "G1"))

  obs <- data.frame(range_yd = c(300, 600, 900), drop = c(1.15, 3.65, 6.7))
  expect_bc_refused(multi_observation_truing(obs, bc_input = 0.475), "bc_input", "0.475",
                    "drag_model")
  expect_bc_refused(multi_observation_truing(obs, bc_segments = ladder), "bc_segments",
                    "c(0.45, 0.475)", "drag_model")
  fit <- multi_observation_truing(obs, bc_input = 0.475, drag_model = "G1")
  # 0.53.0 CLI: true-velocity --offline --measured-drop 1.15 --range 300 --observed 600:3.65
  # --observed 900:6.7 --bc 0.475 --drag-model g1 -m 168 -d 0.308 -o json (--bc 0.25 g7 below).
  expect_equal(fit[["fitted_mv_fps"]], 2654.9599025908028, tolerance = 1e-12)
  expect_equal(fit[["fitted_bc"]], 0.91745933248206157, tolerance = 1e-12)
  # Neither given: the default pair 0.25 G7, a G7 BC for the default 168 gr .308, as 0.51.0.1.
  default <- multi_observation_truing(obs)
  expect_equal(default[["fitted_mv_fps"]], 2655.1555698325883, tolerance = 1e-12)
  expect_identical(default, multi_observation_truing(obs, bc_input = 0.25, drag_model = "G7"))
})

test_that("BC conversion and estimation need the BC's drag model", {
  bands <- data.frame(velocity_min = c(2000, 2500), velocity_max = c(2500, 3000),
                      bc_value = c(0.45, 0.475))
  expect_bc_refused(convert_bc_at_mach(0.5), "source_bc", "0.5", "source_model")
  expect_bc_refused(convert_bc_at_velocity(0.5, target_model = "G7"), "source_bc", "0.5",
                    "source_model")
  expect_bc_refused(convert_bc_segments(bands), "segments", "c(0.45, 0.475)", "source_model")
  expect_bc_refused(recommend_bc_family(bands), "segments", "c(0.45, 0.475)", "source_model")
  expect_bc_refused(analyze_bc_segments(bands), "segments", "c(0.45, 0.475)", "source_model")
  expect_equal(convert_bc_at_mach(0.5, "G1", "G7", 2)[["target_bc"]], 0.25109538254128749,
               tolerance = 1e-12)
  expect_equal(convert_bc_at_velocity(0.5, "G1", "G7", velocity_fps = 2650)[["target_bc"]],
               0.25125019890318939, tolerance = 1e-12)
  conv <- convert_bc_segments(bands, "G1", "G7")[["segments"]]
  expect_equal(vapply(conv, function(s) s[["target_bc"]], numeric(1)),
               c(0.22609889014974074, 0.23741365848428733), tolerance = 1e-12)
  # The default candidates are the CLI's G1 and G7: `ballistics bc-convert --source-model g1
  # --target-model g7 --bc-segment 2000:2500:0.45 --bc-segment 2500:3000:0.475` recommends G7.
  expect_identical(recommend_bc_family(bands, "G1")[["recommended"]][["candidate_drag_model"]],
                   "G7")
  expect_identical(recommend_bc_family(bands, "G1", candidates = c("G1", "G7", "G8"))[[
    "recommended"]][["candidate_drag_model"]], "G8")
  expect_equal(analyze_bc_segments(bands, "G1")[["conversion"]][["relative_rms"]],
               0.0049617135285239637, tolerance = 1e-12)

  expect_bc_refused(estimate_bc_segments(0.475), "base_bc", "0.475", "drag_model")
  expect_equal(estimate_bc_segments(0.475, drag_model = "G1")[["bc_value"]],
               c(0.475, 0.47030620833333331, 0.46091862499999997, 0.45153104166666663),
               tolerance = 1e-12)

  expect_bc_refused(identify_bullet_type("SMK", 168, 0.308, bc_value = 0.475), "bc_value",
                    "0.475", "drag_model")
  typed <- identify_bullet_type("SMK", 168, 0.308, bc_value = 0.475, drag_model = "G1")
  expect_identical(typed[["bullet_type"]], "MatchBoatTail")
  expect_equal(typed[["drop"]], 0.075, tolerance = 1e-12)
  # Without a BC the model default stays.
  expect_identical(identify_bullet_type("SMK", 168, 0.308)[["bullet_type"]], "MatchFlatBase")
  expect_identical(identify_bullet_type("SMK", 168, 0.308),
                   identify_bullet_type("SMK", 168, 0.308, drag_model = "G7"))

  expect_bc_refused(cluster_bc_predict(0.308, 175, 0.262, velocity_fps = 1800), "bc", "0.262",
                    "drag_model")
  cl <- cluster_bc_predict(0.308, 175, 0.262, "G7", velocity_fps = 1800)
  expect_equal(cl[["multiplier"]], 0.99, tolerance = 1e-12)
  expect_identical(as.integer(cl[["cluster_id"]]), 0L)
})

test_that("compute_wez() needs drag_model with bc, unless a custom table replaces both", {
  wez <- function(...) {
    compute_wez(velocity = 807.72, bc = 0.243, mass = 0.010886, diameter = 0.0078232,
                num_sims = 100, velocity_std = 3, wind_speed = 4, wind_std = 1,
                wind_call_error = 1, target_size = "60x60", wez_start = 100, wez_end = 300,
                wez_step = 100, ...)
  }
  p_hit <- function(w) vapply(w[["rows"]], function(r) r[["p_hit"]], numeric(1))
  expect_bc_refused(wez(), "bc", "0.243", "drag_model")
  expect_equal(p_hit(wez(drag_model = "G7")), c(1, 1, 0.02), tolerance = 1e-12)
  table <- data.frame(mach = c(0.5, 3), cd = c(0.3, 0.3))
  expect_identical(wez(custom_drag_table = table),
                   wez(custom_drag_table = table, drag_model = "G7"))
})

test_that("quick_drop_estimate() takes a drag model, and only G1", {
  expect_bc_refused(quick_drop_estimate(2700, 600, 168, 0.475), "bc", "0.475", "drag_model")
  expect_error(quick_drop_estimate(2700, 600, 168, 0.243, "G7"), "reads a G1 BC only")
  expect_equal(quick_drop_estimate(2700, 600, 168, 0.475, "G1"), 119.0516710339696,
               tolerance = 1e-12)
  expect_identical(quick_drop_estimate(2700, 600, 168, 0.475, "g1"),
                   quick_drop_estimate(2700, 600, 168, 0.475, "G1"))
})

test_that("hold_curve() and solve_robust_hold() need the load's drag model with its BC", {
  expect_bc_refused(hold_curve(list(bc = 0.475)), "bc", "0.475", "drag_model")
  expect_bc_refused(hold_curve(list(bc_value = 0.475)), "bc_value", "0.475", "drag_model")
  drop_300 <- function(load) hold_curve(load, max_range_m = 1000)$at_range(300)[["drop_mil"]]
  # 0.53.0 CLI: -u metric come-ups -v 800 -b 0.25 --drag-model g7 -m 10.886 -d 7.82
  # --zero-distance 100 --start 300 --end 300 --wind-speed 0 -o json (and -b 0.5).
  expect_equal(drop_300(list(velocity_mps = 800, bc = 0.25, drag_model = "g7")),
               1.5623249248063453, tolerance = 1e-12)
  expect_equal(drop_300(list(velocity_mps = 800, bc = 0.25, bc_type = "G7")),
               1.5623249248063453, tolerance = 1e-12)
  # Neither: 0.5 G7.
  expect_equal(drop_300(list()), 1.3651423853103908, tolerance = 1e-12)
  expect_identical(drop_300(list()), drop_300(list(bc = 0.5, drag_model = "g7")))

  txt <- paste0('{"version": 1, "nominal": "low", "scenarios": [',
                '{"name": "low", "segments": ["5:90:400", "3:90:800"]},',
                '{"name": "high", "segments": ["12:90:400", "9:270:800"]}]}')
  sc <- parse_wind_scenario_set(txt, units = "imperial")
  hold <- function(load) {
    r <- solve_robust_hold(sc, ranges_m = c(300, 600), target = "rect:18x30", load = load,
                           units = "imperial")
    r[["rows"]][[1]][["minimax_windage_mil"]]
  }
  expect_bc_refused(hold(list(muzzle_velocity_mps = 800, bc = 0.25)), "bc", "0.25",
                    "drag_model")
  # 0.53.0 CLI: -u metric hold-corridor with these scenarios in m/s and m, --ranges 300,600
  # --target rect:45.72x76.2 -v 800 -b 0.25 --drag-model g7 -m 10.886 -d 7.82
  # --sight-height 50.8 --zero-distance 100 -o json (and -b 0.5 --drag-model g1).
  expect_equal(hold(list(muzzle_velocity_mps = 800, bc = 0.25, drag_model = "g7")),
               -0.60698029193407976, tolerance = 1e-12)
  # Neither: 0.5 G1.
  expect_equal(hold(list(muzzle_velocity_mps = 800)), -0.60269253695064451, tolerance = 1e-12)
  expect_identical(hold(list(muzzle_velocity_mps = 800)),
                   hold(list(muzzle_velocity_mps = 800, bc = 0.5, drag_model = "g1")))
})

test_that("a card request without drag_model is refused, also through the bridge", {
  req <- list(muzzle_velocity = 2700, ballistic_coefficient = 0.475, mass = 168,
              diameter = 0.308, zero_distance = 100, start = 600, end = 600, step = 100)
  expect_bc_refused(come_ups(req), "ballistic_coefficient", "0.475", "drag_model")
  expect_bc_refused(range_table(req), "ballistic_coefficient", "0.475", "drag_model")
  expect_bc_refused(wind_card(c(req, list(wind_speeds = c(5, 10)))), "ballistic_coefficient",
                    "0.475", "drag_model")
  expect_bc_refused(pdf_card(req), "ballistic_coefficient", "0.475", "drag_model")
  ladder_only <- req[setdiff(names(req), "ballistic_coefficient")]
  ladder_only[["bc_segments"]] <- list(list(velocity_min = 0, velocity_max = 5000, bc = 0.475))
  expect_bc_refused(range_table(ladder_only), "bc_segments", "0.475", "drag_model")

  g1 <- c(req, list(drag_model = "g1"))
  row <- range_table(g1)[["rows"]][[1]]
  # 0.53.0 CLI: range-table -v 2700 -b 0.475 --drag-model g1 -m 168 -d 0.308 --zero-distance
  # 100 --start 600 --end 600 --step 100 --wind-speed 0 -o json; come-ups and wind-card
  # --wind-speeds 5,10 the same. 0.53.0 flies the omitted pressure as 1013.25 hPa.
  expect_equal(row[["drop_adj"]], 4.3488237208223515, tolerance = 1e-12)
  expect_equal(row[["velocity"]], 1678.4826321468518, tolerance = 1e-12)
  expect_equal(come_ups(c(req, list(drag_model = "G1")))[["rows"]][[1]][["drop_adj"]],
               4.3488237208223515, tolerance = 1e-12)
  expect_equal(unlist(wind_card(c(g1, list(wind_speeds = c(5, 10))))[["rows"]][[1]][["wind_columns"]]),
               c(-0.73489455120089819, -1.4698008958731672), tolerance = 1e-12)

  envelope <- function(request) {
    list(api_version = 1L, command = "card.range_table", request = request)
  }
  expect_bc_refused(bridge_call(envelope(req)), "ballistic_coefficient", "0.475", "drag_model")
  json <- paste0('{"api_version":1,"command":"card.come_ups","request":{"muzzle_velocity":',
                 '2700,"ballistic_coefficient":0.475,"mass":168,"diameter":0.308,',
                 '"zero_distance":100,"start":600,"end":600,"step":100}}')
  expect_bc_refused(bridge_call(json, raw_json = TRUE), "ballistic_coefficient", "0.475",
                    "drag_model")
  expect_bc_refused(bridge_call(json), "ballistic_coefficient", "0.475", "drag_model")
  # The bridge's card service keeps its own 1.5 in sight height (the range-table above with
  # --sight-height 1.5).
  expect_equal(bridge_call(envelope(g1))[["result"]][["rows"]][[1]][["drop_adj"]],
               4.4630075127771303, tolerance = 1e-12)
})

test_that("compare_loads() and generate_dope_card_pdf() need the drag model with a BC", {
  a <- list(name = "A", bc = 0.262, mass = 175, velocity = 2650, diameter = 0.308)
  b <- list(name = "B", bc = 0.45, drag_model = "G1", mass = 150, velocity = 2900,
            diameter = 0.308)
  compare <- function(loads) {
    compare_loads(loads, units = "imperial", start = 100, end = 500, step = 100,
                  format = "csv")[["text"]]
  }
  expect_bc_refused(compare(list(a, b)), "bc", "0.262", "drag_model")
  named <- compare(list(c(a, list(drag_model = "G7")), b))
  # 0.53.0 CLI: compare --load A:G7:0.262:175:2650:0.308 --load B:G1:0.45:150:2900:0.308
  # --zero-distance 100 --start 100 --end 500 --step 100 --wind-speed 0 -o csv (57.85 in
  # 0.52.0, before the 1013.25 hPa default pressure).
  expect_true(grepl("500,57.86,3.21,0.00,0.00,1856,1339,0.677,49.01,2.72", named, fixed = TRUE))
  expect_identical(named, compare(c("A:G7:0.262:175:2650:0.308", "B:G1:0.45:150:2900:0.308")))

  rows <- data.frame(range = 100, drop_adj = 0.1)
  expect_bc_refused(generate_dope_card_pdf(list(bc = 0.262), rows), "bc", "0.262",
                    "drag_model")
  is_pdf <- function(bytes) identical(rawToChar(bytes[1:5]), "%PDF-")
  expect_true(is_pdf(generate_dope_card_pdf(list(bc = 0.262, drag_model = "G7"), rows)))
  # Neither: the label's 0.5 G7. (Two runs of one card differ in their bytes, so only the
  # run is checked here.)
  expect_true(is_pdf(generate_dope_card_pdf(list(), rows)))
})
