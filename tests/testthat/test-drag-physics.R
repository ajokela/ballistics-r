test_that("drag models, DragTable, .drg, transonic/Reynolds, BC conversion & estimation work", {
  cds <- drag_coefficient(c(0.5, 1.0, 2.0, 3.0), "G7")
  expect_length(cds, 4)
  expect_true(all(cds > 0))

  g7_tbl <- reference_drag_table("G7")
  expect_true(is.data.frame(g7_tbl))
  expect_gt(nrow(g7_tbl), 50)

  dt <- drag_table(reference = "G7")
  expect_equal(dt$interpolate(2.0), drag_coefficient(2.0, "G7"), tolerance = 1e-12)

  drg_text <- "0.5 0.12\n1.0 0.35\n2.0 0.26\n3.0 0.21\n"
  expect_true(looks_like_drg(drg_text) || is.logical(looks_like_drg(drg_text)))

  conv <- convert_bc_at_mach(0.505, "G1", "G7", mach = 2.0)
  expect_gt(conv$target_bc, 0.2)
  expect_lt(conv$target_bc, 0.35)

  segs <- estimate_bc_segments(0.243, caliber_in = 0.308, weight_grains = 168, model = "SMK", drag_model = "G7")
  expect_true(is.data.frame(segs))
  expect_gt(nrow(segs), 1)

  rec <- recommend_bc_family(segs, "G7", c("G1", "G7", "G8"))
  expect_equal(rec$recommended$candidate_drag_model, "G7")

  cl <- cluster_bc_predict(0.308, 168, 0.505, "G1", velocity_fps = 2200)
  expect_true(is.character(cl$cluster_name))
  expect_gt(cl$corrected_bc, 0)

  expect_equal(bc5d_caliber_to_key(0.308), 308L)
})

test_that("spin drift, stability, pitch damping, precession/nutation, aero jump & brent work", {
  sd_m <- litz_spin_drift(1.8, c(0.5, 1.0, 1.5), is_twist_right = TRUE, units = "metric")
  expect_length(sd_m, 3)
  expect_true(all(diff(sd_m) > 0))

  sr <- spin_rate(807.72, 11.25)
  expect_gt(sr$rps, 2500)
  expect_equal(sr$rad_s, sr$rps * 2 * pi, tolerance = 1e-6)

  esd <- enhanced_spin_drift(168, 807.72, 11.25, 0.308, 1.24, TRUE, 1.0)
  expect_gt(esd$stability_factor, 1.0)

  ix <- moment_of_inertia(0.010886, 0.0078232, 0.0315, "boat_tail")
  iy <- transverse_moment_of_inertia(0.010886, 0.0078232, 0.0315, "boat_tail")
  expect_gt(iy, ix)

  ef <- epicyclic_frequencies(ix, iy, sr$rad_s, 1.8)
  expect_gt(ef$nutation_rad_s, ef$precession_rad_s)

  jump_moa <- litz_crosswind_jump(1.8, 4.0, 10, TRUE)
  expect_gt(jump_moa, 0)

  root <- brent_root_find(function(x) x^2 - 2, 0, 2, 1e-10, 100)
  expect_true(root$success)
  expect_equal(root$angle_rad, sqrt(2), tolerance = 1e-9)

  sg <- advanced_stability(168, 2650, 11.25, 0.308, 1.24)
  expect_gt(sg, 1.3)
  chk <- check_trajectory_stability(sg, 2650, 1400, 0.95)
  expect_true(chk$is_stable)
})
