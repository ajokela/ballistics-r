# radial_dispersion(): a group's measured and Rayleigh miss radii (engine 0.53.0).

# A circular normal group of n shots with a fixed seed, in inches.
group_of <- function(n, seed = 1) {
  set.seed(seed)
  list(x = rnorm(n, sd = 0.4), y = rnorm(n, sd = 0.4))
}

test_that("radial_dispersion()'s r50 is calculate_cep(), bit for bit", {
  right <- c(0.4, -0.3, 0.9, -0.6, 0.1, 0.5, -0.2, -0.8, 0.3, 0.0)
  low <- c(-0.2, 0.6, 0.1, -0.5, 0.9, -0.7, 0.3, 0.2, -0.4, -0.1)
  expect_identical(radial_dispersion(right, low)$r50, calculate_cep(right, low))
  for (n in c(2, 3, 10, 57, 400)) {
    g <- group_of(n, seed = n)
    expect_identical(radial_dispersion(g$x, g$y)$r50, calculate_cep(g$x, g$y))
  }
})

test_that("radial_dispersion() returns the CLI's dispersion fields, in the input's units", {
  g <- group_of(30)
  d <- radial_dispersion(x = g$x, y = g$y)
  expect_s3_class(d, "ballistics_dispersion")
  expect_named(d, c("n", "center_x", "center_y", "mean_radius", "r50", "r90", "r95", "r99",
                    "rayleigh_sigma", "sigma_confidence", "rayleigh_sigma_lower",
                    "rayleigh_sigma_upper", "rayleigh_mean_radius", "rayleigh_r50",
                    "rayleigh_r90", "rayleigh_r95", "rayleigh_r99", "measured_supported",
                    "min_shots_beyond"))
  expect_identical(d$n, 30L)
  expect_identical(d$min_shots_beyond, 10L)
  expect_equal(d$center_x, mean(g$x), tolerance = 1e-14)
  expect_equal(d$center_y, mean(g$y), tolerance = 1e-14)
  r <- sqrt((g$x - mean(g$x))^2 + (g$y - mean(g$y))^2)
  expect_equal(d$mean_radius, mean(r), tolerance = 1e-14)
  expect_equal(unname(unlist(d[c("r50", "r90", "r95", "r99")])),
               stats::quantile(r, c(0.5, 0.9, 0.95, 0.99), names = FALSE),
               tolerance = 1e-14)
  # Inches to millimetres: every radius and the centre scale by 25.4; the flags and the
  # interval's confidence level do not move.
  mm <- radial_dispersion(g$x * 25.4, g$y * 25.4)
  expect_identical(mm$sigma_confidence, d$sigma_confidence)
  for (k in setdiff(names(d), c("n", "measured_supported", "min_shots_beyond",
                                "sigma_confidence"))) {
    expect_equal(mm[[k]], d[[k]] * 25.4, tolerance = 1e-13, label = k)
  }
  expect_identical(mm$measured_supported, d$measured_supported)
})

test_that("measured_supported needs 10 shots beyond: 20 for R50, 100 R90, 200 R95, 1000 R99", {
  flags <- function(n) {
    g <- group_of(n, seed = n)
    radial_dispersion(g$x, g$y)$measured_supported
  }
  expect_identical(flags(2), c(r50 = FALSE, r90 = FALSE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(19), c(r50 = FALSE, r90 = FALSE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(20), c(r50 = TRUE, r90 = FALSE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(99), c(r50 = TRUE, r90 = FALSE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(100), c(r50 = TRUE, r90 = TRUE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(199), c(r50 = TRUE, r90 = TRUE, r95 = FALSE, r99 = FALSE))
  expect_identical(flags(200), c(r50 = TRUE, r90 = TRUE, r95 = TRUE, r99 = FALSE))
  expect_identical(flags(999), c(r50 = TRUE, r90 = TRUE, r95 = TRUE, r99 = FALSE))
  expect_identical(flags(1000), c(r50 = TRUE, r90 = TRUE, r95 = TRUE, r99 = TRUE))
})

test_that("the Rayleigh radii are the circular normal multiples of sigma", {
  g <- group_of(25)
  d <- radial_dispersion(g$x, g$y)
  s <- d$rayleigh_sigma
  # The published ratios, to their 5 decimals ...
  expect_equal(round(d$rayleigh_r50 / s, 5), 1.17741)
  expect_equal(round(d$rayleigh_r90 / s, 5), 2.14597)
  expect_equal(round(d$rayleigh_r95 / s, 5), 2.44775)
  expect_equal(round(d$rayleigh_r99 / s, 5), 3.03485)
  expect_equal(round(d$rayleigh_mean_radius / s, 5), 1.25331)
  # ... and the closed forms they round, sqrt(-2 log(1 - p)) and sqrt(pi / 2).
  expect_equal(d$rayleigh_r50 / s, sqrt(-2 * log(0.5)), tolerance = 1e-14)
  expect_equal(d$rayleigh_r90 / s, sqrt(-2 * log(0.1)), tolerance = 1e-14)
  expect_equal(d$rayleigh_r95 / s, sqrt(-2 * log(0.05)), tolerance = 1e-14)
  expect_equal(d$rayleigh_r99 / s, sqrt(-2 * log(0.01)), tolerance = 1e-14)
  expect_equal(d$rayleigh_mean_radius / s, sqrt(pi / 2), tolerance = 1e-14)
  # Ballistipedia's unbiased sigma: c_G(2n - 1) * sqrt(sum(r^2) / (2(n - 1))), with
  # c_G(m) = 1 / c4(m) = sqrt((m - 1) / 2) * Gamma((m - 1) / 2) / Gamma(m / 2).
  n <- length(g$x)
  r2 <- (g$x - mean(g$x))^2 + (g$y - mean(g$y))^2
  m <- 2 * n - 1
  c_g <- sqrt((m - 1) / 2) * exp(lgamma((m - 1) / 2) - lgamma(m / 2))
  expect_equal(s, c_g * sqrt(sum(r2) / (2 * (n - 1))), tolerance = 1e-12)
})

test_that("radial_dispersion() matches the independent Python oracle on a fixed 12-shot group", {
  # The engine's oracle group and values: numpy 2.5.5 (mean, hypot, percentile's linear rule)
  # and Ballistipedia's sigma with c_G from its spreadsheet formula (math.lgamma), printed with
  # repr by the engine work's oracle.py.
  x <- c(0.4123, 1.9871, -0.8342, 0.0457, 2.6619, -1.4120, 0.9003, 0.3311, -0.2768, 1.2245,
         -2.0391, 0.7180)
  y <- c(-2.1034, -1.4410, -2.9927, -1.8826, -2.3305, -3.0472, -0.9851, -2.6614, -1.7203,
         -2.2209, -2.4486, -1.1937)
  oracle <- c(
    center_x = 0.30989999999999995,
    center_y = -2.0856166666666667,
    mean_radius = 1.2357819239182823,
    r50 = 1.1148650980144876,
    r90 = 2.3254627486353745,
    r95 = 2.3701885870766644,
    r99 = 2.375541610700271,
    rayleigh_sigma = 1.073846473786909,
    rayleigh_mean_radius = 1.3458669669035315,
    rayleigh_r50 = 1.2643576008796076,
    rayleigh_r90 = 2.3044380501973203,
    rayleigh_r95 = 2.6285043028496764,
    rayleigh_r99 = 3.2589675442376618
  )
  d <- radial_dispersion(x, y)
  expect_identical(d$n, 12L)
  for (k in names(oracle)) {
    rel <- abs((d[[k]] - oracle[[k]]) / oracle[[k]])
    expect_lt(rel, 1e-12, label = sprintf("%s relative error vs the oracle", k))
  }
  expect_identical(d$measured_supported, c(r50 = FALSE, r90 = FALSE, r95 = FALSE, r99 = FALSE))
})

test_that("radial_dispersion() refuses impacts that have no miss radii", {
  expect_error(radial_dispersion(1:3, 1:2), "`x` has 3 shots and `y` has 2")
  expect_error(radial_dispersion(numeric(0), numeric(0)), "at least 2 shots.*got 0")
  expect_error(radial_dispersion(1, 2), "at least 2 shots.*got 1")
  expect_error(radial_dispersion(c(0, NA, 1), c(0, 1, 2)), "`x` is NA at shot 2")
  expect_error(radial_dispersion(c(0, 1, 1), c(0, NA_real_, NA)), "`y` is NA at shot 2, 3")
  expect_error(radial_dispersion(c(0, NaN, 1), c(0, 1, 2)), "`x` is NaN at shot 2")
  expect_error(radial_dispersion(c(0, 1, 2), c(0, Inf, -Inf)), "`y` is Inf at shot 2, 3")
  expect_error(radial_dispersion(c("0", "1"), c(0, 1)), "numeric vector.*got character")
  expect_error(radial_dispersion(c(0, 1), NULL), "`y` as a numeric vector.*got NULL")
  # Finite, but its squared radii overflow: the engine has no answer either.
  expect_error(radial_dispersion(c(1e308, -1e308), c(0, 0)), "no answer")
})

test_that("a dispersion prints its radii and marks the measured ones a small group cannot carry", {
  right <- c(0.4, -0.3, 0.9, -0.6, 0.1, 0.5, -0.2, -0.8, 0.3, 0.0)
  low <- c(-0.2, 0.6, 0.1, -0.5, 0.9, -0.7, 0.3, 0.2, -0.4, -0.1)
  out <- capture.output(print(radial_dispersion(right, low)))
  expect_match(out[1], "Miss radii of 10 shots")
  expect_true(any(grepl("R95 +[0-9.]+\\*", out)))
  expect_true(any(grepl("Fewer than 10 shots lie beyond", out)))
  expect_true(any(grepl("Rayleigh figure is the better", out)))
  g <- group_of(1000)
  big <- capture.output(print(radial_dispersion(g$x, g$y)))
  expect_false(any(grepl("\\*", big)))
  expect_false(any(grepl("Fewer than", big)))
})
