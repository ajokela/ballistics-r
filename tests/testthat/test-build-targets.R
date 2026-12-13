# R-universe builds the package for WebAssembly (webR) and for Windows arm64 as well. In 0.52.0
# and 0.53.0 both builds failed: the WebAssembly one on the engine's BC5D path cache, which the
# engine compiles out there, and the Windows arm64 one on a C compile for the build host
# (stacker, through pest 2.9.3 and later), which has no MSVC headers on those runners.

test_that("the Rust dependencies compile no C, for any target or host", {
  lock <- test_path("..", "..", "src", "rust", "Cargo.lock")
  skip_if_not(file.exists(lock), "run from the source tree")
  pkgs <- sub('^name = "(.*)"$', "\\1", grep("^name = ", readLines(lock), value = TRUE))
  expect_false(any(c("stacker", "psm", "cc", "pest_stack_guard") %in% pkgs))
  pest <- readLines(lock)
  v <- pest[which(pest == 'name = "pest"') + 1L]
  expect_match(v, '^version = "2\\.9\\.[012]"$')
})

bc5d_file <- function(caliber = 0.308, corrupt = FALSE) {
  f32 <- function(x) writeBin(as.double(x), raw(), size = 4, endian = "little")
  u32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
  body <- c(f32(c(175, 0.262, 2650, 1000, 2650)), f32(c(0.96, 1, 0.92, 1)))
  gz <- tempfile()
  con <- gzfile(gz, "wb")
  writeBin(body, con)
  close(con)
  g <- readBin(gz, "raw", file.size(gz))
  unlink(gz)
  crc <- g[length(g) - 7:4]
  if (corrupt) body[length(body)] <- as.raw(bitwXor(as.integer(body[length(body)]), 1L))
  path <- tempfile(fileext = ".bin")
  writeBin(c(charToRaw("BC5D"), u32(2), f32(caliber), u32(c(0, 0, 1, 1, 1, 2, 2)), raw(8), crc,
             raw(28), body), path)
  path
}

test_that("a verified BC5D load checks the checksum and the caliber", {
  ok <- bc5d_file()
  on.exit(unlink(ok))
  tab <- bc5d_table_load(ok, verified = TRUE, caliber_in = 0.308)
  expect_equal(tab$get_effective_bc(175, 0.262, 2650, 1000, "G7"), 0.262 * 0.92, tolerance = 1e-6)
  expect_error(bc5d_table_load(ok, verified = TRUE, caliber_in = 0.338), "caliber")
  bad <- bc5d_file(corrupt = TRUE)
  on.exit(unlink(bad), add = TRUE)
  expect_error(bc5d_table_load(bad, verified = TRUE), "(?i)checksum")
})
