# Configure src/Makevars (Unix) or src/Makevars.win (Windows) from templates.
source("tools/msrv.R")

env_debug <- Sys.getenv("DEBUG")
env_not_cran <- Sys.getenv("NOT_CRAN")
vendor_exists <- file.exists("src/rust/vendor.tar.xz") || dir.exists("src/vendor")

is_not_cran <- nzchar(env_not_cran)
is_debug <- nzchar(env_debug)

if (is_debug) {
  is_not_cran <- TRUE
  message("Creating DEBUG build.")
}

if (!is_not_cran) {
  message("Building release binary.")
}

.cran_flags <- if (!is_not_cran && vendor_exists) "-j 2 --offline" else ""
.profile <- if (is_debug) "" else "--release"
.clean_targets <- if (is_debug || is_not_cran) "" else "$(TARGET_DIR)"

webr_target <- "wasm32-unknown-emscripten"
is_wasm <- identical(R.version$platform, webr_target)
if (is_wasm) {
  message("Building for WebR.")
}

target_libpath <- if (is_wasm) webr_target else NULL
cfg <- if (is_debug) "debug" else "release"
.libdir <- paste(c(target_libpath, cfg), collapse = "/")
.target <- if (is_wasm) paste0("--target=", webr_target) else ""
.panic_exports <- if (is_wasm) {
  "CARGO_PROFILE_DEV_PANIC=\"abort\" CARGO_PROFILE_RELEASE_PANIC=\"abort\" "
} else {
  ""
}

is_macos <- identical(Sys.info()[["sysname"]], "Darwin")
.macos_target <- Sys.getenv("MACOSX_DEPLOYMENT_TARGET", unset = "")
if (is_macos && !nzchar(.macos_target)) {
  libr <- file.path(R.home("lib"), "libR.dylib")
  out <- tryCatch(system2("otool", c("-l", libr), stdout = TRUE, stderr = FALSE), error = function(e) character())
  idx <- grep("LC_BUILD_VERSION", out, fixed = TRUE)
  if (length(idx) > 0L) {
    block <- out[seq(idx[1L], min(length(out), idx[1L] + 8L))]
    m <- regmatches(block, regexpr("minos[[:space:]]+[0-9]+[.][0-9]+", block))
    if (length(m) > 0L) .macos_target <- sub("^minos[[:space:]]+", "", m[1L])
  }
  if (!nzchar(.macos_target)) {
    idx2 <- grep("LC_VERSION_MIN_MACOSX", out, fixed = TRUE)
    if (length(idx2) > 0L) {
      block <- out[seq(idx2[1L], min(length(out), idx2[1L] + 6L))]
      m <- regmatches(block, regexpr("version[[:space:]]+[0-9]+[.][0-9]+", block))
      if (length(m) > 0L) .macos_target <- sub("^version[[:space:]]+", "", m[1L])
    }
  }
  if (!nzchar(.macos_target)) {
    .macos_target <- if (getRversion() >= "4.6.0") "13.0" else "11.0"
  }
}
.macos_exports <- if (is_macos) {
  sprintf("MACOSX_DEPLOYMENT_TARGET=%s ", .macos_target)
} else {
  ""
}

is_windows <- .Platform[["OS.type"]] == "windows"
.win_target <- if (identical(R.version$arch, "aarch64")) {
  "aarch64-pc-windows-gnullvm"
} else if (identical(.Machine$sizeof.pointer, 4L)) {
  "i686-pc-windows-gnu"
} else {
  "x86_64-pc-windows-gnu"
}

mv_fp <- if (is_windows) "src/Makevars.win.in" else "src/Makevars.in"
mv_ofp <- if (is_windows) "src/Makevars.win" else "src/Makevars"

if (file.exists(mv_ofp)) {
  invisible(file.remove(mv_ofp))
}

mv_txt <- readLines(mv_fp)
new_txt <- gsub("@CRAN_FLAGS@", .cran_flags, mv_txt, fixed = TRUE) |>
  gsub("@PROFILE@", .profile, x = _, fixed = TRUE) |>
  gsub("@CLEAN_TARGET@", .clean_targets, x = _, fixed = TRUE) |>
  gsub("@LIBDIR@", .libdir, x = _, fixed = TRUE) |>
  gsub("@TARGET@", .target, x = _, fixed = TRUE) |>
  gsub("@PANIC_EXPORTS@", .panic_exports, x = _, fixed = TRUE) |>
  gsub("@MACOS_EXPORTS@", .macos_exports, x = _, fixed = TRUE) |>
  gsub("@WIN_TARGET@", .win_target, x = _, fixed = TRUE)

message("Writing `", mv_ofp, "`.")
con <- file(mv_ofp, open = "wb")
writeLines(new_txt, con, sep = "\n")
close(con)
