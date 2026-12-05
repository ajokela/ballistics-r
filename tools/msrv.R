# Check Rust toolchain (cargo & rustc) and Minimum Supported Rust Version (MSRV)
desc <- read.dcf("DESCRIPTION")

if (!"SystemRequirements" %in% colnames(desc)) {
  stop("`SystemRequirements` not found in `DESCRIPTION`.")
}

sysreqs <- desc[, "SystemRequirements"]

if (!grepl("cargo", sysreqs, ignore.case = TRUE)) {
  stop("You must specify `Cargo (Rust's package manager)` in your `SystemRequirements`")
}

if (!grepl("rustc", sysreqs, ignore.case = TRUE)) {
  stop("You must specify `Cargo (Rust's package manager), rustc` in your `SystemRequirements`")
}

parts <- strsplit(sysreqs, ", ")[[1]]
rustc_ver <- parts[grepl("rustc", parts)]

# Add ~/.cargo/bin (and %USERPROFILE%\.cargo\bin on Windows) to PATH
is_windows <- .Platform[["OS.type"]] == "windows"
path_sep <- if (is_windows) ";" else ":"
cargo_bins <- c(
  file.path(Sys.getenv("HOME"), ".cargo", "bin"),
  if (is_windows && nzchar(Sys.getenv("USERPROFILE"))) {
    file.path(Sys.getenv("USERPROFILE"), ".cargo", "bin")
  }
)
cargo_bins <- unique(cargo_bins[nzchar(cargo_bins)])
Sys.setenv(PATH = paste(c(Sys.getenv("PATH"), cargo_bins), collapse = path_sep))

rustc_version <- tryCatch(
  system("rustc --version", intern = TRUE),
  error = function(e) {
    stop(paste(
      "----------------------- [RUST NOT FOUND]---------------------------",
      paste("The 'rustc' compiler was not found on PATH. Install", rustc_ver, "or higher from:"),
      "https://www.rust-lang.org/tools/install",
      "-------------------------------------------------------------------",
      sep = "\n"
    ))
  }
)

cargo_version <- tryCatch(
  system("cargo --version", intern = TRUE),
  error = function(e) {
    stop(paste(
      "----------------------- [CARGO NOT FOUND]--------------------------",
      "The 'cargo' command was not found on PATH. Install Cargo from:",
      "https://www.rust-lang.org/tools/install",
      "-------------------------------------------------------------------",
      sep = "\n"
    ))
  }
)

extract_semver <- function(ver) {
  if (length(ver) > 0 && grepl("\\d+\\.\\d+(\\.\\d+)?", ver[1])) {
    sub(".*?(\\d+\\.\\d+(\\.\\d+)?).*", "\\1", ver[1])
  } else {
    NA_character_
  }
}

msrv <- extract_semver(rustc_ver)
current_rust_version <- extract_semver(rustc_version)

if (!is.na(msrv) && !is.na(current_rust_version)) {
  if (utils::compareVersion(msrv, current_rust_version) == 1L) {
    stop(sprintf(
      "Minimum supported Rust version is %s, but installed rustc is %s.",
      msrv,
      current_rust_version
    ))
  }
}

message(sprintf("Using %s\nUsing %s", cargo_version[1], rustc_version[1]))
