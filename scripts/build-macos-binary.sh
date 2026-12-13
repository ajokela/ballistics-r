#!/usr/bin/env bash
# Build & verify the universal source tarball (.tar.gz) and macOS binary (.tgz)
# for the host macOS architecture and installed R version.

set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DIST_DIR="${ROOT_DIR}/dist"
PKG_VER="$(sed -n 's/^Version:[[:space:]]*//p' "${ROOT_DIR}/DESCRIPTION" | head -n 1 | tr -d '\r')"

mkdir -p "${DIST_DIR}"

# Ensure Apple clang (/usr/bin) precedes Homebrew/LLVM clang on PATH so -arch works with CRAN R.
export PATH="/usr/bin:${PATH}"
if [[ -z "${MACOSX_DEPLOYMENT_TARGET:-}" ]]; then
  MACOSX_DEPLOYMENT_TARGET="$(Rscript -e '
    out <- tryCatch(system2("otool", c("-l", file.path(R.home("lib"), "libR.dylib")), stdout = TRUE, stderr = FALSE), error = function(e) character())
    val <- ""
    idx <- grep("LC_BUILD_VERSION", out, fixed = TRUE)
    if (length(idx) > 0L) {
      blk <- out[seq(idx[1L], min(length(out), idx[1L] + 8L))]
      m <- regmatches(blk, regexpr("minos[[:space:]]+[0-9]+[.][0-9]+", blk))
      if (length(m) > 0L) val <- sub("^minos[[:space:]]+", "", m[1L])
    }
    if (!nzchar(val)) {
      idx2 <- grep("LC_VERSION_MIN_MACOSX", out, fixed = TRUE)
      if (length(idx2) > 0L) {
        blk <- out[seq(idx2[1L], min(length(out), idx2[1L] + 6L))]
        m <- regmatches(blk, regexpr("version[[:space:]]+[0-9]+[.][0-9]+", blk))
        if (length(m) > 0L) val <- sub("^version[[:space:]]+", "", m[1L])
      }
    }
    cat(if (nzchar(val)) val else if (getRversion() >= "4.6.0") "13.0" else "11.0")
  ')"
  export MACOSX_DEPLOYMENT_TARGET
fi

R_MINOR="$(Rscript -e 'cat(paste(R.version$major, sub("[.].*$", "", R.version$minor), sep = "."))')"
HOST_ARCH="$(uname -m)"
case "${HOST_ARCH}" in
  arm64|aarch64) ARCH_LABEL="macos-arm64" ;;
  x86_64)        ARCH_LABEL="macos-x86_64" ;;
  *)             ARCH_LABEL="macos-${HOST_ARCH}" ;;
esac

echo "=== Building universal source tarball ==="
# R CMD build knits the vignette (knitr, rmarkdown, pandoc); the binary is installed from the
# tarball below, so it carries the vignette the tarball holds.
"${ROOT_DIR}/scripts/check-vignette-build.sh" tools
(
  cd "${ROOT_DIR}"
  rm -f "ballistics_${PKG_VER}.tar.gz"
  R CMD build --no-manual .
  mv "ballistics_${PKG_VER}.tar.gz" "${DIST_DIR}/"
)
"${ROOT_DIR}/scripts/check-vignette-build.sh" tarball "${DIST_DIR}/ballistics_${PKG_VER}.tar.gz"
ls -lh "${DIST_DIR}/ballistics_${PKG_VER}.tar.gz"

echo "=== Building ${ARCH_LABEL} binary for R ${R_MINOR} ==="
WORKDIR="$(mktemp -d)"
trap 'rm -rf "${WORKDIR}"' EXIT
(
  cd "${WORKDIR}"
  tar xzf "${DIST_DIR}/ballistics_${PKG_VER}.tar.gz"
  mkdir -p build-lib
  NOT_CRAN=true R CMD INSTALL -l build-lib --no-multiarch --build ballistics
  OUT_FILE="ballistics_${PKG_VER}_${ARCH_LABEL}_R${R_MINOR}.tgz"
  cp "ballistics_${PKG_VER}.tgz" "${DIST_DIR}/${OUT_FILE}"
  echo "Built: ${DIST_DIR}/${OUT_FILE}"
  ls -lh "${DIST_DIR}/${OUT_FILE}"

  echo "=== Smoke-testing ${OUT_FILE} in a fresh temporary library ==="
  TMPLIB="${WORKDIR}/verify-lib"
  mkdir -p "${TMPLIB}"
  OUT_PATH="${DIST_DIR}/${OUT_FILE}" TMPLIB="${TMPLIB}" PKG_VER="${PKG_VER}" Rscript -e '
    out_path <- Sys.getenv("OUT_PATH")
    tmplib <- Sys.getenv("TMPLIB")
    install.packages(out_path, lib = tmplib, repos = NULL, type = "mac.binary")
    library(ballistics, lib.loc = tmplib)
    cat("Loaded from:", path.package("ballistics"), "\n")
    stopifnot(startsWith(normalizePath(path.package("ballistics")), normalizePath(tmplib)))
    stopifnot(identical(engine_version(), Sys.getenv("PKG_VER")))
    tr <- solve_trajectory(ballistic_inputs(bc_value = 0.243, bc_type = "G7"), max_range = 500, auto_zero = TRUE)
    stopifnot(tr$max_range > 495)
    # Every vignette came with the binary: an HTML for each source in doc/, among them
    # ballistics.html, rifle-system.html and elk-720.html.
    doc <- system.file("doc", package = "ballistics", lib.loc = tmplib)
    html <- sub("[.]Rmd$", ".html", list.files(doc, pattern = "[.]Rmd$"))
    stopifnot(c("ballistics.html", "rifle-system.html", "elk-720.html") %in% html, file.exists(file.path(doc, html)))
    cat("Smoke test PASSED on", R.version$platform, "\n")
  '
)
