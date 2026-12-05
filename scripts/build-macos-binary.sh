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
export MACOSX_DEPLOYMENT_TARGET="${MACOSX_DEPLOYMENT_TARGET:-11.0}"

R_MINOR="$(Rscript -e 'cat(paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = "."))')"
HOST_ARCH="$(uname -m)"
case "${HOST_ARCH}" in
  arm64|aarch64) ARCH_LABEL="macos-arm64" ;;
  x86_64)        ARCH_LABEL="macos-x86_64" ;;
  *)             ARCH_LABEL="macos-${HOST_ARCH}" ;;
esac

echo "=== Building universal source tarball ==="
(
  cd "${ROOT_DIR}"
  rm -f "ballistics_${PKG_VER}.tar.gz"
  R CMD build --no-manual .
  mv "ballistics_${PKG_VER}.tar.gz" "${DIST_DIR}/"
)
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
    cat("Smoke test PASSED on", R.version$platform, "\n")
  '
)
