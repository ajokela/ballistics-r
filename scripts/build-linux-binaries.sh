#!/usr/bin/env bash
# Build & verify precompiled Linux binary R packages (aarch64 and x86_64)
# on Ubuntu 24.04 LTS (glibc 2.39) with official Posit R builds via Docker.
#
# Usage:
#   ./scripts/build-linux-binaries.sh                  # builds both arm64 and amd64
#   ./scripts/build-linux-binaries.sh arm64            # builds linux-aarch64 only
#   ./scripts/build-linux-binaries.sh amd64            # builds linux-x86_64 only
#   R_VERSION=4.5.3 ./scripts/build-linux-binaries.sh  # build for an older R version

set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DIST_DIR="${ROOT_DIR}/dist"
R_VERSION="${R_VERSION:-4.6.2}"
UBUNTU_TAG="${UBUNTU_TAG:-24.04}"
PKG_VER="$(sed -n 's/^Version:[[:space:]]*//p' "${ROOT_DIR}/DESCRIPTION" | head -n 1 | tr -d '\r')"
SRC_TARBALL="${DIST_DIR}/ballistics_${PKG_VER}.tar.gz"

mkdir -p "${DIST_DIR}"

if [[ ! -f "${SRC_TARBALL}" ]]; then
  echo "Source tarball not found at ${SRC_TARBALL}; building it first..."
  # R CMD build knits the vignette (knitr, rmarkdown, pandoc); the binaries are installed from
  # the tarball, so they carry the vignette the tarball holds.
  "${ROOT_DIR}/scripts/check-vignette-build.sh" tools
  (cd "${ROOT_DIR}" && PATH="/usr/bin:${PATH}" R CMD build --no-manual . && mv "ballistics_${PKG_VER}.tar.gz" "${SRC_TARBALL}")
fi
"${ROOT_DIR}/scripts/check-vignette-build.sh" tarball "${SRC_TARBALL}"

if [[ $# -eq 0 ]]; then
  ARCHES=("arm64" "amd64")
else
  ARCHES=("$@")
fi

build_arch() {
  local arch="$1"
  local docker_platform="linux/${arch}"
  local arch_label
  case "${arch}" in
    arm64) arch_label="linux-aarch64" ;;
    amd64) arch_label="linux-x86_64" ;;
    *)
      echo "Unsupported arch: ${arch} (use arm64 or amd64)" >&2
      exit 1
      ;;
  esac

  local cache_vol="ballistics-rust-cache-${arch_label}"
  local deb_url="https://cdn.posit.co/r/ubuntu-2404/pkgs/r-${R_VERSION}_1_${arch}.deb"
  echo "============================================================"
  echo "Building ${arch_label} binary (Ubuntu ${UBUNTU_TAG}, R ${R_VERSION})"
  echo "============================================================"

  local out_name
  out_name="$(
    docker run --rm \
      --platform "${docker_platform}" \
      -v "${DIST_DIR}:/dist" \
      -v "${cache_vol}:/opt/rust" \
      -e "PKG_VER=${PKG_VER}" \
      -e "ARCH_LABEL=${arch_label}" \
      -e "R_VERSION=${R_VERSION}" \
      -e "DEB_URL=${deb_url}" \
      -e "CARGO_HOME=/opt/rust/cargo" \
      -e "RUSTUP_HOME=/opt/rust/rustup" \
      -e "NOT_CRAN=true" \
      "ubuntu:${UBUNTU_TAG}" \
      bash -euo pipefail -c '
        export DEBIAN_FRONTEND=noninteractive
        apt-get update -qq >&2
        apt-get install -y -qq --no-install-recommends curl ca-certificates build-essential binutils >&2

        # Install official Posit R build for Ubuntu 24.04 (cached in volume)
        mkdir -p /opt/rust/debs
        DEB_PATH="/opt/rust/debs/r-${R_VERSION}_${ARCH_LABEL}.deb"
        if [[ ! -f "${DEB_PATH}" ]]; then
          curl -fsSL -o "${DEB_PATH}" "${DEB_URL}" >&2
        fi
        apt-get install -y -qq "${DEB_PATH}" >&2
        export PATH="/opt/R/${R_VERSION}/bin:/opt/rust/cargo/bin:${PATH}"

        # Install minimal Rust toolchain if not already cached in Docker volume
        if ! command -v cargo >/dev/null 2>&1; then
          curl --proto "=https" --tlsv1.2 -sSf https://sh.rustup.rs | \
            sh -s -- -y --profile minimal --default-toolchain stable --no-modify-path >&2
        fi
        rustc --version >&2
        cargo --version >&2

        R_MINOR="$(Rscript -e "cat(paste(R.version\$major, sub(\"[.].*$\", \"\", R.version\$minor), sep = \".\"))")"
        echo "Target R=${R_MINOR} (${R_VERSION}), Ubuntu 24.04, arch=$(uname -m)" >&2

        WORKDIR="$(mktemp -d)"
        trap "rm -rf \"${WORKDIR}\"" EXIT
        cd "${WORKDIR}"
        tar xzf "/dist/ballistics_${PKG_VER}.tar.gz"

        mkdir -p "${WORKDIR}/build-lib"
        R CMD INSTALL -l "${WORKDIR}/build-lib" --no-multiarch --build ballistics >&2

        BUILT_TGZ="$(ls -1 ballistics_${PKG_VER}_R_*.tar.gz | head -n 1)"
        SO_PATH="${WORKDIR}/build-lib/ballistics/libs/ballistics.so"
        if command -v objdump >/dev/null 2>&1 && [[ -f "${SO_PATH}" ]]; then
          MAX_GLIBC="$(objdump -T "${SO_PATH}" | grep -oE "GLIBC_[0-9]+\.[0-9]+(\.[0-9]+)?" | sort -Vu | tail -n 1 || true)"
          echo "Compiled ballistics.so max required symbol version: ${MAX_GLIBC:-unknown}" >&2
        fi

        OUT_FILE="ballistics_${PKG_VER}_${ARCH_LABEL}_R${R_MINOR}.tar.gz"
        cp "${BUILT_TGZ}" "/dist/${OUT_FILE}"
        echo "${OUT_FILE}"
      '
  )"

  out_name="$(echo "${out_name}" | tail -n 1 | tr -d '\r')"
  echo "Built: ${DIST_DIR}/${out_name}"
  ls -lh "${DIST_DIR}/${out_name}"

  echo "--- Smoke-testing ${out_name} in clean Ubuntu ${UBUNTU_TAG} + R ${R_VERSION} container (NO Rust or gcc installed) ---"
  docker run --rm \
    --platform "${docker_platform}" \
    -v "${DIST_DIR}:/dist:ro" \
    -v "${cache_vol}:/opt/rust:ro" \
    -e "OUT_FILE=${out_name}" \
    -e "PKG_VER=${PKG_VER}" \
    -e "R_VERSION=${R_VERSION}" \
    -e "ARCH_LABEL=${arch_label}" \
    "ubuntu:${UBUNTU_TAG}" \
    bash -euo pipefail -c '
      export DEBIAN_FRONTEND=noninteractive
      apt-get update -qq >/dev/null
      apt-get install -y -qq "/opt/rust/debs/r-${R_VERSION}_${ARCH_LABEL}.deb" >/dev/null
      export PATH="/opt/R/${R_VERSION}/bin:${PATH}"
      Rscript - <<'\''RSCRIPT'\''
        outfile <- file.path("/dist", Sys.getenv("OUT_FILE"))
        tmplib <- tempfile("ballistics_verify_")
        dir.create(tmplib, recursive = TRUE)
        install.packages(outfile, lib = tmplib, repos = NULL, type = "source")
        library(ballistics, lib.loc = tmplib)
        cat("Loaded from:", path.package("ballistics"), "\n")
        cat("Engine version:", engine_version(), "\n")
        stopifnot(identical(engine_version(), Sys.getenv("PKG_VER")))
        tr <- solve_trajectory(ballistic_inputs(bc_value = 0.243, bc_type = "G7"), max_range = 500, auto_zero = TRUE)
        stopifnot(tr$max_range > 495)
        # Every vignette came with the binary: an HTML for each source in doc/, among them
        # ballistics.html, rifle-system.html and elk-720.html.
        doc <- system.file("doc", package = "ballistics", lib.loc = tmplib)
        html <- sub("[.]Rmd$", ".html", list.files(doc, pattern = "[.]Rmd$"))
        stopifnot(c("ballistics.html", "rifle-system.html", "elk-720.html") %in% html, file.exists(file.path(doc, html)))
        mc <- run_monte_carlo(
          ballistic_inputs(bc_value = 0.243, bc_type = "G7"),
          params = list(num_simulations = 20L, velocity_std_dev = 3.0),
          seed = 42L
        )
        stopifnot(length(mc$ranges) == 20L)
        stopifnot(length(drag_coefficient(c(0.8, 1.5, 2.5), "G7")) == 3L)
        pdf_bytes <- generate_dope_card_pdf(
          config = list(rifle_name = "SmokeTest", bullet = "168gr", bc = 0.243, drag_model = "G7", velocity_fps = 2650),
          rows = data.frame(range = c(100, 200), drop_adj = c(0.0, 0.5), wind_adj = c(0.1, 0.2), velocity = c(2500, 2350), energy = c(2300, 2050), time = c(0.12, 0.25))
        )
        stopifnot(is.raw(pdf_bytes) && length(pdf_bytes) > 500L)
        cat("Smoke test PASSED on", R.version$platform, "\n")
RSCRIPT
    '
}

for a in "${ARCHES[@]}"; do
  build_arch "${a}"
done

echo "All requested Linux binary packages built and verified!"
