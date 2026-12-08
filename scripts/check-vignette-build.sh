#!/usr/bin/env bash
# The release builds ship the vignette: `R CMD build` knits vignettes/ballistics.Rmd into
# inst/doc, and every binary is installed from that tarball, so it carries inst/doc too.
#
#   scripts/check-vignette-build.sh tools            # before R CMD build
#   scripts/check-vignette-build.sh tarball FILE     # after it
#
# `tools` fails, naming what to install, unless the R packages knitr and rmarkdown and the
# program pandoc are all there: without them R CMD build stops at the vignette. `tarball`
# fails unless FILE holds the built vignette, so a tarball made without it (for example with
# --no-build-vignettes) never becomes a release.

set -euo pipefail

case "${1:-}" in
  tools)
    Rscript --vanilla -e '
      pkgs <- c("knitr", "rmarkdown")
      missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
      if (length(missing) > 0L) {
        message("R CMD build needs the R package(s) ", paste(missing, collapse = " and "),
                " to build the vignette. Install them with\n  Rscript -e \"install.packages(c(",
                paste0("\x27", missing, "\x27", collapse = ", "), "))\"")
        quit(status = 1)
      }
      if (!rmarkdown::pandoc_available("1.12.3")) {
        message("R CMD build needs pandoc (1.12.3 or later) to build the vignette, and found ",
                "none. Install it (https://pandoc.org/installing.html; on macOS ",
                "`brew install pandoc`), or set RSTUDIO_PANDOC to the directory that holds it.")
        quit(status = 1)
      }
      cat("Vignette tools: knitr", format(packageVersion("knitr")), "- rmarkdown",
          format(packageVersion("rmarkdown")), "- pandoc", format(rmarkdown::pandoc_version()),
          "\n")
    '
    ;;
  tarball)
    tarball="${2:?usage: $0 tarball FILE}"
    if ! tar tzf "${tarball}" | grep -qx 'ballistics/inst/doc/ballistics.html'; then
      echo "${tarball} has no built vignette (ballistics/inst/doc/ballistics.html): rebuild it" \
        "with R CMD build, without --no-build-vignettes, so the binaries carry the vignette." >&2
      exit 1
    fi
    echo "Vignette built into ${tarball}"
    ;;
  *)
    echo "usage: $0 tools | $0 tarball FILE" >&2
    exit 2
    ;;
esac
