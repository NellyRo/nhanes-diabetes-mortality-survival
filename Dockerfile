# End-to-end run: download -> SQL cohort build (DuckDB) -> survival analysis -> tests (CPU only)
# Override with --build-arg BASE_IMAGE=... to use a registry mirror.
ARG BASE_IMAGE=rocker/r-ver:4.6.2
FROM ${BASE_IMAGE}

# System libraries for the R packages (fs, stringi, haven, ragg, clipr) and a font. The -dev
# package names are stable across Ubuntu releases.
RUN apt-get update \
 && apt-get install -y --no-install-recommends libuv1-dev libicu-dev zlib1g-dev libx11-dev \
      libfontconfig1-dev libfreetype-dev libpng-dev libtiff-dev libjpeg-dev libwebp-dev \
      libharfbuzz-dev libfribidi-dev fonts-dejavu-core \
 && rm -rf /var/lib/apt/lists/*

# Package versions come from renv.lock; binaries are fetched from the same dated Posit Package
# Manager snapshot, built for this image's Ubuntu release.
WORKDIR /app
COPY renv.lock .
RUN CODENAME=$(. /etc/os-release && echo "$VERSION_CODENAME") \
 && export RENV_CONFIG_REPOS_OVERRIDE="https://p3m.dev/cran/__linux__/${CODENAME}/2026-11-15" \
 && R -q -e 'install.packages("renv", repos = Sys.getenv("RENV_CONFIG_REPOS_OVERRIDE"))' \
 && R -q -e 'renv::restore(lockfile = "renv.lock", library = .libPaths()[1], prompt = FALSE)'

COPY R/ R/
COPY sql/ sql/
COPY tests/ tests/
COPY README.md ./
COPY reports/data_manifest.json reports/data_manifest.json

# Keep outputs by mounting the reports directory (it must contain data_manifest.json,
# as the repository's reports/ does):
#   docker run --rm -v "$PWD/reports:/app/reports" nhanes-diabetes-mortality-survival
CMD ["sh", "-c", "set -e; \
Rscript R/download_data.R && \
Rscript R/build_database.R && \
Rscript R/analysis.R && \
Rscript tests/run_tests.R"]
