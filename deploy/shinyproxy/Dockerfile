# syntax=docker/dockerfile:1
# Living SEB Shiny app for the DPG ShinyProxy server.
# Build from the repository root (see deploy/shinyproxy/README.md):
#   docker build -f deploy/shinyproxy/Dockerfile -t livingsebapp:0.3.1 .
# The image contains the app code only: at start-up the app downloads the
# current data from GitHub, as on shinyapps.io, so monthly data updates need no
# rebuild. Code changes need a new image.

ARG R_VERSION=4.5.1
FROM rocker/r-ver:${R_VERSION}

ARG CRAN_BASE_DATE=2025-08-22
ARG CRAN_MASEM_DATE=2026-11-20

# pandoc renders the downloadable HTML reports (rmarkdown/bookdown).
RUN /rocker_scripts/install_pandoc.sh

COPY deploy/shinyproxy/install_packages.R /tmp/install_packages.R
RUN CRAN_BASE_DATE=${CRAN_BASE_DATE} CRAN_MASEM_DATE=${CRAN_MASEM_DATE} \
    Rscript /tmp/install_packages.R && rm /tmp/install_packages.R

# ShinyProxy starts one container per user session; run it as a non-root user.
RUN groupadd --system shiny && useradd --system --gid shiny --create-home shiny
COPY --chown=shiny:shiny app/ /srv/livingseb/
USER shiny
WORKDIR /srv/livingseb

EXPOSE 3838
CMD ["R", "--no-save", "--quiet", "-e", "shiny::runApp('/srv/livingseb', host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
