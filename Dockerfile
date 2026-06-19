FROM rocker/geospatial:4.4.2

# Additional system dependencies not already in rocker/geospatial
# (spatial libs, curl, ssl, xml2, fontconfig, etc. are pre-installed in the base image)
RUN apt-get update -y && apt-get install -y \
    pandoc cmake python3-pip python3-venv \
    chromium chromium-driver \
    libglu1-mesa-dev libgl1-mesa-dev libx11-dev \
    && rm -rf /var/lib/apt/lists/*

# Point R at Posit Package Manager for pre-built Linux binaries (Ubuntu 24.04 / Noble).
# This avoids compiling from source and cuts install time dramatically.
RUN echo 'options(repos = c(CRAN = "https://packagemanager.posit.co/cran/__linux__/noble/latest"), Ncpus = 4L)' \
    >> /usr/local/lib/R/etc/Rprofile.site

# Python virtualenv for plotly / kaleido (SVG export)
RUN python3 -m venv /opt/venv
ENV PATH="/opt/venv/bin:$PATH"
RUN pip install --no-cache-dir plotly kaleido==0.2.1

# pak: fast parallel installer that skips already-installed packages
RUN R -e 'install.packages("pak")'

# CRAN packages required by the Shiny app (ui.R / server.R)
RUN R -e 'pak::pkg_install(c( \
  "leesulab/arcMS@feature/individual-spectra", \
  "reticulate", \
  "bs4Dash", \
  "shinyjs", \
  "shinythemes", \
  "shinydashboard", \
  "shinyjqui", \
  "shinycssloaders", \
  "shinyWidgets", \
  "shinyFiles", \
  "jsTreeR", \
  "DT", \
  "plotly", \
  "data.table", \
  "sortable", \
  "dtplyr", \
  "tidytable", \
  "future", \
  "future.apply", \
  "progressr", \
  "arrow", \
  "checkmate", \
  "eulerr", \
  "factoextra", \
  "UpSetR", \
  "RColorBrewer", \
  "Morpho", \
  "ggpubr", \
  "statmod", \
  "spsComps", \
  "httr", \
  "jsonlite", \
  "zip", \
  "magrittr" \
))'

# Bioconductor packages
RUN R -e 'pak::pkg_install(c("bioc::limma", "bioc::Rdisop", "bioc::rhdf5"))'

# Copy package source and install msmarkr (also installs its DESCRIPTION dependencies)
COPY . /tmp/package-source
WORKDIR /tmp/package-source
RUN R -e 'pak::local_install(ask = FALSE)'

EXPOSE 3838

CMD ["R", "-e", "msmarkr::run_markertable_app(host='0.0.0.0', port=3838)"]
