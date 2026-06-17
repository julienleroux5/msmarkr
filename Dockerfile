FROM rocker/geospatial:4.4.2

# Install system dependencies
RUN apt-get update -y && apt-get install -y \
    make pandoc cmake libicu-dev libfreetype6-dev libglu1-mesa-dev texlive \
    libpng-dev libgl1-mesa-dev zlib1g-dev libcurl4-openssl-dev libssl-dev \
    libx11-dev git libfontconfig1-dev libfribidi-dev libharfbuzz-dev \
    libjpeg-dev libtiff-dev libwebp-dev libxml2-dev python3 \
    libgdal-dev gdal-bin libgeos-dev libproj-dev libsqlite3-dev \
    libudunits2-dev python3 python3-pip python3-venv chromium chromium-driver \
    && rm -rf /var/lib/apt/lists/*

# Configure R environment
RUN mkdir -p /usr/local/lib/R/etc/ /usr/lib/R/etc/
RUN echo "options(renv.config.pak.enabled = FALSE, repos = c(CRAN = 'https://cran.rstudio.com/'), download.file.method = 'libcurl', Ncpus = 4)" | tee /usr/local/lib/R/etc/Rprofile.site | tee /usr/lib/R/etc/Rprofile.site

# Install R package dependencies
RUN R -e 'install.packages("remotes")'
RUN R -e 'remotes::install_version("renv", version = "1.1.7")'

# Set up Python environment for plotly
RUN python3 -m venv /opt/venv
ENV PATH="/opt/venv/bin:$PATH"
RUN pip install --no-cache-dir plotly kaleido==0.2.1

# Copy package source and install using renv for reproducibility
COPY . /tmp/package-source
WORKDIR /tmp/package-source
RUN R -e 'renv::restore()' || R -e 'devtools::install(".", dependencies = TRUE)'

# Set up working directory and copy app files
WORKDIR /srv/shiny-server/
COPY inst/shiny-app/ /srv/shiny-server/

# Expose Shiny port
EXPOSE 3838

# Run the app using the installed package
CMD R -e 'msmarkr::run_markertable_app(host="0.0.0.0", port=3838)'
