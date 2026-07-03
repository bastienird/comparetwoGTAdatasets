FROM rocker/r-ver:4.2.3

RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev libssl-dev libxml2-dev \
    libfontconfig1-dev libharfbuzz-dev libfribidi-dev \
    libfreetype6-dev libpng-dev libjpeg-dev libtiff5-dev \
    libicu-dev libgit2-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /root/comparetwoGTAdatasets

ENV RENV_PATHS_ROOT=/root/.cache/R/renv
ENV RENV_PATHS_CACHE=/root/.cache/R/renv

RUN mkdir -p ${RENV_PATHS_ROOT}

COPY renv.lock ./
COPY renv/activate.R renv/
COPY renv/settings.json renv/

RUN Rscript -e "install.packages('remotes', repos='https://cloud.r-project.org'); \
                remotes::install_version('jsonlite', version = '1.9.1', upgrade = 'never', repos = 'https://cran.r-project.org')"

RUN Rscript -e "remotes::install_version('renv', version = jsonlite::fromJSON('renv.lock')\$Packages[['renv']]\$Version, repos = 'https://cran.r-project.org')"

RUN Rscript -e "source('renv/activate.R'); renv::restore(prompt = FALSE)"

COPY R ./R
COPY app.R ./app.R

EXPOSE 3838

CMD ["Rscript", "-e", "source('/root/comparetwoGTAdatasets/renv/activate.R'); cat('START\\n'); shiny::runApp('/root/comparetwoGTAdatasets', host='0.0.0.0', port=3838, launch.browser=FALSE)"]