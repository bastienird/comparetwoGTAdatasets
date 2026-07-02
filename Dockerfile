FROM rocker/r-ver:4.2.2

RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfreetype6-dev \
    libpng-dev \
    libjpeg-dev \
    libtiff5-dev \
    libicu-dev \
    libgit2-dev \
    && rm -rf /var/lib/apt/lists/*
    
COPY renv.lock .
COPY renv/activate.R renv/activate.R
COPY renv/settings.json renv/settings.json

RUN Rscript -e "install.packages('renv', repos='https://cloud.r-project.org')"

RUN Rscript -e "renv::restore(prompt = FALSE)"

COPY . .

EXPOSE 3838

CMD ["Rscript", "-e", "shiny::runApp('/app', host='0.0.0.0', port=3838)"]