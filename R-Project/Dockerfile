FROM rocker/shiny:4.4.1

## System deps (pandoc is included; add latex if PDF needed)
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /srv/shiny-server/app
COPY . /srv/shiny-server/app

RUN R -e "source('requirements.R')"

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]


