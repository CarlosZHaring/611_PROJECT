FROM r-base:4.6.2

RUN apt-get update && apt-get install -y --no-install-recommends \
    cmake \
    libcurl4-openssl-dev \
    libuv1-dev \
    libxml2-dev \
    libssl-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libicu-dev \
    libpng-dev \
    libtiff-dev \
    libjpeg-dev \
    pandoc \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e "install.packages(c('tidyverse', 'scales', 'ggpubr', 'rmarkdown'), repos='https://cloud.r-project.org')"
WORKDIR /projects
