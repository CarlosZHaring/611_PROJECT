FROM --platform=linux/amd64 rocker/verse

RUN Rscript -e "install.packages(c('tidyverse', 'scales', 'ggpubr', 'rmarkdown'), repos='https://cloud.r-project.org')"
WORKDIR /projects
