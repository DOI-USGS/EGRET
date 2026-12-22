ARG INTERNAL_GITLAB_REPO

FROM ${INTERNAL_GITLAB_REPO}/ctek/docker/r-lang/r-base:4.6

# Necessary R libraries
RUN apt-get update -qq && apt-get -y --no-install-recommends install \
  qpdf \
  r-cran-rmarkdown \
  r-cran-knitr \
  r-cran-devtools \
  r-cran-here \
  r-cran-tidyverse \
  r-cran-dataretrieval \
  r-cran-survival \
  r-cran-fields \
  r-cran-foreach \
  r-cran-truncnorm \
  r-cran-extrafont \
  r-cran-egretci \
  r-cran-rkt \
  r-cran-pkgdown \
  r-cran-doparallel \
  r-cran-png \
  r-cran-connectapi \
  r-cran-zyp \
  r-cran-covr \
  r-cran-zoo \
  r-cran-data.table \
  r-cran-rsconnect \
  r-cran-arrow \
  r-cran-dbplyr \
  && apt-get install -y pandoc \
  && rm -rf /var/lib/apt/lists/*

# Run as an unprivileged user instead of root.
RUN groupadd ci \
  && useradd --gid ci --create-home --shell /bin/bash ci

USER ci
WORKDIR /home/ci



