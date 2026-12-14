# syntax=docker/dockerfile:1

# =============================================================================
# Application R Shiny - StudyPulse Analytics (Groupe 13)
# Image de base : rocker/shiny, qui fournit R, Shiny Server et Pandoc.
# =============================================================================
FROM rocker/shiny:4.4.1

LABEL maintainer="Groupe 13 - CI1"

ENV DEBIAN_FRONTEND=noninteractive \
    TZ=Europe/Paris \
    LANG=C.UTF-8 \
    LC_ALL=C.UTF-8 \
    HOME=/home/shiny

# --- 1. Bibliothèques système ------------------------------------------------
# - compilation : build-essential, gfortran, pkg-config, cmake
# - MySQL/MariaDB : libmariadb-dev (compilation), libmysqlclient21 (runtime
#   du binaire RMariaDB installé depuis Posit Package Manager)
# - paquets R : libssl-dev, libcurl4-openssl-dev, libxml2-dev, libicu-dev,
#   libnlopt-dev, libpng-dev, libjpeg-dev, libtiff-dev, freetype, fontconfig
# - rapports : pandoc, LaTeX (HTML et PDF via R Markdown)
RUN apt-get update && apt-get install -y --no-install-recommends \
      build-essential \
      gfortran \
      pkg-config \
      cmake \
      libmariadb-dev \
      libmysqlclient21 \
      libssl-dev \
      libcurl4-openssl-dev \
      libxml2-dev \
      libicu-dev \
      libpcre2-dev \
      libbz2-dev \
      liblzma-dev \
      zlib1g-dev \
      libnlopt-dev \
      libpng-dev \
      libjpeg-dev \
      libtiff-dev \
      libfreetype6-dev \
      libfontconfig1-dev \
      pandoc \
      latexmk \
      texlive-latex-base \
      texlive-fonts-recommended \
      texlive-latex-recommended \
      texlive-latex-extra \
      texlive-lang-french \
      lmodern \
      ca-certificates \
    && rm -rf /var/lib/apt/lists/*

# --- 2. Packages R -----------------------------------------------------------
# install2.r est fourni par l'image rocker. --skipinstalled évite de réinstaller
# shiny et rmarkdown déjà présents dans l'image de base.
RUN install2.r --error --skipinstalled -n 4 \
      shiny \
      bslib \
      DBI \
      RMariaDB \
      dplyr \
      tidyr \
      ggplot2 \
      plotly \
      DT \
      rstatix \
      broom \
      rmarkdown \
      knitr \
      base64enc

# --- 3. Application ----------------------------------------------------------
# Supprime les applications d'exemple de l'image et installe l'application à la
# racine de Shiny Server (accessible sur http://localhost:3838/).
RUN rm -rf /srv/shiny-server/* \
    && mkdir -p /var/log/shiny-server \
    && chown -R shiny:shiny /srv/shiny-server /var/log/shiny-server

COPY --chown=shiny:shiny code_source/ /srv/shiny-server/

# --- 4. Entrée du conteneur --------------------------------------------------
COPY entrypoint.sh /usr/local/bin/entrypoint.sh
RUN chmod +x /usr/local/bin/entrypoint.sh

WORKDIR /srv/shiny-server
EXPOSE 3838

ENTRYPOINT ["/usr/local/bin/entrypoint.sh"]
CMD ["/init"]
