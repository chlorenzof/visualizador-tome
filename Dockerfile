# Imagen para publicar el visualizador en línea. Los DATOS no van dentro de la imagen: se montan en /data.
FROM rocker/r-ver:4.4.2

RUN apt-get update && apt-get install -y --no-install-recommends \
      libxml2 libcurl4-openssl-dev libssl-dev && rm -rf /var/lib/apt/lists/*
RUN R -q -e 'install.packages(c("shiny","bslib","DT","plotly","openxlsx","readxl","dplyr","tidyr","xml2","jsonlite","htmltools","later"))'

WORKDIR /app
COPY . /app

ENV TOME_DATA_DIR=/data \
    TOME_REQUIRE_PASSWORD=1 \
    PORT=3838
VOLUME /data
EXPOSE 3838

# TOME_PASSWORD (y opcionalmente TOME_USER) se entregan al ejecutar el contenedor; sin clave la app no arranca.
CMD ["R", "-q", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '3838')))"]
