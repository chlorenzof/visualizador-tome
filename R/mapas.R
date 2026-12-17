# ==============================================================================
#  mapas.R  -  Mapas de la comuna de Tomé
#    * polígonos de campamentos del CNC (archivo GeoJSON ya filtrado para Tomé)
#    * polígonos de sitios de cada campamento (KMZ / KML en la carpeta  mapas/ )
#  El mapa se dibuja con Leaflet (JavaScript incluido en www/leaflet): no necesita paquetes de R.
# ==============================================================================

# Si el nombre del archivo contiene estas palabras, el mapa se asigna a ese campamento.
# (Agrega líneas si subes más KMZ: "palabra_en_el_archivo" = "Nombre exacto del campamento en la base")
MAPA_A_CAMPAMENTO <- c(
  "guajardo"   = "Pasaje Guajardo",
  "quichiuto"  = "Caleta Quichiuto",
  "madesal"    = "Madesal",
  "tunel"      = "El Túnel",
  "iglesia"    = "La Iglesia",
  "samaritan"  = "Samaritano",
  "pinos"      = "Los Pinos",
  "laurelia"   = "Comunidad Laurelia Arcoiris",
  "greda"      = "La Greda"
)

campamento_de_archivo <- function(f) {
  b <- norm_txt(gsub("[ ._-]", "_", basename(f)))
  for (k in names(MAPA_A_CAMPAMENTO)) if (grepl(k, b, fixed = TRUE)) return(MAPA_A_CAMPAMENTO[[k]])
  NA_character_
}

leer_kml_texto <- function(f) {
  if (grepl("\\.kmz$", f, ignore.case = TRUE)) {
    td <- tempfile("kmz_"); dir.create(td)
    on.exit(unlink(td, recursive = TRUE))
    utils::unzip(f, exdir = td)
    k <- list.files(td, pattern = "\\.kml$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
    if (!length(k)) return(NULL)
    xml2::read_xml(k[1])
  } else xml2::read_xml(f)
}

parsear_coords <- function(txt) {
  p <- strsplit(trimws(txt), "\\s+")[[1]]
  m <- do.call(rbind, lapply(strsplit(p, ","), function(z) as.numeric(z[1:2])))
  m <- m[stats::complete.cases(m), , drop = FALSE]
  colnames(m) <- c("lng", "lat")
  m
}

#' Lee un KML/KMZ y devuelve una tabla de polígonos:
#'   Campamento, Sitio, Etiqueta, Tipo, Nota (texto de los puntos "15 bodega", "13 incendio"…)
#' + list-col `coords`
leer_poligonos <- function(f, campamento = campamento_de_archivo(f)) {
  doc <- leer_kml_texto(f)
  if (is.null(doc)) return(NULL)
  xml2::xml_ns_strip(doc)
  # notas escritas en los puntos del KMZ ("2 vacia", "15 bodega", ...)
  notas <- list()
  for (p in xml2::xml_find_all(doc, ".//Placemark[.//Point]")) {
    nm <- xml2::xml_text(xml2::xml_find_first(p, "./name"))
    num <- regmatches(nm, regexpr("[0-9]+", nm))
    resto <- trimws(gsub("[0-9]+", "", nm))
    if (length(num) && nzchar(resto)) notas[[as.character(as.integer(num))]] <- resto
  }
  pms <- xml2::xml_find_all(doc, ".//Placemark[.//Polygon]")
  if (!length(pms)) return(NULL)
  res <- lapply(pms, function(p) {
    nm <- xml2::xml_text(xml2::xml_find_first(p, "./name"))
    co <- xml2::xml_text(xml2::xml_find_first(p, ".//Polygon//outerBoundaryIs//coordinates"))
    if (is.na(co)) return(NULL)
    m <- parsear_coords(co)
    if (nrow(m) < 3) return(NULL)
    limpio <- trimws(gsub("(?i)\\b(pol|poligono|polígono|sitio)\\b", "", nm, perl = TRUE))
    num <- regmatches(limpio, regexpr("[0-9]+", limpio))
    sitio <- if (length(num)) as.character(as.integer(num)) else NA_character_
    nota <- trimws(gsub("[0-9]+", "", limpio))
    if (!nzchar(nota) && !is.na(sitio) && !is.null(notas[[sitio]])) nota <- notas[[sitio]]
    list(meta = data.frame(Campamento = campamento, Sitio = sitio,
                           Etiqueta = if (is.na(sitio)) nm else paste0("Sitio ", sitio),
                           Nota = if (nzchar(nota)) nota else NA_character_,
                           Nombre_KML = nm, stringsAsFactors = FALSE),
         coords = m)
  })
  res <- Filter(Negate(is.null), res)
  if (!length(res)) return(NULL)
  meta <- do.call(rbind, lapply(res, `[[`, "meta"))
  meta$coords <- lapply(res, `[[`, "coords")
  meta
}

cargar_mapas <- function(dir_mapas) {
  fs <- list.files(dir_mapas, pattern = "\\.(kmz|kml)$", full.names = TRUE, ignore.case = TRUE)
  if (!length(fs)) return(NULL)
  l <- lapply(fs, function(f) tryCatch(leer_poligonos(f), error = function(e) {
    warning("No pude leer ", basename(f), ": ", conditionMessage(e)); NULL }))
  l <- Filter(Negate(is.null), l)
  if (!length(l)) return(NULL)
  out <- do.call(rbind, l)
  out$lat_c <- vapply(out$coords, function(m) mean(m[, "lat"]), numeric(1))
  out$lng_c <- vapply(out$coords, function(m) mean(m[, "lng"]), numeric(1))
  out
}

#' Polígonos de los campamentos del CNC (GeoJSON de Tomé). Devuelve tabla con props + anillos.
cargar_cnc <- function(dir_mapas) {
  f <- list.files(dir_mapas, pattern = "^CNC.*\\.geojson$", full.names = TRUE, ignore.case = TRUE)
  if (!length(f)) return(NULL)
  g <- jsonlite::fromJSON(f[1], simplifyVector = FALSE)
  filas <- lapply(g$features, function(ft) {
    p <- ft$properties; chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
    ring <- ft$geometry$coordinates[[1]]
    m <- do.call(rbind, lapply(ring, function(z) c(lng = z[[1]], lat = z[[2]])))
    d <- data.frame(Folio = chr(p$FOLIO), Nombre_CNC = chr(p$NOM), stringsAsFactors = FALSE)
    d$coords <- list(m); d
  })
  do.call(rbind, filas)
}
