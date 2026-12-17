# ==============================================================================
#  asistencia.R  -  Listados de asistencia: lectura del Excel, cruce con la base,
#                   listado imprimible (HTML / Excel) y plantilla para la IA
# ==============================================================================

PROMPT_IA <- paste(
"Te adjunto la FOTO/ESCANEO de un listado de asistencia firmado a mano (reunión de campamentos).",
"Necesito que lo conviertas a una tabla Excel con EXACTAMENTE este formato:",
"",
"HOJA 'Reunion' (dos columnas: Campo | Valor), con las filas:",
"  Actividad | (texto de la actividad que figura arriba del listado)",
"  Fecha | (formato AAAA-MM-DD, ej. 2026-12-09)",
"  Lugar | (lugar)",
"  Hora | (hora de inicio, ej. 18:30)",
"  Tipo | Asamblea / Reunión informativa / Taller / Reunión de directiva / Otra",
"",
"HOJA 'Asistentes' con estas columnas, en este orden y con estos nombres:",
"  N° | NOMBRE | RUT | TELÉFONO | CAMPAMENTO | ASISTIÓ | OBSERVACIÓN",
"",
"Reglas:",
"1. Una fila por cada persona del listado, en el mismo orden del papel.",
"2. ASISTIÓ = 'Sí' si hay una firma o marca en la columna FIRMA de esa fila; 'No' si la firma está vacía.",
"3. Si hay personas escritas a mano al final (o en filas en blanco) que NO venían impresas, agrégalas",
"   también con ASISTIÓ = 'Sí' y OBSERVACIÓN = 'Agregado a mano'.",
"4. RUT: cópialo tal cual lo ves (con guion y dígito verificador, ej. 12345678-9). No lo inventes.",
"   Si no se lee bien, déjalo como se alcance a leer y escribe 'RUT dudoso' en OBSERVACIÓN.",
"5. TELÉFONO: solo números. Si no se lee, déjalo vacío. NUNCA inventes datos.",
"6. Si una firma o texto es ilegible o dudosa, escribe el motivo en OBSERVACIÓN (ej. 'firma dudosa').",
"7. No agregues columnas ni cambies los encabezados. Entrégame el archivo .xlsx listo para descargar.",
sep = "\n")

# ---- Lectura del Excel de asistencia ---------------------------------------------
.mapa_cols <- list(
  n = c("n", "n°", "no", "nº", "num", "numero"),
  nombre = c("nombre", "nombres", "nombre completo", "apellidos y nombres", "nombre y apellido"),
  run = c("rut", "run", "rut/run", "documento", "cedula"),
  telefono = c("telefono", "tel", "fono", "celular", "telefono contacto"),
  campamento = c("campamento", "camp", "comite", "sector"),
  asistio = c("asistio", "asiste", "asistencia", "presente", "firma", "firmo"),
  observacion = c("observacion", "observaciones", "obs", "nota", "notas")
)

.leer_hoja_cruda <- function(path, hoja) {
  x <- suppressMessages(readxl::read_excel(path, sheet = hoja, col_names = FALSE, col_types = "text",
                                           .name_repair = "minimal"))
  as.data.frame(x, stringsAsFactors = FALSE)
}

.es_si <- function(x) {
  v <- norm_txt(x)
  v %in% c("si", "s", "x", "1", "v", "ok", "firmo", "presente", "asistio", "true", "verdadero", "yes", "y", "✓", "✔")
}

#' Lee un Excel de asistencia (formato de la plantilla o similar al listado impreso).
#' Devuelve list(reunion = list(Actividad, Fecha, Lugar, Hora, Tipo), asistentes = data.frame)
leer_asistencia_excel <- function(path) {
  hojas <- readxl::excel_sheets(path)
  hn <- norm_txt(hojas)
  reunion <- list(Actividad = NA_character_, Fecha = NA_character_, Lugar = NA_character_,
                  Hora = NA_character_, Tipo = NA_character_)

  # ---- hoja con la tabla de personas
  cand <- hojas[hn %in% c("asistentes", "asistencia", "listado", "lista")]
  if (!length(cand)) cand <- hojas
  tabla <- NULL; hoja_tabla <- NULL
  for (h in cand) {
    x <- .leer_hoja_cruda(path, h)
    if (!nrow(x)) next
    filas_cab <- which(vapply(seq_len(min(nrow(x), 40)), function(i) {
      v <- norm_txt(unlist(x[i, ], use.names = FALSE))
      any(v %in% .mapa_cols$nombre) && any(v %in% .mapa_cols$run)
    }, logical(1)))
    if (length(filas_cab)) { tabla <- x; hoja_tabla <- h; fila_cab <- filas_cab[1]; break }
  }
  if (is.null(tabla)) stop("No encontré una tabla con columnas NOMBRE y RUT (o RUN) en el archivo.")

  cab <- norm_txt(unlist(tabla[fila_cab, ], use.names = FALSE))
  cuerpo <- tabla[-seq_len(fila_cab), , drop = FALSE]
  get_col <- function(clave) {
    j <- which(cab %in% .mapa_cols[[clave]])
    if (length(j)) cuerpo[[j[1]]] else rep(NA_character_, nrow(cuerpo))
  }
  tiene_asistio <- any(cab %in% .mapa_cols$asistio)
  asist <- data.frame(
    N = get_col("n"), Nombre = vacio_a_na(get_col("nombre")), RUN = vacio_a_na(get_col("run")),
    Telefono = vacio_a_na(get_col("telefono")), Campamento = vacio_a_na(get_col("campamento")),
    Asistio_raw = vacio_a_na(get_col("asistio")), Observacion = vacio_a_na(get_col("observacion")),
    stringsAsFactors = FALSE)
  asist <- asist[!is.na(asist$Nombre) | !is.na(asist$RUN), , drop = FALSE]
  asist$Asistio <- if (tiene_asistio) ifelse(.es_si(asist$Asistio_raw), "Sí", "No") else "Sí"
  asist$Telefono <- norm_tel(asist$Telefono)
  asist$tiene_col_asistio <- tiene_asistio

  # ---- datos de la reunión: hoja "Reunion" o bloque superior de la hoja de la tabla
  buscar_campos <- function(x) {
    for (i in seq_len(nrow(x))) for (j in seq_len(ncol(x))) {
      lab <- sub("\\s*:\\s*$", "", norm_txt(x[i, j]))
      campo <- switch(lab, "actividad" = "Actividad", "fecha" = "Fecha", "lugar" = "Lugar",
                      "hora" = "Hora", "hora inicio" = "Hora", "hora de inicio" = "Hora", "tipo" = "Tipo", NULL)
      if (is.null(campo) || !is.na(reunion[[campo]])) next
      resto <- unlist(x[i, (j + 1):max(j + 1, ncol(x))], use.names = FALSE)
      resto <- resto[!is.na(resto) & nzchar(trimws(resto))]
      if (length(resto)) reunion[[campo]] <<- trimws(resto[1])
    }
  }
  hr <- hojas[hn %in% c("reunion", "reunión", "datos", "datos reunion", "encabezado")]
  for (h in hr) buscar_campos(.leer_hoja_cruda(path, h))
  if (fila_cab > 1) buscar_campos(tabla[seq_len(fila_cab - 1), , drop = FALSE])
  reunion$Fecha <- parse_fecha(reunion$Fecha)
  h <- reunion$Hora
  if (!is.na(h) && grepl("^0?\\.[0-9]+$|^[0-9]\\.[0-9]+$", h)) {            # fracción de día de Excel
    mins <- round(as.numeric(h) * 24 * 60); reunion$Hora <- sprintf("%02d:%02d", mins %/% 60, mins %% 60)
  }
  list(reunion = reunion, asistentes = asist, hoja = hoja_tabla)
}

# ---- Cruce con la base ---------------------------------------------------------------
#' Busca a cada asistente en Familias: 1) RUN, 2) RUN sin dígito verificador, 3) nombre
cruzar_asistentes <- function(asist, fam) {
  n <- nrow(asist)
  asist$ID_Jefe_Hogar <- NA_character_; asist$Coincidencia <- "Sin coincidencia"
  if (!n) return(asist)
  ra <- norm_run(asist$RUN)
  base_run <- fam$RUN_norm
  i <- match(ra, base_run)
  i[is.na(ra)] <- NA_integer_            # match() empareja NA con NA: se evita
  asist$Coincidencia[!is.na(i)] <- "RUN"
  # asistente sin DV  o  base sin DV
  pend <- which(is.na(i) & !is.na(ra))
  for (k in pend) {
    r <- ra[k]
    j <- which(!is.na(base_run) & (substr(base_run, 1, nchar(base_run) - 1) == r | base_run == substr(r, 1, nchar(r) - 1)))
    if (length(j) == 1) { i[k] <- j; asist$Coincidencia[k] <- "RUN (sin/otro DV)" }
  }
  # por nombre
  pend <- which(is.na(i) & !is.na(asist$Nombre))
  ck_base <- clave_nombre(fam$Nombre)
  ck_asist <- clave_nombre(asist$Nombre)
  for (k in pend) {
    # no se cruza por nombre cuando es genérico ("NN") o tiene una sola palabra
    if (is.na(ck_asist[k]) || ck_asist[k] %in% c("nn", "n n") || lengths(strsplit(ck_asist[k], " ")) < 2) next
    j <- which(ck_base == ck_asist[k])
    if (length(j) == 1) { i[k] <- j; asist$Coincidencia[k] <- "Nombre" }
  }
  asist$ID_Jefe_Hogar <- fam$ID_Jefe_Hogar[i]
  asist$Nombre_Base <- fam$Nombre[i]
  asist$Campamento_Base <- fam$Campamento[i]
  asist$Tel_Base <- fam$Tel_Principal[i]
  asist$RUN_Base <- fam$RUN_fmt[i]
  # duplicados (la misma familia dos veces en el listado)
  dup <- !is.na(asist$ID_Jefe_Hogar) & duplicated(asist$ID_Jefe_Hogar)
  asist$Coincidencia[dup] <- "Repetido en el listado"
  asist
}

# ---- Listado imprimible --------------------------------------------------------------
#' Construye la tabla del listado (N°, NOMBRE, RUT, TELÉFONO, CAMPAMENTO) con filas en blanco al final
armar_listado <- function(fam_sub, orden = c("apellido", "campamento"), n_extra = 15) {
  orden <- match.arg(orden)
  f <- fam_sub
  f$ord_nombre <- norm_txt(f$Nombre_AP)
  f <- if (orden == "apellido") f[order(f$ord_nombre), ] else f[order(f$Campamento_f, f$ord_nombre), ]
  out <- data.frame(
    N = seq_len(nrow(f)),
    NOMBRE = f$Nombre_AP,
    RUT = ifelse(is.na(f$RUN_norm), "", paste0(substr(f$RUN_norm, 1, nchar(f$RUN_norm) - 1), "-", substr(f$RUN_norm, nchar(f$RUN_norm), nchar(f$RUN_norm)))),
    TELEFONO = ifelse(is.na(f$Tel_Principal), "", f$Tel_Principal),
    CAMPAMENTO = ifelse(is.na(f$Campamento), "", f$Campamento),
    stringsAsFactors = FALSE)
  if (n_extra > 0) {
    ex <- data.frame(N = nrow(out) + seq_len(n_extra), NOMBRE = "", RUT = "", TELEFONO = "", CAMPAMENTO = "",
                     stringsAsFactors = FALSE)
    out <- rbind(out, ex)
  }
  out
}

html_listado <- function(listado, reunion, titulo = "LISTADO DE ASISTENCIA", n_convocados = NA) {
  e <- htmltools::htmlEscape
  filas <- paste0(
    "<tr><td class='c'>", listado$N, "</td><td>", e(listado$NOMBRE), "</td><td class='c'>", e(listado$RUT),
    "</td><td class='c'>", e(listado$TELEFONO), "</td><td>", e(listado$CAMPAMENTO), "</td><td class='firma'></td></tr>",
    collapse = "\n")
  paste0(
"<!DOCTYPE html><html lang='es'><head><meta charset='utf-8'><title>", e(titulo), "</title><style>
@page { size: A4 portrait; margin: 12mm 10mm 14mm 10mm; }
* { box-sizing: border-box; }
body { font-family: Arial, Helvetica, sans-serif; font-size: 10.5pt; color: #000; }
h1 { text-align: center; font-size: 16pt; margin: 0 0 8px 0; letter-spacing: 1px; }
table { width: 100%; border-collapse: collapse; }
.cab td { border: 1px solid #000; padding: 4px 6px; vertical-align: top; }
.cab td.l { background: #eee; font-weight: bold; width: 14%; white-space: nowrap; }
.lista { margin-top: 8px; }
.lista th { background: #d9d9d9; border: 1px solid #000; padding: 5px 4px; font-size: 10pt; }
.lista td { border: 1px solid #000; padding: 0 5px; height: 9.2mm; font-size: 10pt; }
.lista td.c { text-align: center; white-space: nowrap; }
.lista td.firma { width: 26%; }
.lista thead { display: table-header-group; }
.lista tr { page-break-inside: avoid; }
.pie { margin-top: 6px; font-size: 9pt; color: #444; }
@media print { .noprint { display: none; } }
.noprint { background: #fff3cd; border: 1px solid #e0c36a; padding: 8px 12px; margin-bottom: 10px; font-size: 10pt; }
</style></head><body>
<div class='noprint'>Para imprimir: <b>Ctrl + P</b> &rarr; Destino: Imprimir o &laquo;Guardar como PDF&raquo; &rarr; Tamaño A4, márgenes predeterminados, activar &laquo;Gráficos de fondo&raquo;.</div>
<h1>", e(titulo), "</h1>
<table class='cab'>
<tr><td class='l'>ACTIVIDAD :</td><td colspan='5'>", e(reunion$Actividad %||% ""), "</td></tr>
<tr><td class='l'>FECHA :</td><td>", e(reunion$FechaLarga %||% ""), "</td><td class='l'>LUGAR :</td><td>", e(reunion$Lugar %||% ""),
"</td><td class='l'>HORA INICIO:</td><td>", e(reunion$Hora %||% ""), "</td></tr>
</table>
<table class='lista'><thead><tr><th style='width:5%'>N°</th><th>NOMBRE</th><th style='width:13%'>RUT</th><th style='width:12%'>TELÉFONO</th><th style='width:15%'>CAMPAMENTO</th><th>FIRMA</th></tr></thead>
<tbody>", filas, "</tbody></table>
<div class='pie'>Familias convocadas: ", n_convocados, " &nbsp;|&nbsp; Generado ", format(Sys.time(), "%d-%m-%Y %H:%M"), " con el Visualizador Proyecto Hijuelas</div>
</body></html>")
}

excel_listado <- function(file, listado, reunion, titulo = "LISTADO DE ASISTENCIA") {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Listado", gridLines = FALSE)
  est_t <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", halign = "center")
  est_l <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#EEEEEE", border = "TopBottomLeftRight")
  est_v <- openxlsx::createStyle(border = "TopBottomLeftRight", wrapText = TRUE, valign = "center")
  est_h <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "TopBottomLeftRight", halign = "center")
  est_c <- openxlsx::createStyle(border = "TopBottomLeftRight", halign = "center", valign = "center")
  est_n <- openxlsx::createStyle(border = "TopBottomLeftRight", valign = "center")
  openxlsx::writeData(wb, "Listado", titulo, startCol = 1, startRow = 1)
  openxlsx::mergeCells(wb, "Listado", cols = 1:6, rows = 1); openxlsx::addStyle(wb, "Listado", est_t, 1, 1)
  openxlsx::writeData(wb, "Listado", "ACTIVIDAD :", startCol = 1, startRow = 3)
  openxlsx::writeData(wb, "Listado", reunion$Actividad %||% "", startCol = 2, startRow = 3)
  openxlsx::mergeCells(wb, "Listado", cols = 2:6, rows = 3)
  openxlsx::writeData(wb, "Listado", as.data.frame(t(c("FECHA :", reunion$FechaLarga %||% "", "LUGAR :", reunion$Lugar %||% "",
                                                       "HORA INICIO:", reunion$Hora %||% ""))), startCol = 1, startRow = 4, colNames = FALSE)
  openxlsx::addStyle(wb, "Listado", est_l, rows = c(3, 4, 4, 4), cols = c(1, 1, 3, 5), gridExpand = FALSE, stack = TRUE)
  openxlsx::addStyle(wb, "Listado", est_v, rows = c(3, 4, 4, 4), cols = c(2, 2, 4, 6), gridExpand = FALSE, stack = TRUE)
  cab <- c("N°", "NOMBRE", "RUT", "TELÉFONO", "CAMPAMENTO", "FIRMA")
  openxlsx::writeData(wb, "Listado", as.data.frame(t(cab)), startCol = 1, startRow = 6, colNames = FALSE)
  openxlsx::addStyle(wb, "Listado", est_h, rows = 6, cols = 1:6, gridExpand = TRUE)
  datos <- data.frame(listado$N, listado$NOMBRE, listado$RUT, listado$TELEFONO, listado$CAMPAMENTO, "", stringsAsFactors = FALSE)
  openxlsx::writeData(wb, "Listado", datos, startCol = 1, startRow = 7, colNames = FALSE)
  r <- 7:(6 + nrow(datos))
  openxlsx::addStyle(wb, "Listado", est_c, rows = r, cols = c(1, 3, 4), gridExpand = TRUE)
  openxlsx::addStyle(wb, "Listado", est_n, rows = r, cols = c(2, 5, 6), gridExpand = TRUE)
  openxlsx::setRowHeights(wb, "Listado", rows = r, heights = 26)
  openxlsx::setColWidths(wb, "Listado", cols = 1:6, widths = c(6, 38, 14, 13, 18, 28))
  try(openxlsx::pageSetup(wb, "Listado", orientation = "portrait", paperSize = 9, fitToWidth = TRUE, fitToHeight = FALSE,
                          left = 0.4, right = 0.4, top = 0.5, bottom = 0.6, printTitleRows = 6), silent = TRUE)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}

#' Plantilla Excel para cargar asistencia (hojas Reunion + Asistentes), con lista desplegable Sí/No
excel_plantilla <- function(file, listado, reunion) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Reunion"); openxlsx::addWorksheet(wb, "Asistentes")
  est_h <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#1F4E79", textDecoration = "bold")
  r <- data.frame(Campo = c("Actividad", "Fecha", "Lugar", "Hora", "Tipo"),
                  Valor = c(reunion$Actividad %||% "", reunion$Fecha %||% "", reunion$Lugar %||% "",
                            reunion$Hora %||% "", reunion$Tipo %||% "Asamblea"), stringsAsFactors = FALSE)
  openxlsx::writeData(wb, "Reunion", r, headerStyle = est_h)
  openxlsx::setColWidths(wb, "Reunion", cols = 1:2, widths = c(14, 90))
  a <- data.frame("N°" = listado$N, NOMBRE = listado$NOMBRE, RUT = listado$RUT, "TELÉFONO" = listado$TELEFONO,
                  CAMPAMENTO = listado$CAMPAMENTO, "ASISTIÓ" = "", "OBSERVACIÓN" = "",
                  check.names = FALSE, stringsAsFactors = FALSE)
  openxlsx::writeData(wb, "Asistentes", a, headerStyle = est_h)
  openxlsx::setColWidths(wb, "Asistentes", cols = 1:7, widths = c(6, 38, 14, 13, 18, 10, 30))
  openxlsx::freezePane(wb, "Asistentes", firstRow = TRUE)
  openxlsx::dataValidation(wb, "Asistentes", cols = 6, rows = 2:(nrow(a) + 1), type = "list", value = '"Sí,No"')
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}
