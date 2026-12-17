# ==============================================================================
#  datos.R  -  Lectura / escritura de la base de datos (Excel) y reglas de negocio
#              VISUALIZADOR COMUNA DE TOMÉ  (proyectos Zafarrancho y Caleta Quichiuto)
#
#  La base maestra es "Base_Datos_Tome.xlsx". La app:
#    * lee las hojas con readxl
#    * escribe SOLO las celdas modificadas con openxlsx (el resto del libro se conserva)
#    * antes de cada escritura hace un respaldo automático
#    * agrega 4 hojas propias: Reuniones, Asistencia, Registros, Historial_App
# ==============================================================================

HOJAS_APP <- list(
  Reuniones = c("ID_Reunion", "Fecha", "Hora", "Lugar", "Tipo", "Actividad", "Campamentos_Convocados",
                "Estado_Asistencia", "Acta_Resumen", "Acuerdos", "Creada"),
  Asistencia = c("ID_Reunion", "ID_Jefe_Hogar", "RUN", "Nombre", "Campamento", "Telefono", "Asistio",
                 "Origen_Dato", "Coincidencia", "Observacion"),
  Registros = c("ID_Registro", "Fecha", "Tipo", "Campamento", "ID_Jefe_Hogar", "Titulo", "Detalle",
                "Responsable", "Estado", "Adjunto", "Creado", "Modificado"),
  Historial_App = c("Fecha_Hora", "Usuario", "ID_Jefe_Hogar", "Nombre", "Campo", "Valor_Anterior",
                    "Valor_Nuevo", "Motivo")
)

# Campos de Familias que la app permite editar (Nodo_Final y Cupo_Final los calcula la app)
CAMPOS_EDITABLES <- c("Nombre", "RUN", "Proyecto", "Origen", "Campamento", "Comuna", "Sitio", "Tipo_Sitio",
                      "En_Catastro", "Vive_Actualmente", "Habil", "Subsidio", "Aplicado", "Va_Al_Proyecto",
                      "Motivo_No_Habil", "Nacionalidad", "Fecha_Nacimiento", "Estado_Civil", "Integrantes_Hogar",
                      "Ocupacion_Principal", "Ocupacion_Secundaria", "Telefono_1", "Telefono_2",
                      "Observaciones", "Alertas")
CAMPOS_NUMERICOS <- c("Integrantes_Hogar", "Telefono_1", "Telefono_2")

# Campos editables de la cartera de campamentos (hoja Campamentos)
CAMPOS_CAMP_EDIT <- c("Proyecto", "Gestion", "Motivo_Gestion", "Unidad_Destino", "Responsable", "Prioridad",
                      "Proxima_Accion", "Fecha_Proxima_Accion", "Observaciones", "Comuna",
                      "Nombre_CNC", "Folio", "Estado_CNC", "Ingreso_CNC", "Hogares_Catastro", "Hogares_Censo", "Superficie_ha",
                      "Estrategia_CNC", "Propiedad", "Propietario", "Estrategia_Propia", "Usar_CNC", "Situacion",
                      "Rol_Predio", "Fuente_Datos")
CAMPOS_CAMP_NUM <- c("Hogares_Catastro", "Hogares_Censo", "Superficie_ha")

# ---- Ubicación de archivos ---------------------------------------------------
find_db <- function(app_dir) {
  cand <- c(list.files(app_dir, pattern = "^Base_Datos_Tome.*\\.xlsx$", full.names = TRUE),
            list.files(dirname(app_dir), pattern = "^Base_Datos_Tome.*\\.xlsx$", full.names = TRUE))
  cand <- cand[!grepl("^~\\$", basename(cand))]
  if (!length(cand)) return(NA_character_)
  cand[which.max(file.mtime(cand))]
}

dir_respaldos <- function(db_path) {
  d <- file.path(dirname(db_path), "respaldos_visualizador")
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  d
}

hacer_respaldo <- function(db_path, max_n = 40) {
  d <- dir_respaldos(db_path)
  dest <- file.path(d, paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", basename(db_path)))
  file.copy(db_path, dest, overwrite = FALSE)
  fs <- list.files(d, full.names = TRUE)
  if (length(fs) > max_n) {
    fs <- fs[order(file.mtime(fs))]
    unlink(fs[seq_len(length(fs) - max_n)])
  }
  invisible(dest)
}

# ---- Lectura -----------------------------------------------------------------
leer_hoja <- function(path, hoja, skip = 0) {
  if (!hoja %in% readxl::excel_sheets(path)) return(data.frame())
  x <- suppressMessages(readxl::read_excel(path, sheet = hoja, col_types = "text", skip = skip,
                                           .name_repair = "minimal"))
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  x[] <- lapply(x, vacio_a_na)
  x[rowSums(!is.na(x)) > 0, , drop = FALSE]
}

hoja_app_vacia <- function(hoja) {
  df <- as.data.frame(matrix(character(0), 0, length(HOJAS_APP[[hoja]])), stringsAsFactors = FALSE)
  names(df) <- HOJAS_APP[[hoja]]
  df
}

leer_hoja_app <- function(path, hoja) {
  if (!hoja %in% readxl::excel_sheets(path)) return(hoja_app_vacia(hoja))
  x <- leer_hoja(path, hoja)
  if (!nrow(x)) return(hoja_app_vacia(hoja))
  for (cn in setdiff(HOJAS_APP[[hoja]], names(x))) x[[cn]] <- NA_character_
  x[, HOJAS_APP[[hoja]], drop = FALSE]
}

.si_no <- function(x) {
  t <- tolower(trimws(as.character(x)))
  ifelse(t %in% c("si", "sí"), "Sí", ifelse(t == "no", "No", NA_character_))
}

COLS_FAMILIAS <- c("ID_Jefe_Hogar", "Proyecto", "Origen", "Nombre", "RUN", "Campamento", "Comuna", "Sitio",
                   "Tipo_Sitio", "En_Catastro", "Vive_Actualmente", "Habil", "Subsidio", "Aplicado",
                   "Va_Al_Proyecto", "Nodo_Final", "Cupo_Final", "Motivo_No_Habil", "Nacionalidad",
                   "Fecha_Nacimiento", "Estado_Civil", "Integrantes_Hogar", "Ocupacion_Principal",
                   "Ocupacion_Secundaria", "Telefono_1", "Telefono_2", "Observaciones", "Alertas", "Fuente_Dato")
COLS_CAMP <- c("Campamento", "Nombre_CNC", "Folio", "Comuna", "Estado_CNC", "Ingreso_CNC", "Hogares_Catastro",
               "Hogares_Censo", "Superficie_ha", "Estrategia_CNC", "Propiedad", "Propietario", "Lat", "Lon",
               "Proyecto", "Gestion", "Motivo_Gestion", "Unidad_Destino", "Responsable", "Prioridad",
               "Proxima_Accion", "Fecha_Proxima_Accion", "Observaciones",
               "Estrategia_Propia", "Usar_CNC", "Situacion", "Rol_Predio", "Fuente_Datos")

leer_todo <- function(path) {
  fam <- leer_hoja(path, "Familias")
  for (cn in setdiff(COLS_FAMILIAS, names(fam))) fam[[cn]] <- NA_character_
  for (cn in c("En_Catastro", "Vive_Actualmente", "Habil", "Subsidio", "Aplicado", "Va_Al_Proyecto")) fam[[cn]] <- .si_no(fam[[cn]])
  fam$Proyecto[is.na(fam$Proyecto)] <- "Sin proyecto"

  camp <- leer_hoja(path, "Campamentos")
  for (cn in setdiff(COLS_CAMP, names(camp))) camp[[cn]] <- NA_character_
  for (cn in c("Hogares_Catastro", "Hogares_Censo", "Superficie_ha", "Lat", "Lon")) camp[[cn]] <- suppressWarnings(as.numeric(camp[[cn]]))
  camp$Gestion[is.na(camp$Gestion)] <- "Sin definir"

  list(
    familias    = fam,
    parametros  = leer_hoja(path, "Parametros"),
    campamentos = camp,
    ficha       = leer_hoja(path, "Ficha_Quichiuto"),
    reuniones   = leer_hoja_app(path, "Reuniones"),
    asistencia  = leer_hoja_app(path, "Asistencia"),
    registros   = leer_hoja_app(path, "Registros"),
    historial   = leer_hoja_app(path, "Historial_App"),
    mtime       = file.mtime(path)
  )
}

param_valor <- function(db, nombre, default = NA) {
  p <- db$parametros
  if (!nrow(p) || !"Parámetro" %in% names(p)) return(default)
  v <- p$Valor[p[["Parámetro"]] == nombre]
  if (!length(v) || is.na(v[1])) default else v[1]
}

# ---- Reglas de negocio ---------------------------------------------------------
#' Embudo de Zafarrancho (idéntico a la fórmula IFS del Excel original) y
#' clasificación simple para Quichiuto / otros.
calc_nodo <- function(proyecto, origen, tipo_sitio, g, h, i, j, k, l) {
  z <- dplyr::case_when(
    origen %in% "Regular" ~ "Regular - Ingresa al Proyecto",
    g %in% "No" & l %in% "Sí" ~ "Campamento - No en Catastro - Va al Proyecto",
    g %in% "No" ~ "Campamento - No en Catastro",
    g %in% "Sí" & h %in% "No" & l %in% "Sí" ~ "Campamento - Catastro - Ya no vive - Va al Proyecto",
    g %in% "Sí" & h %in% "No" ~ "Campamento - Catastro - Ya no vive",
    g %in% "Sí" & h %in% "Sí" & i %in% "No" & l %in% "Sí" ~ "Campamento - Vive - No Hábil - Va al Proyecto",
    g %in% "Sí" & h %in% "Sí" & i %in% "No" ~ "Campamento - Vive - No Hábil",
    g %in% "Sí" & h %in% "Sí" & i %in% "Sí" & j %in% "No" & l %in% "No" ~ "Hábil - Sin Subsidio - Se queda en Campamento",
    g %in% "Sí" & h %in% "Sí" & i %in% "Sí" & j %in% "No" & l %in% "Sí" ~ "Hábil - Sin Subsidio - Va al Proyecto",
    g %in% "Sí" & h %in% "Sí" & i %in% "Sí" & j %in% "Sí" & k %in% "Sí" ~ "Hábil - Con Subsidio - Aplicado - Va al Proyecto",
    g %in% "Sí" & h %in% "Sí" & i %in% "Sí" & j %in% "Sí" & k %in% "No" & l %in% "Sí" ~ "Hábil - Con Subsidio - No Aplicado - Va al Proyecto",
    g %in% "Sí" & h %in% "Sí" & i %in% "Sí" & j %in% "Sí" & k %in% "No" & l %in% "No" ~ "Hábil - Con Subsidio - No Aplicado - No Va al Proyecto",
    TRUE ~ "Revisar")
  q <- ifelse(!is.na(tipo_sitio) & !tipo_sitio %in% c("Vivienda", "Vivienda deshabitada"),
              paste0("Quichiuto - ", tipo_sitio),
              ifelse(i %in% "Sí", "Quichiuto - Hábil", ifelse(i %in% "No", "Quichiuto - No Hábil", "Quichiuto - Sin determinar")))
  o <- ifelse(i %in% "Sí", "Sin proyecto - Hábil", ifelse(i %in% "No", "Sin proyecto - No Hábil", "Sin proyecto - Sin determinar"))
  zs <- ifelse(!is.na(tipo_sitio) & !tipo_sitio %in% c("Vivienda", "Vivienda deshabitada"),
               paste0("Sitio sin hogar - ", tipo_sitio), z)
  ifelse(proyecto %in% "Zafarrancho", zs, ifelse(proyecto %in% "Quichiuto", q, o))
}

calc_destino <- function(nodo, proyecto, es_hogar) {
  dplyr::case_when(
    proyecto %in% "Quichiuto" & !es_hogar ~ "Quichiuto - sitio sin hogar",
    proyecto %in% "Zafarrancho" & !es_hogar ~ "Zafarrancho - sitio sin hogar",
    proyecto %in% "Quichiuto" & grepl("No Hábil", nodo) ~ "Quichiuto - no hábil",
    proyecto %in% "Quichiuto" ~ "Quichiuto - hábil",
    proyecto %in% "Zafarrancho" & grepl("^Regular", nodo) ~ "Ingresa a Zafarrancho (regular)",
    proyecto %in% "Zafarrancho" & grepl("Va al Proyecto", nodo) ~ "Va a Zafarrancho (campamento)",
    proyecto %in% "Zafarrancho" & grepl("Revisar", nodo) ~ "Por revisar (datos incompletos)",
    proyecto %in% "Zafarrancho" & grepl("Ya no vive", nodo) ~ "Ya no vive en el campamento",
    proyecto %in% "Zafarrancho" & grepl("No en Catastro", nodo) ~ "No está en catastro",
    proyecto %in% "Zafarrancho" & grepl("No Hábil", nodo) ~ "No hábil - se queda",
    proyecto %in% "Zafarrancho" ~ "Hábil - no va / se queda",
    TRUE ~ "Sin proyecto asignado")
}

estado_run <- function(run_ok) {
  n <- norm_run(run_ok)
  vapply(seq_along(n), function(i) {
    r <- n[i]
    if (is.na(r)) return("Sin RUN")
    if (nchar(r) < 2 || !grepl("^[0-9]+[0-9K]$", r)) return("Inválido")
    if (nchar(r) < 7) return("Inválido")
    if (identical(dv_run(substr(r, 1, nchar(r) - 1)), substr(r, nchar(r), nchar(r)))) "Válido" else "DV inválido"
  }, character(1))
}

categoria_ocupacion <- function(tipo, principal, secundaria, obs) {
  txt <- norm_txt(paste(principal, secundaria, obs))
  dplyr::case_when(
    !is.na(tipo) & !tipo %in% c("Vivienda", "Vivienda deshabitada") ~ "Sede / bodega / taller",
    grepl("pensionad|jubilad", txt) & !grepl("pescador|trabajador del mar|pescadora", norm_txt(principal)) ~ "Pensionado/a",
    grepl("pescador|pescadora|trabajador del mar|mariscad|buzo|mar|lancha|embarcacion|algas|recolector", txt) ~ "Trabaja del mar",
    is.na(principal) & is.na(secundaria) & is.na(obs) ~ "Sin información",
    TRUE ~ "No trabaja en el mar")
}

#' Agrega columnas calculadas a Familias
enriquecer <- function(fam, asist, reun) {
  if (nrow(fam)) return(.enriquecer_impl(fam, asist, reun))
  # base vacía: se calcula sobre una fila ficticia y se descarta, para que existan todas las columnas derivadas
  fila <- fam[1, , drop = FALSE]; fila$ID_Jefe_Hogar <- "(vacío)"
  .enriquecer_impl(fila, asist, reun)[0, , drop = FALSE]
}

.enriquecer_impl <- function(fam, asist, reun) {
  fam$Es_Hogar <- is.na(fam$Tipo_Sitio) | fam$Tipo_Sitio %in% c("Vivienda", "Vivienda deshabitada")
  fam$Condicion <- ifelse(fam$Habil %in% "Sí", "Hábil", ifelse(fam$Habil %in% "No", "No hábil", "Sin determinar"))
  fam$Nodo_Final <- calc_nodo(fam$Proyecto, fam$Origen, fam$Tipo_Sitio, fam$En_Catastro, fam$Vive_Actualmente,
                              fam$Habil, fam$Subsidio, fam$Aplicado, fam$Va_Al_Proyecto)
  fam$Cupo_Final <- ifelse(fam$Proyecto %in% "Zafarrancho" & grepl("Va al Proyecto|Ingresa al Proyecto", fam$Nodo_Final), "Sí", "No")
  fam$Destino <- calc_destino(fam$Nodo_Final, fam$Proyecto, fam$Es_Hogar)
  fam$Categoria_Ocup <- categoria_ocupacion(fam$Tipo_Sitio, fam$Ocupacion_Principal, fam$Ocupacion_Secundaria, fam$Observaciones)
  fam$Campamento_f   <- ifelse(is.na(fam$Campamento), "Regulares (sin campamento)", fam$Campamento)
  fam$RUN_ok         <- ifelse(grepl("^X+", fam$RUN %||% ""), NA_character_, fam$RUN)
  fam$RUN_norm       <- norm_run(fam$RUN_ok)
  fam$RUN_fmt        <- ifelse(is.na(fam$RUN_norm), NA_character_, fmt_run(fam$RUN_norm))
  fam$Estado_RUN     <- estado_run(fam$RUN_ok)
  fam$Nombre_AP      <- nombre_apellido_primero(fam$Nombre)
  fam$Tel_Principal  <- fam$Telefono_1
  fam$Tel_Principal[is.na(fam$Tel_Principal)] <- fam$Telefono_2[is.na(fam$Tel_Principal)]

  # edad (si hay fecha de nacimiento)
  fn <- suppressWarnings(as.Date(fam$Fecha_Nacimiento))
  fam$Edad <- ifelse(is.na(fn), NA, as.integer(floor(as.numeric(Sys.Date() - fn) / 365.25)))

  # alertas automáticas (se recalculan siempre; no se guardan en el Excel)
  dup_run <- fam$RUN_norm %in% fam$RUN_norm[duplicated(fam$RUN_norm) & !is.na(fam$RUN_norm)]
  al <- function(cond, txt) ifelse(cond, txt, NA_character_)
  partes <- list(
    al(fam$Es_Hogar & fam$Origen %in% "Campamento" & fam$Estado_RUN == "Sin RUN", "Sin RUN"),
    al(fam$Estado_RUN %in% c("DV inválido", "Inválido"), "RUN con problema"),
    al(dup_run, "RUN repetido en otra fila"),
    al(fam$Proyecto == "Zafarrancho" & fam$Origen %in% "Campamento" & fam$Habil %in% "No" & fam$Va_Al_Proyecto %in% "Sí", "Excepción: no hábil que va al proyecto"),
    al(fam$Proyecto == "Zafarrancho" & fam$Origen %in% "Campamento" & fam$Habil %in% "Sí" & is.na(fam$Va_Al_Proyecto), "Hábil sin definir si va al proyecto"),
    al(fam$Proyecto == "Zafarrancho" & fam$Nodo_Final == "Revisar", "Embudo incompleto: faltan datos de catastro / vive / hábil / subsidio"),
    al(is.na(fam$Nombre) | toupper(fam$Nombre %||% "") %in% c("NN", "N N"), "Sin nombre"))
  fam$Alertas_Auto <- apply(do.call(cbind, partes), 1, function(z) { z <- z[!is.na(z)]; if (length(z)) paste(z, collapse = " | ") else NA_character_ })
  fam$Tiene_Alertas <- !is.na(fam$Alertas) | !is.na(fam$Alertas_Auto)

  # asistencia
  fam$N_Asistencias <- 0L; fam$Ultima_Asistencia <- NA_character_; fam$Asistio_Ultima <- FALSE
  if (nrow(asist) && nrow(reun)) {
    a <- asist[asist$Asistio %in% "Sí" & !is.na(asist$ID_Jefe_Hogar), , drop = FALSE]
    a <- dplyr::left_join(a, reun[, c("ID_Reunion", "Fecha")], by = "ID_Reunion")
    if (nrow(a)) {
      res <- a |>
        dplyr::group_by(ID_Jefe_Hogar) |>
        dplyr::summarise(n = dplyr::n_distinct(ID_Reunion), ult = max(Fecha, na.rm = TRUE), .groups = "drop")
      i <- match(fam$ID_Jefe_Hogar, res$ID_Jefe_Hogar)
      fam$N_Asistencias[!is.na(i)] <- res$n[i[!is.na(i)]]
      fam$Ultima_Asistencia[!is.na(i)] <- res$ult[i[!is.na(i)]]
      cargadas <- reun$ID_Reunion[reun$Estado_Asistencia %in% c("Completa", "Parcial")]
      if (length(cargadas)) {
        ult_id <- reun$ID_Reunion[reun$Fecha == max(reun$Fecha[reun$ID_Reunion %in% cargadas])][1]
        fam$Asistio_Ultima <- fam$ID_Jefe_Hogar %in% a$ID_Jefe_Hogar[a$ID_Reunion == ult_id]
      }
    }
  }

  fam$.numeros <- tolower(paste(fam$RUN_norm, fam$Telefono_1, fam$Telefono_2))
  fam$.busqueda <- norm_txt(paste(fam$ID_Jefe_Hogar, fam$Nombre, fam$RUN_ok, fam$RUN_norm, fam$Telefono_1,
                                  fam$Telefono_2, fam$Sitio, fam$Campamento, fam$Proyecto, fam$Tipo_Sitio,
                                  fam$Ocupacion_Principal, fam$Observaciones, fam$Alertas, fam$Motivo_No_Habil))
  fam
}

#' Cartera de campamentos + indicadores calculados desde Familias
enriquecer_cartera <- function(camp, fam, params = NULL) {
  if (!nrow(camp)) return(camp)
  h <- fam[fam$Es_Hogar & fam$Origen %in% "Campamento", , drop = FALSE]
  g <- h |> dplyr::group_by(Campamento) |>
    dplyr::summarise(Hogares_Base = dplyr::n(), Habiles = sum(Habil %in% "Sí"), No_Habiles = sum(Habil %in% "No"),
                     Cupos = sum(Cupo_Final == "Sí"), .groups = "drop")
  camp <- dplyr::left_join(camp, g, by = "Campamento")
  for (cn in c("Hogares_Base", "Habiles", "No_Habiles", "Cupos")) camp[[cn]][is.na(camp[[cn]])] <- 0L
  estr_proy <- c(Zafarrancho = param_valor(list(parametros = params), "Estrategia_Zafarrancho", "RELOCALIZACIÓN"),
                 Quichiuto = param_valor(list(parametros = params), "Estrategia_Quichiuto", "RELOCALIZACIÓN"))
  ep <- unname(estr_proy[camp$Proyecto])
  usar <- !(toupper(camp$Usar_CNC %||% "") %in% c("NO", "N"))
  # Estrategia vigente: la propia (si el equipo la fijó) o, si no, la del CNC
  camp$Estrategia_Propia <- vacio_a_na(camp$Estrategia_Propia)
  camp$Estrategia_Vigente <- ifelse(!is.na(camp$Estrategia_Propia), camp$Estrategia_Propia, camp$Estrategia_CNC)
  ep <- ifelse(!is.na(camp$Estrategia_Propia) & !is.na(camp$Proyecto), camp$Estrategia_Propia, ep)
  ec <- toupper(camp$Estrategia_CNC %||% "")
  camp$Estrategia_Proyecto <- ep
  camp$Dif_Catastro <- ifelse(is.na(camp$Hogares_Catastro) | !usar, NA, camp$Hogares_Base - camp$Hogares_Catastro)
  camp$Alineacion <- ifelse(is.na(camp$Proyecto), "Sin proyecto vinculado",
                     ifelse(!usar, "No se compara (se ignora el CNC)",
                     ifelse(is.na(ep), "Estrategia del proyecto sin definir",
                     ifelse(is.na(camp$Estrategia_CNC), "Sin estrategia en CNC",
                     ifelse((grepl("RELOC", toupper(ep)) & grepl("RELOC", ec)) | (grepl("RAD", toupper(ep)) & grepl("RAD", ec)),
                            "Alineada con CNC", "Distinta a la del CNC ⚠")))))
  camp$.busqueda <- norm_txt(paste(camp$Campamento, camp$Nombre_CNC, camp$Folio, camp$Proyecto, camp$Gestion,
                                   camp$Unidad_Destino, camp$Responsable, camp$Observaciones, camp$Motivo_Gestion,
                                   camp$Propietario, camp$Propiedad, camp$Situacion))
  camp
}

# ---- Escritura segura ----------------------------------------------------------
.estilo_cab <- function() {
  openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#1F4E79", textDecoration = "bold",
                        halign = "left", border = "bottom")
}

guardar_libro <- function(wb, path) {
  tmp <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, tmp, overwrite = TRUE)
  hacer_respaldo(path)
  ok <- tryCatch(file.copy(tmp, path, overwrite = TRUE), warning = function(w) FALSE, error = function(e) FALSE)
  unlink(tmp)
  if (!isTRUE(ok))
    stop("No se pudo guardar en el Excel. ¿Está abierto en Excel? Ciérralo e inténtalo de nuevo. ",
         "(Se hizo un respaldo igualmente en la carpeta 'respaldos_visualizador'.)", call. = FALSE)
  invisible(TRUE)
}

abrir_libro <- function(path) openxlsx::loadWorkbook(path)

#' Crea las hojas propias de la app si no existen
asegurar_hojas_app <- function(path) {
  hojas <- readxl::excel_sheets(path)
  faltan <- setdiff(names(HOJAS_APP), hojas)
  wb <- abrir_libro(path)
  cambio <- length(faltan) > 0
  for (h in faltan) {
    openxlsx::addWorksheet(wb, h)
    vacio <- hoja_app_vacia(h)
    openxlsx::writeData(wb, h, vacio, headerStyle = .estilo_cab())
    openxlsx::setColWidths(wb, h, cols = seq_along(vacio), widths = "auto")
    openxlsx::freezePane(wb, h, firstRow = TRUE)
  }
  # columnas nuevas de la hoja Campamentos
  if ("Campamentos" %in% hojas) {
    cab <- unlist(openxlsx::read.xlsx(wb, "Campamentos", rows = 1, colNames = FALSE), use.names = FALSE)
    nuevas <- setdiff(COLS_CAMP, cab)
    if (length(nuevas)) {
      openxlsx::writeData(wb, "Campamentos", as.data.frame(t(nuevas)), startCol = length(cab) + 1, startRow = 1,
                          colNames = FALSE, headerStyle = .estilo_cab())
      cambio <- TRUE
    }
  }
  # parámetros que la app necesita
  if ("Parametros" %in% hojas) {
    p <- openxlsx::read.xlsx(wb, "Parametros")
    nec <- list(Estrategia_Zafarrancho = c("RELOCALIZACIÓN", "Estrategia del proyecto Zafarrancho (para compararla con la del CNC)"),
                Estrategia_Quichiuto = c("RELOCALIZACIÓN", "Estrategia según la ficha de diagnóstico (el CNC dice RADICACIÓN-CNT)"),
                Quichiuto_Cabida = c("31", "Cabida del proyecto Caleta Quichiuto (solo las familias de la caleta)"))
    for (nm in names(nec)) if (!nm %in% p[[1]]) {
      r <- nrow(p) + 2L
      v <- if (grepl("^[0-9]+$", nec[[nm]][1])) as.numeric(nec[[nm]][1]) else nec[[nm]][1]
      openxlsx::writeData(wb, "Parametros", data.frame(nm, v, nec[[nm]][2]), startRow = r, colNames = FALSE)
      p <- rbind(p, setNames(data.frame(nm, nec[[nm]][1], nec[[nm]][2]), names(p)))
      cambio <- TRUE
    }
  }
  if (!cambio) return(invisible(FALSE))
  guardar_libro(wb, path)
  invisible(TRUE)
}

#' Reescribe por completo una o varias hojas propias de la app en UN solo guardado.
reescribir_hojas_app <- function(path, hojas) {
  wb <- abrir_libro(path)
  anchos <- c(14, 12, 18, 26, 20, 28, 40, 18, 40, 30, 18, 18)
  for (hoja in names(hojas)) {
    stopifnot(hoja %in% names(HOJAS_APP))
    df <- hojas[[hoja]]
    if (!hoja %in% names(wb)) openxlsx::addWorksheet(wb, hoja)          # se recrea si el libro la perdió
    for (cn in setdiff(HOJAS_APP[[hoja]], names(df))) df[[cn]] <- NA_character_
    df <- df[, HOJAS_APP[[hoja]], drop = FALSE]
    dim_old <- tryCatch(openxlsx::read.xlsx(wb, hoja, colNames = FALSE, skipEmptyRows = FALSE), error = function(e) NULL)
    if (!is.null(dim_old) && nrow(dim_old) > 0)
      openxlsx::deleteData(wb, hoja, cols = 1:max(ncol(dim_old), length(HOJAS_APP[[hoja]])),
                           rows = 1:(nrow(dim_old) + 1), gridExpand = TRUE)
    openxlsx::writeData(wb, hoja, df, startRow = 1, headerStyle = .estilo_cab())
    openxlsx::setColWidths(wb, hoja, cols = seq_along(df), widths = anchos[seq_along(df)])
  }
  guardar_libro(wb, path)
}

reescribir_hoja_app <- function(path, hoja, df) {
  l <- list(df); names(l) <- hoja
  reescribir_hojas_app(path, l)
}

registrar_historial <- function(path, filas) {
  if (is.null(filas) || !nrow(filas)) return(invisible())
  h <- leer_hoja_app(path, "Historial_App")
  filas$Fecha_Hora <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  filas$Usuario <- Sys.info()[["user"]] %||% "app"
  for (cn in setdiff(HOJAS_APP$Historial_App, names(filas))) filas[[cn]] <- NA_character_
  filas <- filas[, HOJAS_APP$Historial_App]
  reescribir_hoja_app(path, "Historial_App", dplyr::bind_rows(h, filas))
}

#' Escribe en el wb las columnas calculadas Nodo_Final y Cupo_Final de TODA la hoja Familias
#' (así el Excel sigue mostrando el estado de cada familia y los scripts antiguos siguen funcionando).
.sincronizar_derivadas <- function(wb) {
  cab <- unlist(openxlsx::read.xlsx(wb, "Familias", rows = 1, colNames = FALSE), use.names = FALSE)
  d <- openxlsx::read.xlsx(wb, "Familias", colNames = TRUE, skipEmptyRows = FALSE, check.names = FALSE)
  d <- as.data.frame(lapply(d, function(x) vacio_a_na(.decodificar_ent(x))), stringsAsFactors = FALSE, check.names = FALSE)
  for (cn in setdiff(COLS_FAMILIAS, names(d))) d[[cn]] <- NA_character_
  for (cn in c("En_Catastro", "Vive_Actualmente", "Habil", "Subsidio", "Aplicado", "Va_Al_Proyecto")) d[[cn]] <- .si_no(d[[cn]])
  d$Proyecto[is.na(d$Proyecto)] <- "Sin proyecto"
  nodo <- calc_nodo(d$Proyecto, d$Origen, d$Tipo_Sitio, d$En_Catastro, d$Vive_Actualmente, d$Habil, d$Subsidio, d$Aplicado, d$Va_Al_Proyecto)
  cupo <- ifelse(d$Proyecto == "Zafarrancho", ifelse(grepl("Va al Proyecto|Ingresa al Proyecto", nodo), "Sí", "No"), "No aplica")
  ci <- match("Nodo_Final", cab); cj <- match("Cupo_Final", cab)
  if (!is.na(ci)) openxlsx::writeData(wb, "Familias", x = data.frame(nodo), startCol = ci, startRow = 2, colNames = FALSE)
  if (!is.na(cj)) openxlsx::writeData(wb, "Familias", x = data.frame(cupo), startCol = cj, startRow = 2, colNames = FALSE)
  invisible(wb)
}

#' Guarda cambios de celdas en una hoja de entidades (Familias o Campamentos)
#' cambios: data.frame(Clave, Nombre, Campo, Anterior, Nuevo, Motivo)
# openxlsx devuelve los textos con tildes como entidades HTML (p. ej. "T&#250;nel") al leer desde un libro cargado
.decodificar_ent <- function(x) {
  x <- as.character(x)
  for (i in which(!is.na(x) & grepl("&#?[0-9a-zA-Z]+;", x))) {
    y <- x[i]
    m <- gregexpr("&#[0-9]+;", y); for (e in regmatches(y, m)[[1]]) y <- sub(e, intToUtf8(as.integer(gsub("[^0-9]", "", e))), y, fixed = TRUE)
    m <- gregexpr("&#x[0-9a-fA-F]+;", y); for (e in regmatches(y, m)[[1]]) y <- sub(e, intToUtf8(strtoi(gsub("[^0-9a-fA-F]", "", sub("&#x", "", e)), 16L)), y, fixed = TRUE)
    y <- gsub("&lt;", "<", y, fixed = TRUE); y <- gsub("&gt;", ">", y, fixed = TRUE); y <- gsub("&quot;", "\"", y, fixed = TRUE)
    x[i] <- gsub("&amp;", "&", y, fixed = TRUE)
  }
  x
}

.guardar_cambios_hoja <- function(path, hoja, cambios, permitidos, numericos, prefijo_hist = "", sincronizar = FALSE) {
  if (!nrow(cambios)) return(invisible(0L))
  stopifnot(all(cambios$Campo %in% permitidos))
  wb <- abrir_libro(path)
  ids <- .decodificar_ent(openxlsx::read.xlsx(wb, hoja, cols = 1, colNames = FALSE, skipEmptyRows = FALSE)[[1]])
  cab <- .decodificar_ent(unlist(openxlsx::read.xlsx(wb, hoja, rows = 1, colNames = FALSE), use.names = FALSE))
  n <- 0L
  for (k in seq_len(nrow(cambios))) {
    r <- match(cambios$Clave[k], ids)
    cc <- match(cambios$Campo[k], cab)
    if (is.na(r) || is.na(cc))
      stop("No encontré ", if (is.na(r)) paste0("«", cambios$Clave[k], "»") else paste0("la columna «", cambios$Campo[k], "»"),
           " en la hoja ", hoja, ". No se guardó nada.")
    v <- cambios$Nuevo[k]
    if (!is.na(v) && cambios$Campo[k] %in% numericos && grepl("^[0-9]+$", v)) v <- as.numeric(v)
    if (is.na(v)) openxlsx::deleteData(wb, hoja, cols = cc, rows = r, gridExpand = TRUE)
    else openxlsx::writeData(wb, hoja, x = v, startCol = cc, startRow = r, colNames = FALSE)
    n <- n + 1L
  }
  if (sincronizar) .sincronizar_derivadas(wb)
  guardar_libro(wb, path)
  hist <- data.frame(ID_Jefe_Hogar = paste0(prefijo_hist, cambios$Clave), Nombre = cambios$Nombre, Campo = cambios$Campo,
                     Valor_Anterior = cambios$Anterior, Valor_Nuevo = cambios$Nuevo, Motivo = cambios$Motivo,
                     stringsAsFactors = FALSE)
  registrar_historial(path, hist)
  invisible(n)
}

#' cambios: data.frame(ID_Jefe_Hogar, Nombre, Campo, Anterior, Nuevo, Motivo)
guardar_cambios_familias <- function(path, cambios) {
  names(cambios)[names(cambios) == "ID_Jefe_Hogar"] <- "Clave"
  .guardar_cambios_hoja(path, "Familias", cambios, CAMPOS_EDITABLES, CAMPOS_NUMERICOS, "", TRUE)
}

#' cambios: data.frame(Campamento, Nombre, Campo, Anterior, Nuevo, Motivo)
guardar_cambios_campamentos <- function(path, cambios) {
  names(cambios)[names(cambios) == "Campamento"] <- "Clave"
  .guardar_cambios_hoja(path, "Campamentos", cambios, CAMPOS_CAMP_EDIT, CAMPOS_CAMP_NUM, "CAMP: ", FALSE)
}

siguiente_id <- function(fam, prefijo) {
  ids <- fam$ID_Jefe_Hogar[grepl(paste0("^", prefijo, "-S?[0-9]+$"), fam$ID_Jefe_Hogar)]
  n <- suppressWarnings(as.integer(sub(paste0("^", prefijo, "-S?"), "", ids)))
  letra <- if (length(ids) && all(grepl(paste0("^", prefijo, "-S"), ids))) "S" else ""
  sprintf(if (nzchar(letra)) "%s-%s%02d" else "%s-%s%03d", prefijo, letra, max(n, 0, na.rm = TRUE) + 1L)
}

#' Agrega una fila al final de una hoja (Familias o Campamentos)
.agregar_fila <- function(path, hoja, valores, numericos, sincronizar = FALSE) {
  wb <- abrir_libro(path)
  ids <- .decodificar_ent(openxlsx::read.xlsx(wb, hoja, cols = 1, colNames = FALSE, skipEmptyRows = FALSE)[[1]])
  cab <- .decodificar_ent(unlist(openxlsx::read.xlsx(wb, hoja, rows = 1, colNames = FALSE), use.names = FALSE))
  r <- max(which(!is.na(ids))) + 1L
  for (cn in names(valores)) {
    cc <- match(cn, cab); v <- valores[[cn]]
    if (is.na(cc) || is.null(v) || length(v) == 0 || is.na(v) || !nzchar(v)) next
    if (cn %in% numericos && grepl("^[0-9]+$", v)) v <- as.numeric(v)
    openxlsx::writeData(wb, hoja, x = v, startCol = cc, startRow = r, colNames = FALSE)
  }
  if (sincronizar) .sincronizar_derivadas(wb)
  guardar_libro(wb, path)
  invisible(r)
}

agregar_familia <- function(path, valores) {
  .agregar_fila(path, "Familias", valores, CAMPOS_NUMERICOS, TRUE)
  registrar_historial(path, data.frame(ID_Jefe_Hogar = valores$ID_Jefe_Hogar, Nombre = valores$Nombre, Campo = "(familia nueva)",
                                       Valor_Anterior = NA, Valor_Nuevo = valores$Nombre, Motivo = "Alta desde el visualizador",
                                       stringsAsFactors = FALSE))
}

agregar_campamento <- function(path, valores) {
  .agregar_fila(path, "Campamentos", valores, character(0), FALSE)
  registrar_historial(path, data.frame(ID_Jefe_Hogar = paste0("CAMP: ", valores$Campamento), Nombre = valores$Campamento,
                                       Campo = "(campamento nuevo)", Valor_Anterior = NA, Valor_Nuevo = valores$Campamento,
                                       Motivo = "Alta desde el visualizador", stringsAsFactors = FALSE))
}

guardar_parametro <- function(path, nombre, valor) {
  wb <- abrir_libro(path)
  col_a <- .decodificar_ent(openxlsx::read.xlsx(wb, "Parametros", cols = 1, colNames = FALSE, skipEmptyRows = FALSE)[[1]])
  r <- match(nombre, col_a)
  if (is.na(r)) stop("No encontré el parámetro ", nombre, " en la hoja Parametros.")
  openxlsx::writeData(wb, "Parametros", x = valor, startCol = 2, startRow = r, colNames = FALSE)
  guardar_libro(wb, path)
}

# ---- Observaciones en formato largo ------------------------------------------------
categoria_obs <- function(txt) {
  t <- norm_txt(txt)
  dplyr::case_when(
    grepl("renunci", t) ~ "Renuncia",
    grepl("fallecid", t) ~ "Fallecimiento",
    grepl("deshabitad|no habitad|sin moradores|no vive|no se encontraba", t) ~ "Vivienda sin ocupantes / no ubicado",
    grepl("subsidio|propiedad|dsp|ds49|beneficio|pppf", t) ~ "Subsidio / propiedad",
    grepl("unipersonal", t) ~ "Unipersonal",
    grepl("pesca|mar|marisc|buzo", t) ~ "Vínculo con el mar",
    grepl("revisita|visita", t) ~ "Revisita",
    TRUE ~ "Otra observación")
}

construir_observaciones <- function(db, fam) {
  base_f <- fam[, c("ID_Jefe_Hogar", "Nombre", "Campamento_f", "Sitio", "Destino")]
  names(base_f)[3] <- "Campamento"
  out <- list()
  # 1) Observaciones libres
  o <- fam[!is.na(fam$Observaciones), c("ID_Jefe_Hogar", "Observaciones")]
  if (nrow(o)) out[[1]] <- data.frame(ID_Jefe_Hogar = o$ID_Jefe_Hogar, Fuente = "Observación",
                                      Categoria = categoria_obs(o$Observaciones), Texto = trimws(o$Observaciones), stringsAsFactors = FALSE)
  # 2) Por qué no es hábil (Quichiuto)
  m <- fam[!is.na(fam$Motivo_No_Habil), c("ID_Jefe_Hogar", "Motivo_No_Habil")]
  if (nrow(m)) out[[2]] <- data.frame(ID_Jefe_Hogar = m$ID_Jefe_Hogar, Fuente = "Motivo de habilidad",
                                      Categoria = categoria_obs(m$Motivo_No_Habil), Texto = m$Motivo_No_Habil, stringsAsFactors = FALSE)
  # 3) Ocupación (Quichiuto)
  oc <- fam[!is.na(fam$Ocupacion_Principal) | !is.na(fam$Ocupacion_Secundaria), , drop = FALSE]
  if (nrow(oc)) out[[3]] <- data.frame(
    ID_Jefe_Hogar = oc$ID_Jefe_Hogar, Fuente = "Ocupación", Categoria = oc$Categoria_Ocup,
    Texto = vapply(seq_len(nrow(oc)), function(i) paste(na.omit(c(oc$Ocupacion_Principal[i], oc$Ocupacion_Secundaria[i])), collapse = " · "), character(1)),
    stringsAsFactors = FALSE)
  # 4) Alertas (manuales y automáticas)
  for (k in c("Alertas", "Alertas_Auto")) {
    al <- fam[!is.na(fam[[k]]), c("ID_Jefe_Hogar", k)]
    names(al)[2] <- "A"
    if (nrow(al)) {
      al <- tidyr::separate_rows(al, A, sep = "\\s\\|\\s")
      al <- al[nzchar(trimws(al$A)), ]
      out[[length(out) + 1]] <- data.frame(ID_Jefe_Hogar = al$ID_Jefe_Hogar,
                                           Fuente = if (k == "Alertas") "Alerta manual" else "Alerta automática",
                                           Categoria = "Alerta", Texto = trimws(al$A), stringsAsFactors = FALSE)
    }
  }
  # 5) Bitácora de la app (registros vinculados a una familia)
  rg <- db$registros
  if (nrow(rg)) {
    rg <- rg[!is.na(rg$ID_Jefe_Hogar), ]
    if (nrow(rg)) out[[length(out) + 1]] <- data.frame(ID_Jefe_Hogar = rg$ID_Jefe_Hogar, Fuente = "Bitácora / registro",
                                                       Categoria = rg$Tipo, Texto = paste0(fmt_fecha(rg$Fecha), " - ", rg$Titulo, ": ", rg$Detalle),
                                                       stringsAsFactors = FALSE)
  }
  res <- dplyr::bind_rows(out)
  if (!nrow(res)) return(res)
  res <- dplyr::left_join(res, base_f, by = "ID_Jefe_Hogar")
  res[!is.na(res$Nombre) | !is.na(res$Campamento), , drop = FALSE]
}
