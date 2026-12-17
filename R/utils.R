# ==============================================================================
#  utils.R  -  Funciones auxiliares (texto, RUN, nombres, colores)
# ==============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

# ---- Texto -------------------------------------------------------------------
.acentos_de <- "áéíóúüñÁÉÍÓÚÜÑàèìòùâêîôû"
.acentos_a  <- "aeiouunAEIOUUNaeiouaeiou"

#' Minúsculas y sin tildes (no depende de la configuración regional del sistema)
norm_txt <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- chartr(.acentos_de, .acentos_a, x)
  x <- tolower(x)
  gsub("\\s+", " ", trimws(x))
}

vacio_a_na <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x[x %in% c("", "NA", "N/A", "NaN", "NULL")] <- NA_character_
  x
}

# ---- RUN ---------------------------------------------------------------------
#' Normaliza un RUN: quita puntos, guiones y espacios; K mayúscula.
#' Los RUN "de relleno" (XXXXXXXX-X) devuelven NA.
norm_run <- function(x) {
  x <- toupper(as.character(x))
  x <- gsub("[^0-9K]", "", x)
  x <- sub("^0+", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

#' Calcula el dígito verificador (módulo 11)
dv_run <- function(cuerpo) {
  vapply(cuerpo, function(b) {
    if (is.na(b) || !grepl("^[0-9]+$", b)) return(NA_character_)
    d <- rev(as.integer(strsplit(b, "")[[1]]))
    s <- sum(d * rep(2:7, length.out = length(d)))
    r <- 11 - (s %% 11)
    if (r == 11) "0" else if (r == 10) "K" else as.character(r)
  }, character(1), USE.NAMES = FALSE)
}

#' Formatea 12345678K -> 12.345.678-K
fmt_run <- function(x) {
  n <- norm_run(x)
  vapply(n, function(r) {
    if (is.na(r) || nchar(r) < 2) return(NA_character_)
    cuerpo <- substr(r, 1, nchar(r) - 1)
    dv <- substr(r, nchar(r), nchar(r))
    cuerpo <- formatC(as.numeric(cuerpo), format = "d", big.mark = ".", decimal.mark = ",")
    paste0(cuerpo, "-", dv)
  }, character(1), USE.NAMES = FALSE)
}

# ---- Nombres -----------------------------------------------------------------
.particulas <- c("de", "del", "la", "las", "los", "san", "santa", "da", "di", "le", "mac", "mc", "van", "von", "y")

#' Convierte "Nombre1 Nombre2 Apellido1 Apellido2" -> "Apellido1 Apellido2, Nombre1 Nombre2"
#' (heurística chilena: los dos últimos "bloques" son apellidos; une partículas como "de la")
nombre_apellido_primero <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return("")
    if (grepl(",", s, fixed = TRUE)) return(trimws(s))          # ya viene "Apellido, Nombre"
    tk <- strsplit(trimws(gsub("\\s+", " ", s)), " ")[[1]]
    if (length(tk) == 1) return(tk)
    # agrupar partículas con la palabra siguiente
    bloques <- list(); i <- 1
    while (i <= length(tk)) {
      b <- tk[i]
      while (tolower(chartr(.acentos_de, .acentos_a, tk[i])) %in% .particulas && i < length(tk)) {
        i <- i + 1; b <- paste(b, tk[i])
      }
      bloques[[length(bloques) + 1]] <- b
      i <- i + 1
    }
    n <- length(bloques)
    if (n == 1) return(bloques[[1]])
    n_ap <- if (n >= 3) 2 else 1
    ap <- unlist(bloques[(n - n_ap + 1):n])
    nm <- unlist(bloques[seq_len(n - n_ap)])
    paste0(paste(ap, collapse = " "), ", ", paste(nm, collapse = " "))
  }, character(1), USE.NAMES = FALSE)
}

#' Clave de nombre para cruces (sin tildes, palabras ordenadas, sin comas)
clave_nombre <- function(x) {
  vapply(norm_txt(gsub(",", " ", x)), function(s) {
    if (!nzchar(s)) return(NA_character_)
    paste(sort(strsplit(s, " ")[[1]]), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

# ---- Teléfonos ---------------------------------------------------------------
norm_tel <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  x
}

# ---- Fechas ------------------------------------------------------------------
.meses <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6, julio = 7,
            agosto = 8, septiembre = 9, setiembre = 9, octubre = 10, noviembre = 11, diciembre = 12)

#' Interpreta fechas en varios formatos: 2026-12-09, 09-12-2026, 09/12/2026,
#' "09 de diciembre de 2026", números de serie de Excel.
parse_fecha <- function(x) {
  x <- as.character(x)
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
    s <- trimws(s)
    if (grepl("^[0-9]{5}(\\.[0-9]+)?$", s))
      return(format(as.Date(as.numeric(s), origin = "1899-12-30"), "%Y-%m-%d"))
    if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", s)) return(substr(s, 1, 10))
    m <- regmatches(s, regexec("^([0-9]{1,2})[-/.]([0-9]{1,2})[-/.]([0-9]{2,4})", s))[[1]]
    if (length(m) == 4) {
      a <- as.integer(m[4]); if (a < 100) a <- a + 2000
      return(sprintf("%04d-%02d-%02d", a, as.integer(m[3]), as.integer(m[2])))
    }
    m <- regmatches(norm_txt(s), regexec("([0-9]{1,2}) de ([a-z]+)( de| del)? ([0-9]{4})", norm_txt(s)))[[1]]
    if (length(m) >= 5 && !is.na(.meses[m[3]]))
      return(sprintf("%04d-%02d-%02d", as.integer(m[5]), .meses[[m[3]]], as.integer(m[2])))
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

fmt_fecha <- function(x) {
  d <- suppressWarnings(as.Date(x))
  ifelse(is.na(d), as.character(x), format(d, "%d-%m-%Y"))
}

fecha_larga <- function(x) {
  d <- suppressWarnings(as.Date(x))
  if (is.na(d)) return(as.character(x))
  meses <- c("enero","febrero","marzo","abril","mayo","junio","julio","agosto","septiembre","octubre","noviembre","diciembre")
  paste(format(d, "%d"), "de", meses[as.integer(format(d, "%m"))], "de", format(d, "%Y"))
}

# ---- Paletas (amigables con daltonismo) ----------------------------------------
PAL_DESTINO <- c(
  "Va a Zafarrancho (campamento)"      = "#1b9e77",
  "Ingresa a Zafarrancho (regular)"    = "#0b6e4f",
  "Hábil - no va / se queda"           = "#e6ab02",
  "No hábil - se queda"                = "#d95f02",
  "Ya no vive en el campamento"        = "#b07aa1",
  "No está en catastro"                = "#9c755f",
  "Por revisar (datos incompletos)"    = "#8d99ae",
  "Quichiuto - hábil"                  = "#2a9d8f",
  "Quichiuto - no hábil"               = "#e76f51",
  "Quichiuto - sitio sin hogar"        = "#bab0ac",
  "Zafarrancho - sitio sin hogar"      = "#bab0ac",
  "Sin proyecto asignado"              = "#cccccc",
  "Sin familia registrada"             = "#ffffff"
)
PAL_HABIL <- c("Hábil" = "#1b9e77", "No hábil" = "#d95f02", "Sin determinar" = "#8d99ae", "Sin familia registrada" = "#ffffff")
PAL_ASIST <- c("Asistió a la última reunión" = "#1b9e77", "Asistió a otra reunión" = "#e6ab02",
               "No ha asistido" = "#d95f02", "Sin familia registrada" = "#ffffff")
GESTIONES <- c("Trabajando", "En evaluación", "Debe salir", "Derivar a otra unidad", "Sin definir")
PAL_GESTION <- c("Trabajando" = "#1b9e77", "En evaluación" = "#e6ab02", "Debe salir" = "#d95f02",
                 "Derivar a otra unidad" = "#7570b3", "Sin definir" = "#8d99ae")
PAL_PROYECTO <- c("Zafarrancho" = "#4e79a7", "Quichiuto" = "#2a9d8f", "Sin proyecto" = "#bab0ac")
PAL_OCUP <- c("Trabaja del mar" = "#56B4E9", "Pensionado/a" = "#009E73", "No trabaja en el mar" = "#E69F00",
              "Sede / bodega / taller" = "#D55E00", "Sin información" = "#8d99ae", "Sin familia registrada" = "#ffffff")

TIPOS_REGISTRO <- c("Acta de reunión", "Situación del campamento", "Visita a terreno",
                    "Acuerdo / compromiso", "Gestión institucional (SERVIU / Municipio)", "Derivación a otra unidad",
                    "Seguimiento de familia", "Otro")
ESTADOS_REGISTRO <- c("Abierto", "En seguimiento", "Cerrado")
TIPOS_REUNION <- c("Asamblea", "Reunión informativa", "Taller", "Reunión de directiva", "Reunión con institución", "Otra")
