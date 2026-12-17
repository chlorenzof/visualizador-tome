# Prueba de humo del visualizador. Uso (desde la carpeta del repo):  Rscript tests/smoke.R
# Arranca la app con una carpeta de datos TEMPORAL (base vacía creada desde la plantilla), así que no toca datos reales.
suppressPackageStartupMessages(library(shiny))
tmp <- tempfile("tome_datos_"); dir.create(tmp); Sys.setenv(TOME_DATA_DIR = tmp)
Sys.unsetenv("TOME_PASSWORD")
e <- new.env(); local({ suppressMessages(source("app.R", local = TRUE, encoding = "UTF-8")) }, envir = e)
stopifnot(!is.na(e$DB_FILE), file.exists(e$DB_FILE), dirname(e$DB_FILE) == normalizePath(tmp, winslash = "/"))
cat("Base creada en:", e$DB_FILE, "\n")
fallos <- character(0)
testServer(e$server_main, {
  session$setInputs(nav = "Resumen"); session$flushReact()
  cat("Familias:", nrow(fam()), "| campamentos en cartera:", nrow(cartera()), "\n")
  stopifnot(nrow(cartera()) == 13, !"La Greda" %in% cartera()$Campamento)
  # 1. alta de familia y de campamento, edición y guardado
  session$setInputs(n_nombre = "Familia Prueba", n_run = "", n_proy = "Zafarrancho", n_origen = "Campamento", n_camp = "El Túnel", n_sitio = "1",
                    n_tel = "", n_integ = 3, n_catast = "Sí", n_vive = "Sí", n_habil = "Sí", n_subs = "No", n_aplic = "(sin dato)", n_va = "Sí", n_obs = "", n_ok = 1)
  session$flushReact()
  stopifnot(nrow(fam()) == 1, fam()$Cupo_Final == "Sí")
  rv$sel_camp <- "El Túnel"; session$flushReact()
  session$setInputs(c_f_gestion = "Trabajando", c_f_proyecto = "Zafarrancho", c_f_prioridad = "", c_f_unidad = "", c_f_resp = "", c_f_accion = "",
    c_f_fecha = NA, c_f_situacion = "", c_f_motivo_gestion = "", c_f_obs = "", c_f_nombre_cnc = "El Túnel", c_f_folio = "811110", c_f_comuna = "Tomé",
    c_f_estado_cnc = "VIGENTE", c_f_ingreso_cnc = "CATASTRO_2011", c_f_sup = 0.824, c_f_hcat = 29, c_f_hcen = 21, c_f_estr_cnc = "RELOCALIZACIÓN",
    c_f_estr_propia = "", c_f_usar_cnc = "Sí", c_f_propiedad = "FISCAL", c_f_propietario = "Propietario de prueba", c_f_rol = "1-1",
    c_f_fuente = "test", c_f_motivo = "prueba", c_f_guardar = 1)
  session$flushReact()
  stopifnot(cartera()$Propietario[cartera()$Campamento == "El Túnel"] == "Propietario de prueba")   # campamento con tilde
  # 2. todas las salidas principales se calculan sin error
  for (o in c("res_cartera_kpis", "res_cartera", "res_cupos", "res_quichiuto", "z_kpis", "z_tabla", "q_kpis", "q_cuadra", "cart_grupos",
              "d_calidad", "d_hist", "c_tabla", "p_tabla", "d_info", "m_info")) {
    r <- tryCatch({ output[[o]]; "ok" }, error = function(err) conditionMessage(err))
    if (r != "ok") fallos <<- c(fallos, paste(o, r))
  }
  h <- readxl::read_excel(e$DB_FILE, "Historial_App"); stopifnot(nrow(h) >= 2)
})
if (length(fallos)) { cat("FALLOS:\n", paste(fallos, collapse = "\n"), "\n"); quit(status = 1) }
cat("OK: prueba de humo superada\n")
