# Instala los paquetes que falten (seguro de ejecutar muchas veces; no hace nada si ya estan).
pk <- c("shiny","bslib","DT","plotly","readxl","openxlsx","dplyr","tidyr","xml2","htmltools","jsonlite")
lib_usuario <- Sys.getenv("R_LIBS_USER")
if (nzchar(lib_usuario)) { dir.create(lib_usuario, recursive = TRUE, showWarnings = FALSE); .libPaths(c(lib_usuario, .libPaths())) }
falta <- pk[!pk %in% rownames(installed.packages())]
if (length(falta)) {
  message("Instalando paquetes para R ", getRversion(), ": ", paste(falta, collapse = ", "))
  install.packages(falta, repos = "https://cloud.r-project.org")
} else message("Todos los paquetes ya estan instalados.")
