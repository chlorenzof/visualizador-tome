@echo off
chcp 65001 >nul
title Visualizador Proyecto Tome
cd /d "%~dp0"
where Rscript >nul 2>nul
if errorlevel 1 (
  echo No se encontro Rscript. Instala R 4.2 o superior desde https://cran.r-project.org y vuelve a intentar.
  pause
  exit /b 1
)
Rscript -e "shiny::runApp('.', launch.browser = TRUE)"
pause
