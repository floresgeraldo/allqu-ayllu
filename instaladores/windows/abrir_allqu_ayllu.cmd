@echo off
chcp 65001 >nul
title Allqu Ayllu
rem Abre Allqu Ayllu con el R instalado en la computadora.
setlocal EnableDelayedExpansion
set "SUITE=%~dp0suite"
set "RSCRIPT="

rem 1) R instalado por Allqu Ayllu o por el usuario (carpetas habituales)
for %%B in ("%LOCALAPPDATA%\Programs\R" "%ProgramFiles%\R") do (
  if exist "%%~B" (
    for /f "delims=" %%D in ('dir /b /ad /o-n "%%~B\R-4.*" 2^>nul') do (
      if not defined RSCRIPT if exist "%%~B\%%D\bin\Rscript.exe" set "RSCRIPT=%%~B\%%D\bin\Rscript.exe"
    )
  )
)
rem 2) Registro de Windows
if not defined RSCRIPT (
  for %%K in (HKCU HKLM) do (
    if not defined RSCRIPT (
      for /f "tokens=2,*" %%A in ('reg query "%%K\Software\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do (
        if exist "%%B\bin\Rscript.exe" set "RSCRIPT=%%B\bin\Rscript.exe"
      )
    )
  )
)
if not defined RSCRIPT (
  echo No se encontro R en esta computadora.
  echo Vuelva a ejecutar el instalador de Allqu Ayllu o instale R desde https://cloud.r-project.org
  pause
  exit /b 1
)

echo Allqu Ayllu
echo No cierre esta ventana mientras use Allqu Ayllu.
echo.
set "ALLQU_CARPETA=%SUITE%"
set "ALLQU_BIBLIOTECA=%~dp0paquetes"
cd /d "%SUITE%"
"%RSCRIPT%" --no-save iniciar_allqu_ayllu.R
echo.
echo Allqu Ayllu se cerro. Ya puede cerrar esta ventana.
pause
