; Instalador de Allqu Ayllu para Windows (NSIS 3).
; Se construye con instaladores/construir_instaladores.sh, que define
; VERSION, R_EXE (nombre del instalador de R) y las carpetas de origen.
Unicode true
!include "MUI2.nsh"
!include "LogicLib.nsh"
!include "WordFunc.nsh"

Name "Allqu Ayllu ${VERSION}"
OutFile "${SALIDA}"
RequestExecutionLevel user
InstallDir "$LOCALAPPDATA\Allqu Ayllu"
SetCompressor /SOLID lzma
BrandingText "Allqu Ayllu ${VERSION} · GPL-3"

!define MUI_ICON "${ICONO}"
!define MUI_UNICON "${ICONO}"
!define MUI_WELCOMEPAGE_TITLE "Bienvenida a Allqu Ayllu ${VERSION}"
!define MUI_WELCOMEPAGE_TEXT "Este asistente instalará Allqu Ayllu en su computadora.$\r$\n$\r$\nSi no tiene R, también se instalará. No necesita RStudio.$\r$\n$\r$\nSus datos no salen de su computadora.$\r$\n$\r$\nCódigo y documentos: ChatGPT y Claude, bajo la dirección de Geraldo César Flores Suárez."
!define MUI_FINISHPAGE_RUN
!define MUI_FINISHPAGE_RUN_TEXT "Abrir Allqu Ayllu ahora (la primera vez descarga sus paquetes: 10 a 30 minutos)"
!define MUI_FINISHPAGE_RUN_FUNCTION AbrirAhora

!insertmacro MUI_PAGE_WELCOME
!insertmacro MUI_PAGE_LICENSE "${ORIGEN}\LICENSE"
!insertmacro MUI_PAGE_INSTFILES
!insertmacro MUI_PAGE_FINISH
!insertmacro MUI_UNPAGE_CONFIRM
!insertmacro MUI_UNPAGE_INSTFILES
!insertmacro MUI_LANGUAGE "Spanish"

Var RVersion

Function BuscarR
  StrCpy $RVersion ""
  ReadRegStr $RVersion HKCU "Software\R-core\R" "Current Version"
  ${If} $RVersion == ""
    ReadRegStr $RVersion HKLM "Software\R-core\R" "Current Version"
  ${EndIf}
FunctionEnd

Function AbrirAhora
  ExecShell "" "$INSTDIR\abrir_allqu_ayllu.cmd"
FunctionEnd

Section "Allqu Ayllu" SecPrincipal
  ; 1) R: se instala solo si falta o si es anterior a 4.5.
  Call BuscarR
  StrCpy $0 "1"
  ${If} $RVersion != ""
    ${VersionCompare} $RVersion "4.5.0" $1
    ${If} $1 != "2"
      StrCpy $0 "0"
    ${EndIf}
  ${EndIf}
  ${If} $0 == "1"
    DetailPrint "Instalando R (puede tardar unos minutos)..."
    SetOutPath "$PLUGINSDIR"
    File "${R_DIR}\${R_EXE}"
    ExecWait '"$PLUGINSDIR\${R_EXE}" /VERYSILENT /SUPPRESSMSGBOXES /NORESTART /CURRENTUSER /DIR="$LOCALAPPDATA\Programs\R\${R_CARPETA}"' $2
    Delete "$PLUGINSDIR\${R_EXE}"
    ${If} $2 != "0"
      MessageBox MB_ICONEXCLAMATION "No se pudo instalar R automáticamente (código $2).$\r$\nInstálelo desde https://cloud.r-project.org y luego abra Allqu Ayllu."
    ${EndIf}
  ${Else}
    DetailPrint "R $RVersion ya está instalado."
  ${EndIf}

  ; 2) La suite (se reemplaza la versión anterior; los paquetes se conservan).
  RMDir /r "$INSTDIR\suite"
  SetOutPath "$INSTDIR\suite"
  File /r "${ORIGEN}\*.*"
  SetOutPath "$INSTDIR"
  File "${LANZADOR}"
  File "/oname=allqu-ayllu.ico" "${ICONO}"

  ; 3) Accesos directos y desinstalador.
  CreateShortcut "$DESKTOP\Allqu Ayllu.lnk" "$INSTDIR\abrir_allqu_ayllu.cmd" "" "$INSTDIR\allqu-ayllu.ico"
  CreateDirectory "$SMPROGRAMS\Allqu Ayllu"
  CreateShortcut "$SMPROGRAMS\Allqu Ayllu\Allqu Ayllu.lnk" "$INSTDIR\abrir_allqu_ayllu.cmd" "" "$INSTDIR\allqu-ayllu.ico"
  CreateShortcut "$SMPROGRAMS\Allqu Ayllu\Desinstalar Allqu Ayllu.lnk" "$INSTDIR\desinstalar.exe"
  WriteUninstaller "$INSTDIR\desinstalar.exe"
  WriteRegStr HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu" "DisplayName" "Allqu Ayllu"
  WriteRegStr HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu" "DisplayVersion" "${VERSION}"
  WriteRegStr HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu" "DisplayIcon" "$INSTDIR\allqu-ayllu.ico"
  WriteRegStr HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu" "UninstallString" '"$INSTDIR\desinstalar.exe"'
  WriteRegDWORD HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu" "NoModify" 1
SectionEnd

Section "Uninstall"
  ; Se quita Allqu Ayllu y sus paquetes; R se deja instalado.
  Delete "$DESKTOP\Allqu Ayllu.lnk"
  RMDir /r "$SMPROGRAMS\Allqu Ayllu"
  RMDir /r "$INSTDIR"
  DeleteRegKey HKCU "Software\Microsoft\Windows\CurrentVersion\Uninstall\AllquAyllu"
SectionEnd
