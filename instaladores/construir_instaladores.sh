#!/bin/bash
# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Construye las aplicaciones de Allqu Ayllu para Windows y macOS.
# Requisitos (Linux o macOS): bash, python3 con Pillow, zip, curl y makensis (NSIS 3).
# Uso: bash instaladores/construir_instaladores.sh   → archivos en dist/
set -euo pipefail

RAIZ="$(cd "$(dirname "$0")/.." && pwd)"
VERSION="$(sed -n 's/^ALLQU_AYLLU_VERSION <- "\(.*\)"/\1/p' "$RAIZ/R/version.R")"
DIST="$RAIZ/dist"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
mkdir -p "$DIST" "$RAIZ/instaladores/cache"
echo "Allqu Ayllu $VERSION"

# 1) Copia limpia de la suite (sin historial, pruebas ni instaladores).
SUITE="$TMP/allqu-ayllu"
mkdir -p "$SUITE"
( cd "$RAIZ" && tar cf - --exclude=.git --exclude=dist --exclude=instaladores --exclude=tests \
    --exclude=.Rproj.user --exclude='renv/library*' --exclude=renv/staging . ) | ( cd "$SUITE" && tar xf - )

# 2) Íconos a partir de la imagen de la familia de perritos.
python3 - "$RAIZ/www/allqu-ayllu-mascotas.png" "$TMP" <<'PY'
import sys
from PIL import Image, ImageDraw
im = Image.open(sys.argv[1]).convert("RGBA").resize((1024, 1024), Image.LANCZOS)
mask = Image.new("L", im.size, 0)
ImageDraw.Draw(mask).ellipse((8, 8, 1016, 1016), fill=255)
im.putalpha(mask)
im.save(sys.argv[2] + "/AppIcon.icns")
im.save(sys.argv[2] + "/allqu-ayllu.ico", sizes=[(16,16),(24,24),(32,32),(48,48),(64,64),(128,128),(256,256)])
PY

# 3) macOS: Allqu Ayllu.app (lanzador que instala R si falta).
APP="$TMP/mac/Allqu Ayllu.app"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources"
sed "s/@VERSION@/$VERSION/g" "$RAIZ/instaladores/mac/Info.plist" > "$APP/Contents/Info.plist"
printf 'APPL????' > "$APP/Contents/PkgInfo"
cp "$RAIZ/instaladores/mac/AllquAyllu" "$APP/Contents/MacOS/AllquAyllu"
chmod 755 "$APP/Contents/MacOS/AllquAyllu"
cp "$TMP/AppIcon.icns" "$APP/Contents/Resources/AppIcon.icns"
cp -R "$SUITE" "$APP/Contents/Resources/allqu-ayllu"
echo "$VERSION" > "$APP/Contents/Resources/version.txt"
cp "$RAIZ/instaladores/LEEME_MAC.txt" "$TMP/mac/LEEME - cómo abrirlo en Mac.txt"
rm -f "$DIST/Allqu-Ayllu-$VERSION-mac.zip"
( cd "$TMP/mac" && zip -qry "$DIST/Allqu-Ayllu-$VERSION-mac.zip" "Allqu Ayllu.app" "LEEME - cómo abrirlo en Mac.txt" )
echo "Listo: dist/Allqu-Ayllu-$VERSION-mac.zip"

# 4) Windows: instalador .exe con R incluido.
R_EXE="$(curl -fsSL https://cloud.r-project.org/bin/windows/base/ | grep -oE 'R-4\.[56]\.[0-9]+-win\.exe' | head -1)"
if [ ! -f "$RAIZ/instaladores/cache/$R_EXE" ]; then
  curl -fL --retry 3 -o "$RAIZ/instaladores/cache/$R_EXE" "https://cloud.r-project.org/bin/windows/base/$R_EXE"
fi
cp "$RAIZ/instaladores/windows/abrir_allqu_ayllu.cmd" "$TMP/abrir_allqu_ayllu.cmd"
makensis -V2 \
  -DVERSION="$VERSION" -DSALIDA="$DIST/Allqu-Ayllu-$VERSION-windows.exe" \
  -DORIGEN="$SUITE" -DLANZADOR="$TMP/abrir_allqu_ayllu.cmd" -DICONO="$TMP/allqu-ayllu.ico" \
  -DR_DIR="$RAIZ/instaladores/cache" -DR_EXE="$R_EXE" -DR_CARPETA="${R_EXE%-win.exe}" \
  "$RAIZ/instaladores/windows/allqu_ayllu.nsi"
echo "Listo: dist/Allqu-Ayllu-$VERSION-windows.exe (incluye $R_EXE)"
