# Allqu Ayllu

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25127572.svg)](https://doi.org/10.5281/zenodo.25127572)

**Versión 1.2.0 · beta**

Allqu Ayllu es una suite estadística gratuita y de código abierto para
estudiantes de tesis y docentes de psicología y educación. Funciona en su propia
computadora con R, se usa desde el navegador y no envía sus datos a ningún
servidor.

## Qué incluye

| Programa | Para qué sirve |
|---|---|
| **Allqucha** | Preparar la base, describir las variables, construir puntajes y revisar la confiabilidad. |
| **Allqu** | Análisis habituales: descriptivos, normalidad, correlaciones, comparaciones, asociación y regresión, con revisión de supuestos e interpretación. |
| **Hatun Allqu** | Modelos avanzados: modelos mixtos y multinivel, perfiles, mediación, moderación y trayectorias longitudinales. |
| **Yupaq Allqu** | Evidencias de validez, estructura interna y confiabilidad de instrumentos. |
| **Allqu Tariq** | Convertir archivos de datos (Excel, SPSS, Stata, CSV, jamovi, JASP y otros) en proyectos Allqu y exportarlos a otros formatos. |

Las tablas y figuras salen en estilo APA 7 y se descargan en Word. Cada
resultado viene con un proyecto en R que lo reproduce paso a paso.

## Cómo instalarlo

No necesita RStudio. Descargue el archivo para su sistema:

- **Windows:** `Allqu-Ayllu-1.2.0-windows.exe`. Ábralo y siga el asistente.
  Si su computadora no tiene R, el instalador lo instala (no pide permisos de
  administrador). Si Windows muestra «Windows protegió su PC», pulse
  *Más información* y luego *Ejecutar de todas formas*.
- **Mac:** `Allqu-Ayllu-1.2.0-mac.zip`. Descomprímalo, arrastre *Allqu Ayllu* a
  Aplicaciones y ábralo. Si no tiene R, la aplicación le ofrece instalarlo. La
  primera vez la Mac pide permiso en *Configuración del Sistema › Privacidad y
  seguridad › Abrir de todos modos* (la aplicación es gratuita y no tiene firma
  de Apple).

La primera vez se descargan los paquetes necesarios (10 a 30 minutos) en una
ventana que muestra el avance. Después la aplicación se abre en su navegador en
pocos segundos. Para cerrarla, cierre esa ventana.

**Con RStudio (opcional):** descomprima el código fuente, abra
`Allqu-Ayllu.Rproj` y, en la Console (panel de abajo), escriba
`source("iniciar_allqu_ayllu.R")` y pulse Enter. No use el botón «Run App». Más
detalles en `LEEME_INSTALAR.txt`. Las aplicaciones se construyen con
`bash instaladores/construir_instaladores.sh`.

## Bases de ejemplo para practicar y enseñar

En `inst/ejemplos/` hay dos bases simuladas, con su libro de códigos y una guía
de 12 pasos. También se cargan desde Allqucha, en el panel «¿Quiere practicar? Use una base de ejemplo».
Los datos son ficticios y sirven solo para aprender.

## Preparar su propia base (formato Allqu)

En `inst/formato/` hay una plantilla de Excel con dos hojas («datos» y
«diccionario»), un ejemplo resuelto y la guía `FORMATO_ALLQU.md`. Allqu Tariq
(menú *Convertir archivos*) lo convierte en proyecto. La guía incluye un pedido
modelo por si quiere que una IA le ayude a llenar el diccionario.

## Por qué existe

Allqu Ayllu nació para que estudiantes y docentes no tengan que pedir código
cada vez que necesitan un análisis, sobre todo a una inteligencia artificial,
como hoy es frecuente. Un código generado a pedido no siempre es correcto,
cambia de una consulta a otra y rara vez queda revisado. Aquí cada resultado
viene acompañado de un proyecto en R que lo reproduce paso a paso.

Ese código es abierto y está pensado para ser examinado. **Invitamos a
especialistas en estadística y psicometría a revisarlo, validarlo y reportar
errores o mejoras.** Allqu Ayllu nació también para ser mejorado: cualquier
persona puede estudiar su código, corregirlo o ampliarlo, con o sin ayuda de una
IA, conforme a la licencia GPL-3.

## Uso de inteligencia artificial

Allqu Ayllu fue concebido y dirigido por Geraldo César Flores Suárez. El código
y los documentos (textos de ayuda, guías, bases de ejemplo y documentación)
fueron elaborados por ChatGPT (OpenAI) y Claude (Anthropic), bajo su dirección,
revisión y validación. Estas revisiones mediante IA no sustituyen una revisión
humana externa independiente.

## Estado beta

Esta es una versión beta: está probada con datos simulados (ver
`docs/verificacion/` y `tests/`), pero puede contener errores. Revise siempre
sus resultados y, si encuentra algo extraño, repórtelo.

## Reportar errores y sugerencias

- **Errores concretos** (un botón que no responde, un resultado que no coincide):
  sección *Issues* de este repositorio (es pública).
- **Revisiones o críticas en privado:** [formulario de reportes](https://docs.google.com/forms/d/e/1FAIpQLSdBvTJ9HA-bE_r_adoZm1uQiLiUD22r6qz-_KqLvqE0RjxZJg/viewform) (puede ser anónimo).
- **Problemas de seguridad:** en privado, según [SECURITY.md](SECURITY.md).

Indique la versión, el programa y el análisis, y si puede, adjunte el proyecto
`.allqu` (sin datos sensibles). Más detalles en [CONTRIBUTING.md](CONTRIBUTING.md).

## Cómo citar

Flores Suárez, G. C. (2026). *Allqu Ayllu: Suite estadística reproducible para
la investigación en psicología y educación* (Versión 1.2.0) [Software].
Zenodo. <https://doi.org/10.5281/zenodo.25127572>

## Licencia

GPL-3. Puede usar, estudiar, compartir y modificar el programa; las versiones
modificadas que distribuya deben mantener esta misma licencia. Ver `LICENSE`.
