# Novedades de Allqu Ayllu

## 1.2.0 (beta) · diciembre de 2026

Primera versión pública, en fase beta.

### Tablas, figuras y referencias en estilo APA 7
- Las tablas en Word y en pantalla llevan las tres rayas horizontales de APA
  (arriba, bajo el encabezado y al final), sin rayas verticales.
- Numeración «Tabla N», título en cursiva y notas generales, específicas y de
  probabilidad («* p < .05. ** p < .01. *** p < .001.»).
- Las referencias usan formato APA 7: cursivas en revistas, volúmenes y libros,
  orden alfabético, doble espacio y sangría francesa. Los paquetes de R se citan
  también en APA.

### Instalación sin RStudio
- Instalador para Windows (.exe) que incluye R y crea un ícono en el escritorio.
- Aplicación para Mac que instala R si falta y se abre con doble clic.
- La primera vez instala versiones ya compiladas de los paquetes (sin
  herramientas de compilación) en una carpeta propia, separada por versión de R.

### Tablas para la tesis (nuevo en Analizar)
- «Características de la muestra»: frecuencias y porcentajes de las variables
  categóricas (con fila «Sin dato») y M (DE) de las numéricas, en una sola tabla.
- «Varias variables con α y ω»: una tabla APA con n, M, DE, IC 95 % de la media,
  mínimo, máximo, asimetría y curtosis con su error estándar, alfa de Cronbach y
  omega total de cada puntaje (los ítems inversos se recodifican antes).
- Ambas se descargan en Word con formato APA y traen su código de R.

### Formato Allqu
- Guía `inst/formato/FORMATO_ALLQU.md` con plantilla en Excel (listas
  desplegables), un ejemplo resuelto y un pedido modelo para preparar el
  diccionario con ayuda de IA. Tariq elige sola la hoja «datos».

### Coherencia metodológica
- Regla «parte-todo»: ningún módulo relaciona un puntaje total con sus propias
  dimensiones o ítems, ni una dimensión con sus propios ítems (correlaciones,
  regresión, medidas repetidas, diseños mixtos, modelos mixtos, mediación y
  perfiles). En la matriz de correlaciones esas celdas se muestran con «—».
- Aviso cuando se comparan variables con rangos teóricos distintos.
- Colinealidad perfecta (VIF infinito) explicada en lenguaje claro.
- La curtosis se rotula como «Curtosis (exceso)».

### Facilidad de uso
- Un solo menú lateral para toda la suite: programa, pantalla y, cuando existe,
  la variante del análisis (por ejemplo, Regresión > Logística binaria). Se
  oculta con el botón ☰ y se adapta a pantallas pequeñas.
- Avisos claros cuando falta algo para ejecutar un análisis (antes algunos
  botones no respondían).
- Caracterización de variables más segura: inversos ítem por ítem, lista de
  pendientes y formulario que se vacía tras aplicar.
- La tabla de variables muestra «Sí/No» en lugar de TRUE/FALSE, con nombres de
  columna comprensibles.
- Mejoras visuales generales en la suite.
- Allqu Tariq funciona dentro del programa (menú Convertir archivos), sin internet.

### Material para la enseñanza
- Dos bases de ejemplo simuladas (encuesta universitaria; programa de tutoría
  en formato ancho y largo), con libro de códigos (Word y Excel) y guía
  explicativa de 12 pasos. Se cargan desde Allqucha con un clic.

### Transparencia
- Declaración del uso de inteligencia artificial en el código, los textos y la
  documentación.
- Explicación del propósito: evitar pedir código a pedido y ofrecer código
  reproducible abierto a validación y mejora.
- Licencia GPL-3.

---

*Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez.*
