# Formato Allqu: cómo preparar una base para Allqu Ayllu

Allqu Ayllu trabaja con proyectos `.allqu`. No hace falta crearlos a mano:
basta con un **Excel con dos hojas** («datos» y «diccionario»). Allqu Tariq
(menú **Convertir archivos**) lo convierte en proyecto y avisa si algo no se
reconoce.

En esta carpeta encontrará:

| Archivo | Para qué sirve |
|---|---|
| `plantilla_formato_allqu.xlsx` | Plantilla vacía con menús desplegables. |
| `ejemplo_formato_allqu.xlsx` | La base de ejemplo 1 ya resuelta, para comparar. |
| `generar_plantillas.R` | Código que genera ambos archivos. |

## 1. Hoja «datos»

- Una fila por caso (persona, estudiante, medición) y una columna por variable.
- La primera fila contiene los nombres de las variables. Lo más seguro es usar
  nombres cortos, sin espacios ni tildes: `AE1`, `horas_estudio`.
- Use **solo datos anonimizados**: sin nombres, documentos de identidad,
  correos ni direcciones.
- Los códigos de dato perdido (por ejemplo, 99) pueden quedarse; se marcan
  después en *Preparar datos › Cargar y limpiar la base*.

## 2. Hoja «diccionario»

Una fila por cada variable de «datos», con el **mismo nombre** en `Variable`.

| Columna | Qué escribir | Obligatoria |
|---|---|---|
| `Variable` | Nombre exacto de la columna en «datos». | Sí |
| `Representa` | Función de la variable (ver lista). | Sí |
| `Tipo` | Cómo está medida (ver lista). | Sí |
| `Constructo` | Instrumento al que pertenece el ítem, escrito igual en todos sus ítems. | Para ítems |
| `Dimensión` | Subescala del ítem. Vacía si el instrumento es unidimensional. | Si existe |
| `Inverso` | `Sí` si el ítem está redactado en sentido contrario **y** en esta base aún tiene su puntuación original. `No` en los demás casos. | Para ítems |
| `Mínimo`, `Máximo` | Rango posible de respuesta (por ejemplo, 1 y 5). | Para ítems |
| `Etiqueta` | Nombre legible para tablas y figuras. | No |

**Valores admitidos en `Representa`:** Identificador, Sociodemográfica,
Contexto, Condición/intervención, Temporal, Resultado/rendimiento,
Constructo/puntaje, Dimensión/puntaje, Ítem, Otra.

**Valores admitidos en `Tipo`:** Categórica nominal, Categórica dicotómica,
Ordinal, Numérica discreta, Numérica continua, Fecha/tiempo, Texto.

Para los ítems tipo Likert se recomienda `Ordinal`.

Tariq también acepta variantes frecuentes (`item`, `ítems`, `reactivo`,
`dimension`, `puntaje total`, `nominal`, `continua`…), pero si escribe algo que no
reconoce, lo indica con el nombre de la variable.

### Ejemplo (fragmento de la base 1)

| Variable | Representa | Tipo | Constructo | Dimensión | Inverso | Mínimo | Máximo | Etiqueta |
|---|---|---|---|---|---|---|---|---|
| id | Identificador | Texto | | | | | | Código del estudiante |
| sexo | Sociodemográfica | Categórica nominal | | | | | | Sexo |
| AE1 | Ítem | Ordinal | Ansiedad ante exámenes | Cognitiva | No | 1 | 5 | AE1 |
| AE3 | Ítem | Ordinal | Ansiedad ante exámenes | Cognitiva | Sí | 1 | 5 | AE3 |
| AUT1 | Ítem | Ordinal | Autoeficacia académica | | No | 1 | 5 | AUT1 |
| promedio | Resultado/rendimiento | Numérica continua | | | | | | Promedio ponderado |

## 3. Convertir

1. Abra Allqu Ayllu › **Convertir archivos › Importar** y elija el Excel.
2. Tariq detecta la hoja «diccionario» y elige la hoja «datos».
3. En **Revisar**, compruebe que no haya avisos amarillos.
4. En **Crear proyecto**, descargue el `.allqu` y ábralo con el botón *Proyecto*.

Todo lo que haya cargado puede corregirse después en *Preparar datos › Variables*.

## 4. Si le pide a una IA que prepare el archivo

Puede pedirle a una inteligencia artificial que construya el diccionario a partir
de su base y de su libro de códigos. Compártale **este documento** y **solo los
nombres de las variables y la descripción de los instrumentos**, nunca los datos
personales. Un pedido que funciona bien:

> Con las reglas de FORMATO_ALLQU.md, crea la hoja «diccionario» para estas
> variables: [pegue los nombres de las columnas]. Los instrumentos son:
> [nombre, dimensiones, qué ítems pertenecen a cada una, cuáles son inversos y
> el rango de respuesta]. Usa solo los valores admitidos en Representa y Tipo.
> Devuélvelo como una tabla con las columnas Variable, Representa, Tipo,
> Constructo, Dimensión, Inverso, Mínimo, Máximo y Etiqueta.

Revise siempre el resultado: la IA puede equivocarse al asignar ítems o inversos,
y Tariq solo puede verificar que los valores estén escritos correctamente, no que
sean los correctos para su instrumento.

---

*Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez.*
