# Ficha del artículo

Es el único lugar con datos propios del artículo; el README es igual en todos
los repositorios.

## Identificación

- **Título:** Homosexualidad: ¿qué piensan los ecuatorianos?
- **Autoría:** Alonso Quijano Ruiz y Daniel Sánchez Pazmiño
- **Fecha de publicación:** 2023-07-02
- **Artículo publicado:** https://elquantificador.org/post/valores/2023-07-02-homosexualidad-que-piensan-los-ecuatorianos/
- **Categoría:** Valores y comportamiento
- **Edición:** Febrero - Agosto 2023

## Estado

Publicado el 2023-07-02. El repositorio se adaptó a la estructura de la
plantilla en noviembre de 2026: `Rscript MASTER.R` corre de punta a punta y
reproduce las cifras de las figuras publicadas.

## Pregunta y alcance

El artículo describe qué opinan los ecuatorianos sobre la homosexualidad:
rechazo a tener un vecino homosexual y percepción de las parejas
homoparentales (Encuesta Mundial de Valores, 2013 y 2018), aprobación del
matrimonio igualitario y del derecho a postularse a cargos públicos
(Barómetro de las Américas de LAPOP) y matrimonios del mismo sexo inscritos
entre julio de 2019 y diciembre de 2022 (INEC y Registro Civil). La cobertura
es nacional, y la unidad de análisis es la persona encuestada, salvo en los
registros de matrimonios, donde es el matrimonio inscrito. Las estimaciones de
LAPOP usan el diseño muestral (UPM `upm`, estrato `estratopri`, ponderador
`weight1500`); las de la WVS son proporciones sin ponderar con su error
estándar.

## Requisitos

- R 4.5.2 (versión con la que se verificó la corrida de noviembre de 2026).
- Paquetes de R: haven, janitor, labelled, lubridate, patchwork, purrr,
  scales, stringr, survey, tidyverse. Las versiones usadas quedan en
  `outputs/tables/session_info.txt`.
- Conexión a internet para descargar la base de la WVS.

## Fuentes de datos

| Fuente | Institución | Periodo | Acceso | Script |
|---|---|---|---|---|
| Barómetro de las Américas (AmericasBarometer), base de Ecuador preparada por LIDE | LAPOP, Vanderbilt University | Rondas 2004 a 2019 | Descarga manual desde LAPOP Lab (https://www.vanderbilt.edu/center-for-global-democracy/data/); no se redistribuye | `code/analysis/01_describe_lapop.R` |
| Estadística de Matrimonios (EMA), registros de matrimonios | INEC y Registro Civil | Inscripciones 2019 a 2022 | Manual: versionada en `data/raw/EMA_2019.csv` a `data/raw/EMA_2022.csv` | `code/analysis/02_describe_matrimonios.R` |
| Encuesta Mundial de Valores (WVS), base de Ecuador | World Values Survey Association | Rondas 2013 y 2018 | Descarga automática desde `laboratoriolide/WVSEcuador` en GitHub. Fuente original: www.worldvaluessurvey.org | `code/cleaning/00_download_wvs.R` |

Pasos manuales y datos versionados:

- Las bases del Barómetro de las Américas (AmericasBarometer) no se incluyen en
  este repositorio. El acuerdo de uso de LAPOP Lab no permite distribuir,
  compartir ni publicar los datos en ninguna forma; solo permite compartir el
  código de replicación. Descárgalas gratis desde el sitio oficial de LAPOP Lab,
  en el Center for Global Democracy de Vanderbilt University:
  https://www.vanderbilt.edu/center-for-global-democracy/data/
  Al entrar aceptas su acuerdo de uso. Toda publicación que use estos datos debe
  incluir la nota: "These data were supplied by LAPOP Lab at Vanderbilt
  University, which takes no responsibility for any interpretation of the data."

  `data/raw/ab_04_19.csv` es el subconjunto de Ecuador, rondas 2004 a 2019
  (17.992 filas), del archivo combinado de LAPOP (Grand Merge). Para
  reproducirlo, descarga el Grand Merge desde el sitio de LAPOP Lab, filtra
  Ecuador y las rondas 2004 a 2019 y guárdalo como `data/raw/ab_04_19.csv`.
- Los archivos `EMA_*.csv` se obtuvieron a mano y se conservan versionados.
  Si necesitas obtenerlos de nuevo, colócalos en `data/raw/` con los mismos
  nombres; el de 2019 se guardó en UTF-8 a mano porque tenía tildes mal
  codificadas (según un comentario del script). El repositorio no documenta
  el enlace exacto; los registros están en
  https://www.ecuadorencifras.gob.ec/matrimonios-divorcios/.

## Salidas

- `outputs/graphs/plot_WVS_veci_homo.png`: porcentaje que no querría un
  vecino homosexual, por sexo, WVS 2013 y 2018 (gráfico 1 del artículo).
- `outputs/graphs/grafico_lapop_matrimonio.png`: aprobación del matrimonio
  igualitario por año, LAPOP (gráfico 2).
- `outputs/graphs/grafico_matrimonios.png`: matrimonios del mismo sexo
  acumulados por mes, julio de 2019 a diciembre de 2022 (gráfico 3).
- `outputs/graphs/grafico_lapop_politicos.png`: aprobación del derecho de las
  personas homosexuales a postularse a cargos públicos, LAPOP (gráfico 4).
- `outputs/graphs/plot_WVS_padres_homo.png`: acuerdo con que las parejas
  homosexuales son tan buenos padres como otras parejas, WVS 2018. No aparece
  en el texto publicado.
- `outputs/graphs/grafico1_lapop_pride.png` y
  `outputs/graphs/grafico2_lapop_pride.png`: figuras antiguas; ningún script
  las genera.
- `outputs/tables/session_info.txt`: registro de la corrida.

Las figuras de `article/images/` son las publicadas y el pipeline no las
sobrescribe. La corrida de noviembre de 2026 reproduce las mismas cifras que
las figuras publicadas; solo cambian detalles de estilo propios de la versión
actual de ggplot2 (color del texto de los ejes y tamaño de los puntos).

## Cambios al adaptar el repositorio

- Scripts movidos de `code/` a `code/analysis/` y numerados.
- Datos movidos de `data/` a `data/raw/`; figuras de `figures/` a
  `outputs/graphs/`; el informe `report/` (Rmd, HTML, Word y referencias) a
  `documentation/archive/report/`, sin cambios.
- En los scripts solo cambiaron las rutas, la instalación condicional de
  paquetes (`if (!require(...)) install.packages(...)`) por `library()` y la
  descarga de LAPOP, que se retiró porque la URL ya no existe. La lectura de la
  WVS pasó de la URL de GitHub a `data/raw/WVSEcuador.dta`, que descarga
  `code/cleaning/00_download_wvs.R`.

## README anterior

Texto del README de este repositorio antes de adoptar el README estándar,
conservado sin cambios de contenido para no perder información.

#### Homosexualidad: ¿qué piensan los ecuatorianos?
Este repositorio contiene el código y los archivos necesarios para reproducir el análisis del artículo de El Quantificador: [Homosexualidad: ¿qué piensan los ecuatorianos?](https://elquantificador.blog/post/valores/2023-07-02-homosexualidad-qu-piensan-los-ecuatorianos/)

#### Requisitos
- R (se recomienda usar RStudio).
- Paquetes de R que se instalarán automáticamente al ejecutar los scripts.
- Opcionalmente LaTeX para compilar el artículo en PDF.

#### Cómo reproducir el análisis
- Clona o descarga este repositorio.
- Ejecuta code/lapop_analysis.R, code/matrimonios_analysis.R y code/wvs_analysis.R.
- Finalmente, puedes ejecutar `report/report.Rmd` para reproducir el texto del artículo.

Para más información, revisa los perfiles de GitHub de los autores [dsanchezp18](https://github.com/elquantificador/homosexualidad-ecu-percepciones/commits?author=dsanchezp18) y [aquijanoruiz](https://github.com/aquijanoruiz).
