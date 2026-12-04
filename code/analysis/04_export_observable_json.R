# ============================================================
# Exportar los datos de los gráficos interactivos
# Author: Daniel Sánchez Pazmiño
# Purpose: Recalcular las cifras de los cuatro gráficos del artículo con los
#   mismos pasos de 01_describe_lapop.R, 02_describe_matrimonios.R y
#   03_describe_wvs.R, y escribirlas como JSON para los gráficos de
#   Observable Plot del sitio de El Quantificador.
# Inputs:  data/raw/WVSEcuador.dta, data/raw/ab_04_19.csv,
#   data/raw/EMA_2019.csv a data/raw/EMA_2022.csv
# Outputs: outputs/observable/grafico1.json a outputs/observable/grafico4.json
# ============================================================

# 0. Setup ----

library(tidyverse)
library(haven)
library(survey)
library(jsonlite)

article_slug <- "homosexualidad-2023"
source_script <- "code/analysis/04_export_observable_json.R"
output_dir <- "outputs/observable"

sex_palette <- c("Hombre" = "#647A8F", "Mujer" = "#FFAC8E")
bar_colour <- "#647A8F"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Read inputs ----

wvs <- read_dta("data/raw/WVSEcuador.dta")

lapop <- read.csv("data/raw/ab_04_19.csv")

meses <- tibble(
  mes_esp = c(
    "Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio",
    "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre"
  ),
  mes = 1:12
)

ema_2022 <- read.csv("data/raw/EMA_2022.csv", sep = ";")
ema_2021 <- read.csv("data/raw/EMA_2021.csv", sep = ";")
ema_2020 <- read.csv("data/raw/EMA_2020.csv", sep = ";")
ema_2019 <- read.csv("data/raw/EMA_2019.csv") |>
  janitor::clean_names()

# 2. Gráfico 1: no tener a un homosexual como vecino (WVS) ----

# Igual que 03_describe_wvs.R: proporción sin pesos de A124_09 == 1, con el
# error estándar sobre todas las filas del grupo (n() incluye las faltantes).

vecino <-
  wvs |>
  mutate(
    anio = as.character(as_factor(S020)),
    sexo = recode(as.character(as_factor(X001)), Male = "Hombre", Female = "Mujer")
  ) |>
  summarise(
    mean = mean(A124_09 == 1, na.rm = TRUE),
    se = sd(A124_09 == 1, na.rm = TRUE) / sqrt(n()),
    .by = c(anio, sexo)
  ) |>
  filter(anio %in% c("2013", "2018")) |>
  mutate(
    porcentaje = round(100 * mean, 2),
    li = round(100 * (mean - 1.96 * se), 2),
    ls = round(100 * (mean + 1.96 * se), 2),
    etiqueta = paste0(format(round(100 * mean, 1), nsmall = 1, decimal.mark = ","), "%")
  ) |>
  arrange(anio, sexo) |>
  select(anio, sexo, porcentaje, li, ls, etiqueta)

# 3. Gráficos 2 y 4: aprobación en el Barómetro de las Américas ----

# El diseño muestral y los cortes (puntajes de 6 a 10) son los de
# 01_describe_lapop.R; los años sin la pregunta salen con proporción cero.

lapop_design <- svydesign(
  ids = ~upm,
  strata = ~estratopri,
  weights = ~weight1500,
  nest = TRUE,
  na.action = "na.exclude",
  data = lapop |>
    mutate(
      hmsxl_pol = if_else(d5 >= 6, 1, 0),
      hmsxl_marr = if_else(d6 >= 6, 1, 0)
    )
)

lapop_matrimonio <-
  svyby(~hmsxl_marr, ~year, lapop_design, svymean, na.rm = TRUE, keep.names = FALSE) |>
  as_tibble() |>
  filter(hmsxl_marr != 0) |>
  transmute(
    anio = as.character(year),
    porcentaje = round(100 * hmsxl_marr, 2),
    li = round(100 * (hmsxl_marr - 1.96 * se), 2),
    ls = round(100 * (hmsxl_marr + 1.96 * se), 2),
    etiqueta = paste0(format(round(100 * hmsxl_marr, 1), nsmall = 1, decimal.mark = ","), "%")
  )

lapop_politicos <-
  svyby(~hmsxl_pol, ~year, lapop_design, svymean, na.rm = TRUE, keep.names = FALSE) |>
  as_tibble() |>
  filter(hmsxl_pol != 0) |>
  transmute(
    anio = as.character(year),
    porcentaje = round(100 * hmsxl_pol, 2),
    li = round(100 * (hmsxl_pol - 1.96 * se), 2),
    ls = round(100 * (hmsxl_pol + 1.96 * se), 2),
    etiqueta = paste0(format(round(100 * hmsxl_pol, 1), nsmall = 1, decimal.mark = ","), "%")
  )

# 4. Gráfico 3: matrimonios del mismo sexo acumulados ----

# Cada año del registro escribe el mes de otra forma, igual que en
# 02_describe_matrimonios.R.

matrimonios <-
  bind_rows(
    ema_2022 |>
      left_join(meses, by = join_by(mes_insc == mes_esp)) |>
      transmute(sexo_1 = as.character(sexo_1), sexo_2 = as.character(sexo_2), mes = as.integer(mes), anio_insc = as.integer(anio_insc)),
    ema_2021 |>
      mutate(mes_insc = str_trim(mes_insc)) |>
      left_join(meses, by = join_by(mes_insc == mes_esp)) |>
      transmute(sexo_1 = as.character(sexo_1), sexo_2 = as.character(sexo_2), mes = as.integer(mes), anio_insc = as.integer(anio_insc)),
    ema_2020 |>
      transmute(sexo_1 = as.character(sexo_1), sexo_2 = as.character(sexo_2), mes = as.integer(mes_insc), anio_insc = as.integer(anio_insc)),
    ema_2019 |>
      transmute(sexo_1 = as.character(sexo_1), sexo_2 = as.character(sexo_2), mes = as.integer(mes_insc), anio_insc = as.integer(anio_insc))
  ) |>
  filter(sexo_1 == sexo_2) |>
  mutate(periodo = make_date(anio_insc, as.integer(mes), 1)) |>
  count(periodo, name = "num") |>
  filter(between(periodo, as.Date("2019-07-01"), as.Date("2022-12-01"))) |>
  arrange(periodo) |>
  transmute(
    fecha = format(periodo, "%Y-%m-%d"),
    serie = "Matrimonios del mismo sexo acumulados",
    acumulado = cumsum(num),
    mensual = num
  )

# 5. Write outputs ----

# Títulos, subtítulos y notas iguales a los de las imágenes publicadas.

caption_vecino <- paste(
  "Las cifras representan el porcentaje de personas que respondieron que",
  "preferiría no tener a un homosexual como vecino. Las barras representan",
  "intervalos de confianza del 95%. Fuente: Encuesta Mundial de Valores (WVS)",
  "rondas 2013 y 2018. Elaborado por: Laboratorio de Investigación para el",
  "Desarrollo del Ecuador (LIDE)."
)

caption_lapop <- paste(
  "Las cifras representan el % de personas que respondieron puntuaciones del",
  "6 al 10 en la pregunta, donde 1 es extrema desaprobación y 10 es extrema",
  "aprobación. Las barras representan intervalos de confianza del 95% con",
  "errores ajustados por diseño muestral multietapa estratificado. Las",
  "encuestas fueron realizadas de enero a marzo de cada año, excepto la ronda",
  "2016, realizada de noviembre 2016 a enero 2017."
)

caption_matrimonio <- paste(
  caption_lapop,
  "La encuesta del 2019 se realizó antes de junio 2019, cuando el matrimonio",
  "igualitario en Ecuador fue aceptado por la Corte Constitucional.",
  "Fuente: El Barómetro de las Américas por el Proyecto de Opinión Pública de",
  "América Latina (LAPOP), www.LapopSurveys.org."
)

caption_politicos <- paste(
  caption_lapop,
  "Fuente: El Barómetro de las Américas por el Proyecto de Opinión Pública de",
  "América Latina (LAPOP), www.LapopSurveys.org."
)

interval_tips <- list(
  list(field = "porcentaje", label = "Porcentaje", format = "percent_points"),
  list(field = "li", label = "Límite inferior (IC 95%)", format = "percent_points"),
  list(field = "ls", label = "Límite superior (IC 95%)", format = "percent_points")
)

charts <- list(
  grafico1 = list(
    id = paste0(article_slug, "-grafico1"),
    kind = "facet-bar",
    config = list(
      heading = list(
        title = "Percepciones de los ecuatorianos sobre la homosexualidad",
        subtitle = "¿Desearía no tener a un homosexual como vecino?"
      ),
      source_note = caption_vecino,
      facet = "anio",
      x = "sexo",
      y = "porcentaje",
      low = "li",
      high = "ls",
      label = "etiqueta",
      value_format = "percent_points",
      y_domain = c(0, 50),
      palette = as.list(sex_palette),
      tip_fields = c(
        list(list(field = "anio", label = "Año"), list(field = "sexo", label = "Sexo")),
        interval_tips
      )
    ),
    source_script = source_script,
    data = vecino
  ),
  grafico2 = list(
    id = paste0(article_slug, "-grafico2"),
    kind = "facet-bar",
    config = list(
      heading = list(
        title = "Aprobación del matrimonio igualitario en Ecuador",
        subtitle = "¿Aprueba que las parejas del mismo sexo puedan tener el derecho a casarse?"
      ),
      source_note = caption_matrimonio,
      x = "anio",
      y = "porcentaje",
      low = "li",
      high = "ls",
      label = "etiqueta",
      value_format = "percent_points",
      y_domain = c(0, 40),
      palette = list(Todas = bar_colour),
      color_by = "grupo",
      tip_fields = c(list(list(field = "anio", label = "Año")), interval_tips)
    ),
    source_script = source_script,
    data = lapop_matrimonio |> mutate(grupo = "Todas")
  ),
  grafico3 = list(
    id = paste0(article_slug, "-grafico3"),
    kind = "line",
    config = list(
      heading = list(
        title = "Matrimonios del mismo sexo en Ecuador 2019-2022",
        subtitle = "Número de matrimonios del mismo sexo acumulados por cada mes"
      ),
      source_note = "Nota: Fuente: INEC",
      x = "fecha",
      y = "acumulado",
      series = "serie",
      value_format = "integer",
      show_points = TRUE,
      palette = list("Matrimonios del mismo sexo acumulados" = bar_colour)
    ),
    source_script = source_script,
    data = matrimonios
  ),
  grafico4 = list(
    id = paste0(article_slug, "-grafico4"),
    kind = "facet-bar",
    config = list(
      heading = list(
        title = "Aprobación del derecho a postularse a cargos políticos de la comunidad homosexual en Ecuador",
        subtitle = "¿Aprueba o desaprueba que las personas homosexuales puedan postularse para cargos públicos?"
      ),
      source_note = caption_politicos,
      x = "anio",
      y = "porcentaje",
      low = "li",
      high = "ls",
      label = "etiqueta",
      value_format = "percent_points",
      y_domain = c(0, 50),
      palette = list(Todas = bar_colour),
      color_by = "grupo",
      tip_fields = c(list(list(field = "anio", label = "Año")), interval_tips)
    ),
    source_script = source_script,
    data = lapop_politicos |> mutate(grupo = "Todas")
  )
)

walk2(
  charts,
  names(charts),
  \(chart, chart_name) {
    write_json(
      chart,
      file.path(output_dir, paste0(chart_name, ".json")),
      auto_unbox = TRUE,
      pretty = TRUE,
      digits = NA
    )
  }
)
