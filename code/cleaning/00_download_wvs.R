# ============================================================
# Descargar la Encuesta Mundial de Valores de Ecuador
# Author: Alonso Quijano Ruiz y Daniel Sánchez Pazmiño
# Purpose: Bajar a data/raw la base de Ecuador de la Encuesta Mundial de
#   Valores (rondas 2013 y 2018) que LIDE publica en GitHub. La descarga
#   no se repite si el archivo ya existe.
# Inputs:  https://github.com/laboratoriolide/WVSEcuador
# Outputs: data/raw/WVSEcuador.dta
# ============================================================

# 0. Setup ----

wvs_url <- paste0(
  "https://github.com/laboratoriolide/WVSEcuador/raw/main/data/",
  "WVSEcuador.dta"
)
wvs_file <- "data/raw/WVSEcuador.dta"
download_timeout <- 600

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

# El límite por defecto de 60 segundos puede cortar la descarga y dejar un
# archivo incompleto que parece válido.

options(timeout = download_timeout)

# 1. Download file ----

if (!file.exists(wvs_file)) {
  download.file(wvs_url, wvs_file, mode = "wb")
}
