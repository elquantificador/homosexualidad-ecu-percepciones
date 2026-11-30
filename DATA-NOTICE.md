# Aviso sobre datos

Este repositorio incluye archivos de datos publicados originalmente por
terceros. LIDE no es titular de esos datos y no los licencia. Cada fuente
mantiene sus propios términos de uso, citación y redistribución. Consulta
`documentation/fuentes.csv` y el sitio de cada institución antes de
reutilizarlos.

Carpetas con datos de fuente externa:

- `data/raw/`: la base de LAPOP no se incluye, porque su acuerdo de uso no
  permite redistribuirla; se descarga desde https://www.vanderbilt.edu/center-for-global-democracy/data/.
  Los registros de matrimonios de INEC se versionan porque no se pueden descargar de nuevo de forma automática. La
  base de la WVS la descarga `code/cleaning/00_download_wvs.R` y no se
  versiona.

Lo que LIDE sí produce, como tablas derivadas y resultados agregados, se
distribuye bajo CC BY-NC 4.0 según `LICENSE-content`.

Si eres titular de alguno de estos datos y quieres que lo retiremos, escríbenos
a elquantificador@laboratoriolide.org.
