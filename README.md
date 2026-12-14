# Detección calibrada de desviaciones colectivas en el sistema eléctrico peninsular español

Código del artículo:

> Trilleras Martínez, A. *Calibrated detection of collective deviations in
> heterogeneous power-system panels: evidence from the Spanish peninsular system
> and the Iberian blackout* (en preparación).

El repositorio reproduce todos los resultados numéricos del artículo: tablas,
tasas, umbrales y métricas.

El procedimiento tiene cuatro pasos:
1. Compara seis series horarias del sistema peninsular (demanda, eólica,
   fotovoltaica, ciclo combinado, hidráulica convencional y saldo de bombeo)
   con pronósticos de origen móvil.
2. Estandariza sus errores de forma robusta.
3. Agrega las desviaciones persistentes en episodios.
4. Calibra un umbral único mediante bootstrap sincronizado de bloques de días
   completos, para una tasa nominal de 12 falsas alarmas por año.

El detector se construye con datos de 2024 y se evalúa con los de 2025,
incluido el apagón del 28 de abril de 2025.

## Estructura

```
.
├── README.md
├── ejecutar_todo.R            # ejecuta el flujo completo en orden
├── descarga/                  # descarga de los datos de 5 min desde la API de ESIOS (Python)
├── R/                         # scripts del análisis (ver tabla)
├── datos_originales/          # entradas; los datos de ESIOS no se incluyen
│   ├── LEEME_datos.md
│   ├── catalogo_eventos_2024_2025_v3.csv
│   ├── festivos_ccaa_peninsulares_2024_2025.csv
│   └── poblacion_ccaa_peninsulares.csv
└── docs/
    └── FUENTES_CATALOGO_ESIOS.md   # fuentes documentales de cada evento
```

Las carpetas `resultados_*/` se crean al ejecutar los scripts y no se suben al
repositorio.

## Requisitos

- R 4.3.3. Paquetes:
  - `data.table` 1.14.10
  - `mgcv` 1.9-1
  - `ggplot2` 3.4.4
  - `changepoint` 2.3
  - `zoo` 1.8-12
  - `anomaly` 4.1.0, que ya no está en CRAN
  - `httr2` y `jsonlite`, solo para el script 05

```r
install.packages(c("data.table", "mgcv", "ggplot2", "changepoint", "zoo",
                   "httr2", "jsonlite", "remotes"))
remotes::install_github("grosed/anomaly")
```

- Cada script guarda su `sessionInfo()` en su carpeta de resultados.

## Datos

Los datos de [ESIOS](https://www.esios.ree.es) (Red Eléctrica) no se incluyen.
`datos_originales/LEEME_datos.md` indica qué archivos deben colocarse en esa
carpeta y cómo se obtienen.

Los registros de 5 minutos (`ESIOS_2024_2025.zip`) se obtienen con
`descarga/ESIOS_2024_2025_API.py`:

```bash
pip install -r descarga/requirements.txt
export ESIOS_TOKEN=tu_clave_personal
python descarga/ESIOS_2024_2025_API.py
```

El script descarga seis indicadores por mes (1293, 2038, 2039, 2041, 2042 y
2044) y genera `ESIOS_2024_2025.zip`, que debe moverse a `datos_originales/`.
Es una reconstrucción ejecutable del procedimiento de descarga original,
elaborada a partir de la estructura de los archivos obtenidos. No es una copia
literal del código usado en 2026, por lo que una nueva descarga puede diferir
si Red Eléctrica revisa datos publicados.

El catálogo de eventos, los festivos y la población por comunidad autónoma sí
se incluyen. Sus fuentes están en `docs/FUENTES_CATALOGO_ESIOS.md`.

La descarga y el script 05 consultan la API de ESIOS con una clave personal,
que se solicita a Red Eléctrica. La clave **no está en el código**: se lee de la variable de entorno `ESIOS_TOKEN`, que se
define en el archivo `~/.Renviron`:

```
ESIOS_TOKEN=tu_clave_personal
```

## Ejecución

Abrir el proyecto en la carpeta raíz y ejecutar:

```r
source("ejecutar_todo.R", encoding = "UTF-8")
```

También pueden ejecutarse los scripts uno a uno en este orden, siempre desde
la raíz:

| Orden | Script | Qué hace | Salida principal |
|---|---|---|---|
| 1 | `00_auditoria_exploracion_ESIOS.R` | Integra los datos de ESIOS y el catálogo; auditoría inicial | `resultados_00/` |
| 2 | `00b_cierre_auditoria_ESIOS.R` | Verifica el panel y marca horas dudosas, sin alterar valores | `resultados_00b/` |
| 3 | `00c_calendario_ESIOS.R` | Calendario peninsular: festivos ponderados por población, puentes | `resultados_00c/` |
| 4 | `00d_panel_horario_ESIOS.R` | Panel horario peninsular con hidráulica, bombeo y nuclear | `panel_horario_peninsular_2024_2025.csv` |
| 5 | `01a_preparar_panel_modelado_ESIOS.R` (+ `configuracion_01a_ESIOS.R`) | Panel de modelado y periodos del estudio | `resultados_01a/` |
| 6 | `01c_integrar_calendario_ESIOS.R` | Une el calendario al panel | `resultados_01c/` |
| 7 | `05_verificacion_hidraulica_bombeo.R` (opcional) | Verifica la definición de las series hidráulicas con la API | `resultados_05/` |
| 8 | `01c2_agregar_hidraulica_bombeo_ESIOS.R` | Añade la hidráulica convencional y el saldo de bombeo (6 series) | `resultados_01c/` |
| 9 | `01d_estimar_referencias_ESIOS.R` (+ `configuracion_01d_ESIOS.R`) | Pronósticos M1, M2 y M2R y selección por serie | `resultados_01d_6series_v41_sin1sep/` |
| 10 | `02_fase3_episodios_ESIOS.R` (+ funciones y configuración) | Desviaciones, episodios y calibración del umbral | `resultados_02_fase3/` |
| 11 | `02b_verificaciones_revision_ESIOS.R` | Monotonía del umbral, confirmación en línea, sensibilidad | `resultados_02b_verificaciones/` |
| 12 | `03a_controles_negativos_ESIOS.R` | Ventanas de control a partir del catálogo | `resultados_03_validacion/` |
| 13 | `03b_validacion_ESIOS.R` | Tasas, eventos, MVCAPA, CAPA, PELT y perturbaciones inyectadas | `resultados_03_validacion/` |
| 14 | `04_caracterizacion_ESIOS.R` | Apagón, régimen posterior, inventario y perfiles | `resultados_04_caracterizacion/` |

## Reproducibilidad

- **Semillas fijas.** Cada etapa aleatoria usa la suya: 01d 20261112, 02 20261201,
  03b 20261202.
- **Huellas md5.** 01c2, 01d y 02 registran el md5 de sus archivos de entrada o
  salida.
- **Configuración fijada de antemano.** Los parámetros del detector y el
  protocolo de validación se fijaron antes de examinar los resultados de 2025.
- **Codificación.** Los scripts están en UTF-8. En Linux o macOS, ejecutar R
  con una configuración regional UTF-8 (por ejemplo, `LANG=C.UTF-8`).
- **Tiempo de ejecución.** El flujo completo tarda varias horas; las etapas
  más costosas son 01d y 03b.

## Licencia

Código bajo licencia MIT (ver `LICENSE`). Los datos de ESIOS están sujetos a
las condiciones de uso de Red Eléctrica.
