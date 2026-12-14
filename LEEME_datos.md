# Datos de entrada

## Incluidos en el repositorio

| Archivo | Contenido | Fuente |
|---|---|---|
| `catalogo_eventos_2024_2025_v3.csv` | 34 eventos documentados (usado por 03a, 03b y 04) | AEMET y comunicados públicos; ver `docs/FUENTES_CATALOGO_ESIOS.md` |
| `festivos_ccaa_peninsulares_2024_2025.csv` | Festivos nacionales y autonómicos | BOE-A-2023-22014 y BOE-A-2024-21316 |
| `poblacion_ccaa_peninsulares.csv` | Población por comunidad autónoma (redondeada) | INE, 1-ene-2024 |

## Qué debe aportar el usuario (no incluidos)

Colocar en esta carpeta:

| Archivo | Contenido |
|---|---|
| `ESIOS_2024_2025.zip` | Registros de 5 min por indicador y mes, 2024–2025 (1293 demanda real peninsular; 2038 eólica, 2039 nuclear, 2041 ciclo combinado, 2042 hidráulica y 2044 fotovoltaica, nacionales), más `panel_ancho_2024_2025.csv`. Se genera con `descarga/ESIOS_2024_2025_API.py`. |
| `ESIOS_generacion_2024_2025_ENTREGA.zip` | Generación peninsular horaria por tecnología (`ESIOS_generacion_peninsular_2024_2025_COMPLETA.csv`) y su trazabilidad (`ESIOS_trazabilidad_2024_2025.csv`) |
| `ESIOS_bombeo_2024_2025_FINAL.zip` | Consumo y turbinación de bombeo horarios (`ESIOS_bombeo_2024_2025_COMPLETA.csv`) y su trazabilidad (`ESIOS_bombeo_trazabilidad.csv`) |
| `catalogo_eventos_2024_2025_completo.csv` | Catálogo inicial de 19 eventos (usado solo por el script 00) |

Todos los datos proceden de la API de ESIOS (https://api.esios.ree.es) y se
descargaron con una clave personal, que nunca se guarda en el código. El
repositorio incluye el script de descarga de los registros de 5 minutos; los
archivos horarios de generación y bombeo deben aportarse ya descargados.
