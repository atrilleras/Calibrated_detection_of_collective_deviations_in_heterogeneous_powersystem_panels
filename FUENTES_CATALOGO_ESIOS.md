# Fuentes del catálogo de eventos 2024–2025

Archivo inicial: `catalogo_eventos_2024_2025_completo.csv` (19 eventos).

- EV001–EV008: catálogo original del autor (sin cambios).
- EV009–EV019: añadidos el 2026-11-02 a partir de fuentes oficiales de AEMET, consultadas ese día.

Criterio: fenómenos con impacto peninsular documentado y fechas explícitas en la fuente. Para las borrascas, las fechas son las de impacto (página de estudio de cada borrasca), no la fecha de nombramiento.

| ID | Evento | Fechas (local) | Fuente |
|---|---|---|---|
| EV009 | Borrasca Karlotta | 7–10 feb 2024 | AEMET, estudio de la borrasca: https://www.aemet.es/es/conocermas/borrascas/2023-2024/estudios_e_impactos/karlotta |
| EV010 | Episodio frío prolongado (sin ola de frío declarada) | 23 feb–11 mar 2024 | AEMET, Resumen climatológico anual 2024: https://web2.aemet.es/documentos/es/serviciosclimaticos/vigilancia_clima/resumenes_climat/anuales/res_anual_clim_2024.pdf |
| EV011 | Borrasca Mónica | 9–10 mar 2024 | https://www.aemet.es/es/conocermas/borrascas/2023-2024/estudios_e_impactos/monica |
| EV012 | Borrasca Nelson | 27–31 mar 2024 | https://www.aemet.es/es/conocermas/borrascas/2023-2024/estudios_e_impactos/nelson |
| EV013 | 1.ª ola de calor 2024 | 18–20 jul 2024 | Resumen climatológico anual 2024 (enlace de EV010) |
| EV014 | 2.ª ola de calor 2024 | 23 jul–1 ago 2024 | Resumen climatológico anual 2024 |
| EV015 | 3.ª ola de calor 2024 | 4–12 ago 2024 | Resumen climatológico anual 2024 |
| EV016 | Borrasca Aitor | 25–27 sep 2024 | https://www.aemet.es/es/conocermas/borrascas/2024-2025/estudios_e_impactos/aitor |
| EV017 | Borrasca Berenice | 11–14 oct 2024 | https://www.aemet.es/es/conocermas/borrascas/2024-2025/estudios_e_impactos/berenice |
| EV018 | Borrasca Caetano | 21–22 nov 2024 | https://www.aemet.es/es/conocermas/borrascas/2024-2025/estudios_e_impactos/caetano |
| EV019 | Borrasca Dorothea (efectos peninsulares) | 17 dic 2024 | https://www.aemet.es/es/conocermas/borrascas/2024-2025/estudios_e_impactos/dorothea |

Fuentes de apoyo:
- Listados de borrascas por temporada: https://www.aemet.es/es/conocermas/borrascas/2023-2024 y https://www.aemet.es/es/conocermas/borrascas/2024-2025
- Avance del verano 2024 (provisional): https://www.aemet.es/es/noticias/2024/09/resumen-verano-24

## Discrepancias entre fuentes
- **Olas de calor 2024.** El avance del verano (sep-2024, provisional) describe una sola ola del 23-jul al 12-ago. El resumen anual (definitivo) la separa en dos: 23-jul a 1-ago y 4–12 ago. Se adopta el resumen anual.
- **Caetano.** El resumen anual la sitúa el 20–22 de octubre. La página de estudio de AEMET la nombra el 19-nov con impactos el 21–22 de noviembre. Se adopta la página de estudio, que es la fuente específica.
- **Aitor.** El resumen anual indica 24–26 sep; la página de estudio, 25–27 sep (avisos desde el 25). Se adopta la página de estudio.

## Festivos y población
- **Festivos:** `festivos_ccaa_peninsulares_2024_2025.csv`.
  - 2024: Resolución de la Dirección General de Trabajo, BOE-A-2023-22014 (BOE 27-oct-2023): https://www.boe.es/diario_boe/txt.php?id=BOE-A-2023-22014
  - 2025: BOE-A-2024-21316 (BOE 18-oct-2024): https://www.boe.es/diario_boe/txt.php?id=BOE-A-2024-21316
  - El listado se generó con la librería `holidays` de Python (v0.107), que codifica esas resoluciones. Se contrastó con el BOE 2025 en las fechas de reparto autonómico (17 y 21-abr, 25-jul, 13-oct, 19-jun, 26-dic).
- **Población:** `poblacion_ccaa_peninsulares.csv`. INE, Estadística Continua de Población a 1-ene-2024. Los valores están redondeados.

## Versión 3 del catálogo: `catalogo_eventos_2024_2025_v3.csv` (34 eventos)
Añade columnas para la validación (`subtipo`, `pico_local`, `fenomenos`, `hipotesis_series`, `alcance`, `periodo_analisis`, `uso_validacion`). Es la versión que usan 03a, 03b y 04.

**Listados de temporada (AEMET):**
- Temporada 2024-2025, con fechas de nombramiento: https://repositorio.aemet.es/bitstream/20.500.11765/17263/3/Borrascas%20gran%20impacto%202024-2025.pdf
- Temporada 2025-2026: https://www.aemet.es/es/conocermas/borrascas/2025-2026

**Revisado:**
- **EV003 Herminia:** el catálogo original indicaba 24–29 ene. El estudio de AEMET sitúa el efecto peninsular del 26 al 28-ene-2025, con nombramiento el 24. Se adopta el estudio: https://repositorio.aemet.es/bitstream/20.500.11765/17257/1/Borrasca_Herminia.pdf

**Nuevos eventos y sus fuentes (estudios de episodio de AEMET):**

| ID | Evento | Fechas (local) | Fuente |
|---|---|---|---|
| EV020 | Enol (excluido: sin efecto directo en España) | 21–23 dic 2024 | https://repositorio.aemet.es/bitstream/20.500.11765/17254/1/Borrasca_Enol.pdf |
| EV021 | Floriane | 5–6 ene 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17255/1/Borrasca_Floriane.pdf |
| EV022 | Garoe | 20–23 ene 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17256/1/Borrasca_Garoe.pdf |
| EV023 | Ivo | 29–30 ene 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17258/1/Borrasca_Ivo.pdf |
| EV004 | Jana (fuente añadida) | 7–10 mar 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17259/1/Borrasca_Jana.pdf |
| EV024 | Konrad | 12–13 mar 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17260/1/Borrasca_Konrad.pdf |
| EV025 | Laurence | 16–18 mar 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17261/1/Borrasca_Laurence.pdf |
| EV005 | Martinho (fuente añadida) | 19–23 mar 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17262/1/Borrasca_Martinho.pdf |
| EV026 | Nuria | 4 abr 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17276/1/Borrasca_Nuria.pdf |
| EV027 | Olivier | 10–12 abr 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17277/1/Borrasca_Olivier.pdf |
| EV007/EV008 | Olas de calor 2025 (confirmadas) | 18 jun–4 jul y 3–18 ago 2025 | Balance del verano de AEMET (MITECO, 16-sep-2025): https://www.miteco.gob.es/es/prensa/ultimas-noticias/2025/septiembre/el-verano-de-2025-fue-el-mas-calido-de-la-serie-historica-.html |
| EV028 | Restos de Gabrielle (sur de Tarragona) | 28–29 sep 2025 | AEMET, rueda de prensa del otoño 2025: https://repositorio.aemet.es/bitstream/20.500.11765/17983/3/RuedaPrensa_Otono25.pdf |
| EV029 | Dana Alice | 8–14 oct 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17422/1/Dana%20Alice.pdf |
| EV030 | Benjamin | 22–24 oct 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17421/1/Borrasca_Benjamin.pdf |
| EV031 | Claudia | 11–15 nov 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17453/1/Borrasca_Claudia.pdf |
| EV032 | Davide | 5–6 dic 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17454/1/Borrasca_Davide.pdf |
| EV033 | Emilia | 12–15 dic 2025 | https://repositorio.aemet.es/bitstream/20.500.11765/17455/1/Borrasca_Emilia.pdf |
| EV034 | Francis (excluida: afectó del 1 al 6 de enero de 2026) | — | https://repositorio.aemet.es/bitstream/20.500.11765/17456/1/Borrasca_Francis.pdf |
