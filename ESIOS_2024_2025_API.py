# -*- coding: utf-8 -*-
"""Reconstruction of the ESIOS API retrieval pipeline (2024-2025).

IMPORTANT: This is a reconstructed, executable equivalent based on the
original output archives, NOT a recovered byte-for-byte copy of the 2026 code.

Output convention from the original ESIOS_2024_2025.zip:
* 144 monthly CSVs (6 indicators x 24 months)
* 6 full-period CSVs (one per indicator)
* panel_largo_2024_2025.csv
* panel_ancho_2024_2025.csv
* registro_descargas.csv
* ESIOS_2024_2025.zip

Run in Google Colab or locally. Set ESIOS_TOKEN as an environment variable,
or enter it interactively when prompted. Never publish the token.

Requires: pip install requests pandas
"""
from __future__ import annotations

import calendar
import getpass
import os
import time
import zipfile
from pathlib import Path

import pandas as pd
import requests
from requests.adapters import HTTPAdapter
from urllib3.util.retry import Retry

BASE_URL = "https://api.esios.ree.es/indicators"
OUTPUT_DIR = Path("ESIOS_2024_2025")
ZIP_PATH = Path("ESIOS_2024_2025.zip")
SLEEP_SECONDS = 0.35

# Indicator IDs inferred from the files in the original archive.
INDICATORS = {
    1293: "demanda_real",
    2038: "generacion_eolica",
    2044: "generacion_fotovoltaica",
    2042: "generacion_hidraulica",
    2039: "generacion_nuclear",
    2041: "generacion_ciclo_combinado",
}

MONTHLY_FIELDS = [
    "value", "datetime", "datetime_utc", "tz_time", "geo_id",
    "geo_name", "datetime_local", "indicator_id", "variable",
]


def get_token() -> str:
    token = os.environ.get("ESIOS_TOKEN", "").strip()
    if not token:
        token = getpass.getpass("Token personal de ESIOS (no se mostrara): ").strip()
    if not token:
        raise ValueError("Se requiere ESIOS_TOKEN")
    return token


def new_session(token: str) -> requests.Session:
    session = requests.Session()
    session.headers.update({
        "Accept": "application/json; application/vnd.esios-api-v1+json",
        "Content-Type": "application/json",
        "Authorization": f"Token token={token}",
        "User-Agent": "ESIOS-Research-Download/1.0",
    })
    retries = Retry(total=5, connect=5, read=5, backoff_factor=1.5,
                    status_forcelist=(429, 500, 502, 503, 504),
                    allowed_methods=frozenset(["GET"]))
    session.mount("https://", HTTPAdapter(max_retries=retries))
    return session


def local_month_range(year: int, month: int):
    # API requests use local calendar months in Europe/Madrid.
    end_day = calendar.monthrange(year, month)[1]
    return (f"{year:04d}-{month:02d}-01T00:00:00",
            f"{year:04d}-{month:02d}-{end_day:02d}T23:59:59")


def fetch_indicator_month(session: requests.Session, indicator_id: int,
                          year: int, month: int) -> pd.DataFrame:
    start_date, end_date = local_month_range(year, month)
    response = session.get(
        f"{BASE_URL}/{indicator_id}",
        params={"start_date": start_date, "end_date": end_date, "locale": "es"},
        timeout=(20, 150),
    )
    response.raise_for_status()
    payload = response.json().get("indicator", {})
    values = payload.get("values", [])
    if not isinstance(values, list):
        raise RuntimeError(f"Respuesta API inesperada para indicador {indicator_id}")
    frame = pd.DataFrame(values)
    for column in ["value", "datetime", "datetime_utc", "tz_time", "geo_id", "geo_name"]:
        if column not in frame:
            frame[column] = pd.NA
    if len(frame):
        # Keep only the geography seen in the original download: Peninsular
        # demand (geo_id 8741); national generation (geo_id 3).
        geo_id = 8741 if indicator_id == 1293 else 3
        frame = frame.loc[pd.to_numeric(frame["geo_id"], errors="coerce") == geo_id].copy()
    frame["datetime_local"] = frame["datetime"]
    frame["indicator_id"] = indicator_id
    frame["variable"] = INDICATORS[indicator_id]
    # Format UTC timestamp like the source package (UTC-aware, not naive).
    frame["datetime_utc"] = pd.to_datetime(
        frame["datetime_utc"], utc=True, errors="coerce"
    ).astype(str)
    return frame.reindex(columns=MONTHLY_FIELDS)


def load_or_download(session: requests.Session, indicator_id: int,
                     year: int, month: int) -> pd.DataFrame:
    variable = INDICATORS[indicator_id]
    dest = OUTPUT_DIR / f"{indicator_id}_{variable}_{year:04d}_{month:02d}.csv"
    if dest.exists() and dest.stat().st_size > 0:
        existing = pd.read_csv(dest, sep=";", low_memory=False)
        if set(MONTHLY_FIELDS).issubset(existing.columns):
            print(f"Reutilizado: {dest.name} ({len(existing):,} registros)")
            return existing
    print(f"Solicitando {indicator_id} / {year}-{month:02d} ...")
    df = fetch_indicator_month(session, indicator_id, year, month)
    if df.empty:
        raise RuntimeError(f"API devolvio cero registros: {indicator_id}, {year}-{month:02d}")
    df.to_csv(dest, index=False, sep=";", encoding="utf-8-sig")
    time.sleep(SLEEP_SECONDS)
    return df


def build_panels():
    frames = []
    register = []
    for indicator_id, variable in INDICATORS.items():
        monthly = []
        for year in (2024, 2025):
            for month in range(1, 13):
                df = load_or_download(SESSION, indicator_id, year, month)
                monthly.append(df)
                register.append({"indicador": indicator_id, "variable": variable,
                                 "mes": f"{year}-{month:02d}", "estado": "correcto"})
        full = pd.concat(monthly, ignore_index=True)
        full = full.drop_duplicates(subset=["datetime_utc", "geo_id"], keep="last")
        full = full.sort_values("datetime_utc", kind="stable")
        full.to_csv(OUTPUT_DIR / f"{indicator_id}_{variable}_completo.csv",
                    sep=";", index=False, encoding="utf-8-sig")
        frames.append(full)
    reg = pd.DataFrame(register)
    reg.to_csv(OUTPUT_DIR / "registro_descargas.csv", sep=";", index=False,
               encoding="utf-8-sig")
    joined = pd.concat(frames, ignore_index=True)
    joined["serie"] = joined["variable"] + "_geo_" + joined["geo_id"].astype(str)
    long = joined[["datetime_utc", "value", "serie"]].copy()
    long = long.sort_values(["datetime_utc", "serie"], kind="stable")
    long.to_csv(OUTPUT_DIR / "panel_largo_2024_2025.csv", sep=";",
                index=False, encoding="utf-8-sig")
    wide = long.pivot_table(index="datetime_utc", columns="serie", values="value",
                            aggfunc="last").reset_index()
    wide.to_csv(OUTPUT_DIR / "panel_ancho_2024_2025.csv", sep=";",
                index=False, encoding="utf-8-sig")
    print(f"Panel largo: {len(long):,} filas; panel ancho: {len(wide):,} instantes")


def create_zip():
    with zipfile.ZipFile(ZIP_PATH, "w", compression=zipfile.ZIP_DEFLATED,
                         compresslevel=6) as archive:
        for file in sorted(OUTPUT_DIR.glob("*.csv")):
            archive.write(file, arcname=file.name)
    print(f"Archivo creado: {ZIP_PATH.resolve()}")
    print(f"CSV incluidos: {len(list(OUTPUT_DIR.glob('*.csv')))}")


if __name__ == "__main__":
    OUTPUT_DIR.mkdir(exist_ok=True, parents=True)
    SESSION = new_session(get_token())
    build_panels()
    create_zip()
