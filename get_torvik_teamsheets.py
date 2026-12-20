#!/usr/bin/env python3
"""Fetch and validate the current Bart Torvik Team Sheets."""

from __future__ import annotations

import argparse
import os
import time
from io import StringIO
from pathlib import Path

import pandas as pd
from playwright.sync_api import sync_playwright


REQUIRED_COLUMNS = {
    "Rk", "Team", "NET", "KPI", "SOR", "WAB", "Avg",
    "BPI", "KP", "TRK", "Avg.1", "Q1A", "Q1", "Q2", "Q1&2", "Q3", "Q4",
}
URL = "https://barttorvik.com/teamsheets.php"
RETRY_DELAYS_SECONDS = (15, 30, 60)


def fetch_page(headless: bool, output_path: Path) -> str:
    """Use a fresh browser/context for each attempt."""
    with sync_playwright() as p:
        browser = p.chromium.launch(
            headless=headless,
            args=["--disable-blink-features=AutomationControlled"],
        )
        page = None
        try:
            context = browser.new_context(
                user_agent=(
                    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
                    "AppleWebKit/537.36 (KHTML, like Gecko) "
                    "Chrome/131.0.0.0 Safari/537.36"
                )
            )
            page = context.new_page()
            page.goto(URL, wait_until="domcontentloaded", timeout=60000)
            page.wait_for_selector("table", timeout=30000)
            page.wait_for_function(
                "() => document.querySelectorAll('table tr').length >= 300",
                timeout=30000,
            )
            return page.content()
        except Exception as exc:
            diagnostic_html = output_path.with_suffix(".page.html")
            diagnostic_png = output_path.with_suffix(".page.png")
            if page is not None:
                try:
                    diagnostic_html.write_text(page.content(), encoding="utf-8")
                except Exception:
                    diagnostic_html = None
                try:
                    page.screenshot(path=str(diagnostic_png), full_page=True)
                except Exception:
                    diagnostic_png = None
                try:
                    body_text = page.locator("body").inner_text(timeout=5000)[:4000]
                except Exception:
                    body_text = "<page body unavailable>"
                page_url, page_title = page.url, page.title()
            else:
                diagnostic_html = None
                diagnostic_png = None
                body_text = "<browser page could not be created>"
                page_url, page_title = URL, "<unavailable>"
            diagnostic = (
                f"URL={page_url!r} TITLE={page_title!r} BODY={body_text!r} "
                f"HTML={diagnostic_html} SCREENSHOT={diagnostic_png}"
            )
            raise RuntimeError(f"{exc}; TORVIK_PAGE_DIAGNOSTIC {diagnostic}") from exc
        finally:
            browser.close()


def parse_and_validate(html: str) -> pd.DataFrame:
    tables = pd.read_html(StringIO(html), header=1)
    if not tables:
        raise RuntimeError("Torvik page did not contain a readable Team Sheets table.")

    df = tables[0]
    df.columns = [str(c).strip() for c in df.columns]
    missing = REQUIRED_COLUMNS.difference(df.columns)
    if missing:
        raise RuntimeError(
            "Torvik Team Sheets columns changed; missing: "
            + ", ".join(sorted(missing))
            + ". Found: "
            + ", ".join(df.columns)
        )

    df["Rk"] = pd.to_numeric(df["Rk"], errors="coerce")
    df["NET"] = pd.to_numeric(df["NET"], errors="coerce")
    df = df.loc[df["Rk"].notna() & df["NET"].notna()].copy()
    df["Team"] = df["Team"].astype(str).str.strip()
    df = df.loc[df["Team"].ne("") & df["Team"].ne("nan")].reset_index(drop=True)

    if not 300 <= len(df) <= 400:
        raise RuntimeError(
            f"Expected a full Division I Team Sheets table; found {len(df)} rows."
        )
    if df["Team"].duplicated().any() or df["NET"].duplicated().any():
        raise RuntimeError("Torvik Team Sheets contains duplicate teams or NET ranks.")
    return df


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--output", required=True, help="Destination CSV path")
    parser.add_argument(
        "--headless",
        action="store_true",
        default=os.getenv("TORVIK_HEADLESS", "0").lower() in {"1", "true", "yes"},
        help="Run Chromium headless",
    )
    args = parser.parse_args()

    output_path = Path(args.output)
    output_path.parent.mkdir(parents=True, exist_ok=True)

    html = None
    last_error = None
    for attempt in range(len(RETRY_DELAYS_SECONDS) + 1):
        try:
            print(
                f"Torvik retrieval attempt {attempt + 1}/"
                f"{len(RETRY_DELAYS_SECONDS) + 1}...",
                flush=True,
            )
            html = fetch_page(args.headless, output_path)
            df = parse_and_validate(html)
            break
        except Exception as exc:
            last_error = exc
            if attempt >= len(RETRY_DELAYS_SECONDS):
                break
            delay = RETRY_DELAYS_SECONDS[attempt]
            print(
                f"Torvik attempt {attempt + 1} failed: {exc}\n"
                f"Waiting {delay} seconds before retrying with a fresh browser...",
                flush=True,
            )
            time.sleep(delay)

    if html is None or last_error is not None and "df" not in locals():
        raise RuntimeError(
            f"Torvik retrieval failed after {len(RETRY_DELAYS_SECONDS) + 1} attempts. "
            f"Last error: {last_error}"
        )

    # Write to a temporary file first so an interrupted refresh never damages
    # a previously saved, valid daily snapshot.
    temp_path = output_path.with_suffix(output_path.suffix + ".tmp")
    df.to_csv(temp_path, index=False, encoding="latin-1")
    temp_path.replace(output_path)
    print(f"Saved {len(df)} validated Torvik teams to {output_path}", flush=True)


if __name__ == "__main__":
    main()
