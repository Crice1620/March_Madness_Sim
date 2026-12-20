#!/usr/bin/env python3
"""Fetch the current Bart Torvik Team Sheets and save a validated daily CSV."""

from __future__ import annotations

import argparse
import os
from io import StringIO
from pathlib import Path

import pandas as pd
from playwright.sync_api import sync_playwright


REQUIRED_COLUMNS = {
    "Rk", "Team", "NET", "KPI", "SOR", "WAB", "Avg",
    "BPI", "KP", "TRK", "Avg.1", "Q1A", "Q1", "Q2", "Q1&2", "Q3", "Q4",
}


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--output", required=True, help="Destination CSV path")
    parser.add_argument(
        "--headless",
        action="store_true",
        default=os.getenv("TORVIK_HEADLESS", "0").lower() in {"1", "true", "yes"},
        help="Run Chromium headless (enabled in GitHub Actions for a controlled runner test)",
    )
    args = parser.parse_args()

    output_path = Path(args.output)
    output_path.parent.mkdir(parents=True, exist_ok=True)

    with sync_playwright() as p:
        browser = p.chromium.launch(
            headless=args.headless,
            args=["--disable-blink-features=AutomationControlled"],
        )
        try:
            context = browser.new_context(
                user_agent=(
                    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
                    "AppleWebKit/537.36 (KHTML, like Gecko) "
                    "Chrome/131.0.0.0 Safari/537.36"
                )
            )
            page = context.new_page()
            page.goto(
                "https://barttorvik.com/teamsheets.php",
                wait_until="domcontentloaded",
                timeout=60000,
            )
            try:
                page.wait_for_selector("table", timeout=30000)
                page.wait_for_function(
                    "() => document.querySelectorAll('table tr').length >= 300",
                    timeout=30000,
                )
            except Exception as exc:
                diagnostic_html = output_path.with_suffix(".page.html")
                diagnostic_png = output_path.with_suffix(".page.png")
                diagnostic_html.write_text(page.content(), encoding="utf-8")
                try:
                    page.screenshot(path=str(diagnostic_png), full_page=True)
                except Exception:
                    diagnostic_png = None
                body_text = page.locator("body").inner_text(timeout=5000)[:4000]
                diagnostic = (
                    f"TORVIK_PAGE_DIAGNOSTIC URL={page.url!r} "
                    f"TITLE={page.title()!r} BODY={body_text!r} "
                    f"HTML={diagnostic_html} SCREENSHOT={diagnostic_png}"
                )
                print(diagnostic, flush=True)
                raise RuntimeError(diagnostic) from exc
            html = page.content()
        finally:
            browser.close()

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

    # Remove repeated header rows that appear within the long HTML table.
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

    # Latin-1 matches the historical CSV exports already stored in the repository.
    df.to_csv(output_path, index=False, encoding="latin-1")
    print(f"Saved {len(df)} validated Torvik teams to {output_path}")


if __name__ == "__main__":
    main()
