#!/usr/bin/env python3
"""Fetch and validate Bart Torvik Team Sheets CSV and quad records."""

from __future__ import annotations

import argparse
import json
import os
import time
from io import StringIO
from pathlib import Path

import pandas as pd
from playwright.sync_api import sync_playwright


CSV_URL = "https://barttorvik.com/teamsheets.csv"
QUAD_URL = "https://barttorvik.com/columns_now.json"
RETRY_DELAYS_SECONDS = (15, 30, 60)

# The first eight JSON objects are paired team dictionaries:
# Quad 1 wins, Quad 1 losses, ..., Quad 4 wins, Quad 4 losses.
# The remaining objects contain schedule/opponent data and are not used.


def fetch_data(headless: bool, output_path: Path) -> tuple[str, str]:
    """Fetch both source files in one fresh headed/headless browser context."""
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
            page.goto("https://barttorvik.com/teamsheets.php",
                      wait_until="domcontentloaded", timeout=60000)

            csv_response = context.request.get(CSV_URL, timeout=60000)
            if not csv_response.ok:
                raise RuntimeError(
                    f"Team Sheets CSV request returned HTTP {csv_response.status}"
                )
            json_response = context.request.get(QUAD_URL, timeout=60000)
            if not json_response.ok:
                raise RuntimeError(
                    f"Quad JSON request returned HTTP {json_response.status}"
                )

            csv_text = (awaitable_bytes(csv_response.body())).decode(
                "latin-1", errors="replace"
            )
            json_text = (awaitable_bytes(json_response.body())).decode(
                "utf-8-sig", errors="replace"
            )
            return csv_text, json_text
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
                page_url, page_title = "https://barttorvik.com/teamsheets.php", "<unavailable>"
            diagnostic = (
                f"URL={page_url!r} TITLE={page_title!r} BODY={body_text!r} "
                f"HTML={diagnostic_html} SCREENSHOT={diagnostic_png}"
            )
            raise RuntimeError(f"{exc}; TORVIK_PAGE_DIAGNOSTIC {diagnostic}") from exc
        finally:
            browser.close()


def awaitable_bytes(value: bytes) -> bytes:
    """Keep response-body conversion explicit and easy to diagnose."""
    return value


def parse_and_validate(csv_text: str, json_text: str) -> pd.DataFrame:
    # The downloadable CSV has no header row:
    # Team, NET, KPI, SOR, Resume Avg, BPI, KP, TRK, Quality Avg, WAB.
    source = pd.read_csv(StringIO(csv_text), header=None, encoding_errors="replace")
    if source.shape[1] != 10:
        raise RuntimeError(
            f"Expected 10 columns in Torvik CSV; found {source.shape[1]}."
        )
    if not 300 <= len(source) <= 400:
        raise RuntimeError(
            f"Expected 300-400 Division I teams in Torvik CSV; found {len(source)}."
        )

    source.columns = [
        "Team", "NET", "KPI", "SOR", "Resume_Avg",
        "BPI", "KP", "TRK", "Quality_Avg", "WAB",
    ]
    source["Team"] = source["Team"].astype(str).str.strip()
    if source["Team"].eq("").any() or source["Team"].eq("nan").any():
        raise RuntimeError("Torvik CSV contains a blank team name.")
    if source["Team"].duplicated().any():
        raise RuntimeError("Torvik CSV contains duplicate team names.")

    numeric_columns = [
        "NET", "KPI", "SOR", "Resume_Avg", "BPI", "KP", "TRK",
        "Quality_Avg", "WAB",
    ]
    for column in numeric_columns:
        source[column] = pd.to_numeric(source[column], errors="coerce")
    if source[numeric_columns].isna().any().any():
        bad = source.loc[source[numeric_columns].isna().any(axis=1), "Team"].tolist()
        raise RuntimeError(f"Torvik CSV has missing/non-numeric metrics for: {bad[:10]}")
    if source["NET"].duplicated().any():
        raise RuntimeError("Torvik CSV contains duplicate NET ranks.")

    try:
        quad_json = json.loads(json_text)
    except json.JSONDecodeError as exc:
        raise RuntimeError(f"Could not parse Torvik quad JSON: {exc}") from exc
    if not isinstance(quad_json, list) or len(quad_json) < 14:
        raise RuntimeError(
            "Torvik quad JSON did not contain the expected 14 data objects."
        )

    team_names = set(source["Team"])
    quad_maps = []
    for index in list(range(8)) + [12, 13]:
        item = quad_json[index]
        if not isinstance(item, dict):
            raise RuntimeError(f"Torvik quad JSON object {index + 1} is not a team dictionary.")
        parsed = {}
        for team, value in item.items():
            try:
                number = int(value)
            except (TypeError, ValueError):
                raise RuntimeError(
                    f"Non-integer quad value for {team!r} in JSON object {index + 1}: {value!r}"
                )
            if number < 0:
                raise RuntimeError(
                    f"Negative quad value for {team!r} in JSON object {index + 1}."
                )
            parsed[str(team).strip()] = number
        if not parsed:
            raise RuntimeError(f"Torvik quad JSON object {index + 1} is empty.")
        unknown = set(parsed) - team_names
        if unknown:
            raise RuntimeError(
                f"Quad JSON object {index + 1} contains teams absent from CSV: "
                + ", ".join(sorted(unknown)[:10])
            )
        quad_maps.append(parsed)

    # The eight leading dictionaries are Q1-Q4 win/loss pairs. The final two
    # dictionaries (after four schedule lists) are the Q1A win/loss pair.
    # Build the same 17-column structure consumed by read_torvik_teamsheets().
    output = pd.DataFrame({
        "Rk": source["NET"].rank(method="first").astype(int),
        "Team": source["Team"],
        "NET": source["NET"],
        "KPI": source["KPI"],
        "SOR": source["SOR"],
        "WAB": source["WAB"],
        "Avg": source["Resume_Avg"],
        "BPI": source["BPI"],
        "KP": source["KP"],
        "TRK": source["TRK"],
        "Avg.1": source["Quality_Avg"],
    })

    quad_records = {}
    for quad in range(1, 5):
        wins_map = quad_maps[(quad - 1) * 2]
        losses_map = quad_maps[(quad - 1) * 2 + 1]
        wins = source["Team"].map(wins_map).fillna(0).astype(int)
        losses = source["Team"].map(losses_map).fillna(0).astype(int)
        quad_records[f"Q{quad}_Record"] = (
            wins.astype(str) + "-" + losses.astype(str)
        )
        quad_records[f"Q{quad}_wins"] = wins
        quad_records[f"Q{quad}_losses"] = losses

    q1a_wins = source["Team"].map(quad_maps[8]).fillna(0).astype(int)
    q1a_losses = source["Team"].map(quad_maps[9]).fillna(0).astype(int)
    output["Q1A"] = q1a_wins.astype(str) + "-" + q1a_losses.astype(str)
    output["Q1"] = quad_records["Q1_Record"]
    output["Q2"] = quad_records["Q2_Record"]
    output["Q1&2"] = (
        (quad_records["Q1_wins"] + quad_records["Q2_wins"]).astype(str)
        + "-"
        + (quad_records["Q1_losses"] + quad_records["Q2_losses"]).astype(str)
    )
    output["Q3"] = quad_records["Q3_Record"]
    output["Q4"] = quad_records["Q4_Record"]

    output = output[
        [
            "Rk", "Team", "NET", "KPI", "SOR", "WAB", "Avg",
            "BPI", "KP", "TRK", "Avg.1", "Q1A", "Q1", "Q2",
            "Q1&2", "Q3", "Q4",
        ]
    ]
    return output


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

    df = None
    last_error = None
    for attempt in range(len(RETRY_DELAYS_SECONDS) + 1):
        try:
            print(
                f"Torvik retrieval attempt {attempt + 1}/"
                f"{len(RETRY_DELAYS_SECONDS) + 1}...",
                flush=True,
            )
            csv_text, json_text = fetch_data(args.headless, output_path)
            df = parse_and_validate(csv_text, json_text)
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

    if df is None:
        raise RuntimeError(
            f"Torvik retrieval failed after {len(RETRY_DELAYS_SECONDS) + 1} attempts. "
            f"Last error: {last_error}"
        )

    # Atomic replacement protects a previously validated daily snapshot.
    temp_path = output_path.with_suffix(output_path.suffix + ".tmp")
    df.to_csv(temp_path, index=False, encoding="latin-1")
    temp_path.replace(output_path)
    print(
        f"Saved {len(df)} validated Torvik teams with Q1-Q4 records to {output_path}",
        flush=True,
    )


if __name__ == "__main__":
    main()
