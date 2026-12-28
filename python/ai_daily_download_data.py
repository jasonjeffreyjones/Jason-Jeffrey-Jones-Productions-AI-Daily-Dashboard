#!/usr/bin/python3
"""Download and validate the cumulative AI Daily Qualtrics export for cron."""

from contextlib import contextmanager
import csv
import datetime
from email.utils import parsedate_to_datetime
import io
from itertools import chain, islice
import logging
import os
from pathlib import Path
import random
import signal
import socket
import sys
import tempfile
import threading
import time
import zipfile
import zlib

import requests
from dotenv import load_dotenv

BASE_DIR = Path.home() / "ai-daily"
CSV_NAME = "Daily AI Support.csv"
# Keep in sync with R/wrangle-qualtrics.R.
REQUIRED_COLUMNS = {
    "consent", "Finished", "PROLIFIC_PID", "StartDate", "primary_response",
    "text_response", "risk_self_report", "generalized_trust", "Q1", "Q2",
}
MAX_ATTEMPTS = 9
RUN_TIMEOUT = 90 * 60
POLL_TIMEOUT = 15 * 60
RETRY_STATUSES = {429, 500, 502, 503, 504}
log = logging.getLogger(__name__)


class DownloadError(Exception):
    """An actionable error safe to write to the cron log."""


class RetryableError(DownloadError):
    def __init__(self, message, retry_after=0):
        super().__init__(message)
        self.retry_after = retry_after


def seconds_left(deadline, stage):
    remaining = deadline - time.monotonic()
    if remaining <= 0:
        raise DownloadError(f"{stage}: time limit reached")
    return remaining


@contextmanager
def request_limit(seconds):
    # Requests' read timeout measures inactivity. A slow trickle of bytes can
    # otherwise keep a call open past the deadline on the Linux cron host.
    if (
        not hasattr(signal, "setitimer")
        or threading.current_thread() is not threading.main_thread()
        or signal.getitimer(signal.ITIMER_REAL)[0]
    ):
        yield
        return

    def expired(signum, frame):
        raise DownloadError("time limit reached during request")

    previous = signal.signal(signal.SIGALRM, expired)
    try:
        signal.setitimer(signal.ITIMER_REAL, seconds)
        yield
    finally:
        signal.setitimer(signal.ITIMER_REAL, 0)
        signal.signal(signal.SIGALRM, previous)


def retry_after_seconds(value):
    if not value:
        return 0
    try:
        return max(0, int(value))
    except ValueError:
        try:
            return max(0, parsedate_to_datetime(value).timestamp() - time.time())
        except (TypeError, ValueError, OverflowError):
            return 0


def api_value(response, field, token):
    """Read only the expected field and allowlisted Qualtrics error details."""
    if field is None and response.status_code == 200:
        # Stream binary files directly. Some errors arrive as JSON with HTTP 200.
        if "json" not in response.headers.get("Content-Type", "").lower():
            return None
    try:
        body = response.json()
    except ValueError:
        body = None
    if not isinstance(body, dict):
        body = {}
    meta = body.get("meta")
    meta = meta if isinstance(meta, dict) else {}
    error = meta.get("error")
    result = body.get("result")

    def safe(value):
        if not isinstance(value, str):
            return ""
        return " ".join(value.replace(token, "[redacted]").split())[:300]

    context = f"HTTP {response.status_code} requestId={safe(meta.get('requestId')) or 'unknown'}"
    if not 200 <= response.status_code < 300 or error:
        details = ""
        if isinstance(error, dict):
            details = f"{safe(error.get('errorCode'))} {safe(error.get('errorMessage'))}".strip()
        message = f"{context}: {details or 'no Qualtrics error details'}"
        if response.status_code in RETRY_STATUSES:
            raise RetryableError(message, retry_after_seconds(response.headers.get("Retry-After")))
        raise DownloadError(message)

    if field is None:
        raise DownloadError(f"{context}: expected ZIP download")
    if not isinstance(result, dict):
        raise DownloadError(f"{context}: expected a JSON object containing result")
    value = result.get(field)
    if not isinstance(value, str) or not value.strip():
        raise DownloadError(f"{context}: missing or invalid result.{field}")
    if field == "status":
        if value in ("failed", "cancelled", "canceled"):
            info = result.get("info") or result.get("error")
            reason = safe(info)
            if isinstance(info, dict):
                reason = safe(info.get("reason") or info.get("message") or info.get("errorMessage"))
            raise DownloadError(f"{context}: export {value} {reason}".rstrip())
        if value not in ("complete", "in progress", "inProgress", "pending"):
            raise DownloadError(f"{context}: unexpected export status")
    return value


def csv_summary(stream):
    reader = csv.reader(stream, strict=True)
    header = next(reader, [])
    missing = REQUIRED_COLUMNS.difference(header)
    if missing:
        raise DownloadError("Missing CSV columns: " + ", ".join(sorted(missing)))
    start, finished, consent = map(header.index, ("StartDate", "Finished", "consent"))

    # Qualtrics normally includes labels and import IDs after the column names.
    first = list(islice(reader, 2))
    if len(first) == 2 and len(first[1]) > start and "ImportId" in first[1][start]:
        first = []
    total = eligible = 0
    latest = None
    for row in chain(first, reader):
        if not row:
            continue
        if len(row) != len(header):
            raise DownloadError(f"Invalid CSV row width at line {reader.line_num}")
        total += 1
        if row[finished] == "1" and row[consent] == "Consent to continue":
            eligible += 1
            try:
                date = datetime.date.fromisoformat(row[start][:10])
            except ValueError:
                raise DownloadError(f"Invalid StartDate at line {reader.line_num}") from None
            if latest is None or date > latest:
                latest = date
    if not eligible:
        raise DownloadError("No completed, consenting responses in CSV")
    return total, eligible, latest


def validate_archive(path):
    if not path.stat().st_size:
        raise RetryableError("Empty download")
    try:
        with zipfile.ZipFile(path) as archive:
            if archive.testzip() is not None:
                raise RetryableError("ZIP failed CRC verification")
            if archive.namelist().count(CSV_NAME) != 1:
                raise DownloadError(f"Expected exactly one {CSV_NAME} in ZIP")
            with archive.open(CSV_NAME) as raw, io.TextIOWrapper(
                raw, encoding="utf-8-sig", newline=""
            ) as stream:
                return csv_summary(stream)
    except (zipfile.BadZipFile, EOFError, zlib.error) as exc:
        raise RetryableError(f"Corrupt ZIP ({type(exc).__name__})") from None
    except (csv.Error, UnicodeError, RuntimeError) as exc:
        raise DownloadError(f"Cannot read exported CSV ({type(exc).__name__})") from None


def compare_count(destination, total):
    snapshots = destination.parent.glob("qualtrics-download-????-??-??.zip")
    previous = max((p for p in snapshots if p < destination), default=None)
    if not previous:
        return
    try:
        previous_total, _, _ = validate_archive(previous)
    except (DownloadError, OSError):
        log.warning("Could not compare with previous archive %s", previous.name)
        return
    if total <= previous_total:
        log.warning("Response count %s from %d to %d since %s",
                    "unchanged" if total == previous_total else "decreased",
                    previous_total, total, previous.name)


def save_download(response, destination, deadline):
    # Same filesystem for atomic replacement. Never expose a partial snapshot to R.
    with tempfile.TemporaryDirectory(dir=destination.parent, prefix=".qualtrics-") as tmp:
        partial = Path(tmp) / "download.part"
        with partial.open("wb") as output:
            for chunk in response.iter_content(chunk_size=8192):
                seconds_left(deadline, "Download")
                output.write(chunk)
        total, eligible, latest = validate_archive(partial)
        compare_count(destination, total)
        seconds_left(deadline, "Download")
        partial.replace(destination)
        log.info("Saved %s: %d responses, %d completed and consenting, latest observation %s",
                 destination.name, total, eligible, latest)


def connection_not_established(exc):
    # A lost POST response may mean the export was already created.
    while exc is not None:
        if isinstance(exc, (requests.ConnectTimeout, ConnectionRefusedError, socket.gaierror)):
            return True
        exc = exc.__context__
    return False


def request(stage, url, headers, deadline, *, payload=None, destination=None):
    """Retry just the failing stage, preserving the existing export job."""
    creating = payload is not None
    downloading = destination is not None
    for attempt in range(1, MAX_ATTEMPTS + 1):
        remaining = seconds_left(deadline, stage)
        try:
            with request_limit(remaining), requests.request(
                "POST" if creating else "GET", url, headers=headers, json=payload,
                stream=downloading, allow_redirects=False,
                timeout=(min(10, remaining), min(120 if downloading else 60, remaining)),
            ) as response:
                seconds_left(deadline, stage)
                field = "id" if creating else "status"
                value = api_value(response, None if downloading else field, headers["X-API-TOKEN"])
                if downloading:
                    return save_download(response, destination, deadline)
                return value
        except RetryableError as exc:
            failure = exc
        except DownloadError as exc:
            raise DownloadError(f"{stage}: {exc}") from None
        except requests.RequestException as exc:
            # Never log raw request exceptions, URLs, headers or response bodies.
            reason = type(exc).__name__
            if creating and not connection_not_established(exc):
                raise DownloadError(
                    f"{stage}: {reason}, POST outcome unknown, avoiding duplicate export"
                ) from None
            if not isinstance(exc, (requests.Timeout, requests.ConnectionError,
                                    requests.exceptions.ChunkedEncodingError,
                                    requests.exceptions.ContentDecodingError)):
                raise DownloadError(f"{stage}: {reason}") from None
            failure = RetryableError(reason)

        log.warning("%s attempt %d/%d: %s", stage, attempt, MAX_ATTEMPTS, failure)
        if attempt == MAX_ATTEMPTS:
            raise DownloadError(f"{stage}: exhausted {MAX_ATTEMPTS} attempts")
        backoff = min(60 * 2 ** (attempt - 1), 900) + random.uniform(0, 5)
        delay = max(backoff, failure.retry_after)
        if delay >= seconds_left(deadline, stage):
            raise DownloadError(f"{stage}: retry would exceed time limit")
        log.info("%s retry in %.1f seconds", stage, delay)
        time.sleep(delay)


def download():
    deadline = time.monotonic() + RUN_TIMEOUT
    load_dotenv()
    required = ("QUALTRICS_BASE_URL", "QUALTRICS_API_TOKEN", "QUALTRICS_SURVEY_ID")
    missing = [key for key in required if not os.getenv(key, "").strip()]
    if missing:
        raise DownloadError("Missing configuration: " + ", ".join(missing))
    base_url = os.environ["QUALTRICS_BASE_URL"]
    headers = {"X-API-TOKEN": os.environ["QUALTRICS_API_TOKEN"], "Content-Type": "application/json"}
    payload = {"surveyId": os.environ["QUALTRICS_SURVEY_ID"], "format": "csv", "useLabels": True}
    job_id = request("Create export", base_url, headers, deadline, payload=payload)
    job_url = f"{base_url.rstrip('/')}/{job_id}"
    log.info("Export created, waiting for completion")
    poll_deadline = min(deadline, time.monotonic() + POLL_TIMEOUT)
    while request("Poll export", job_url, headers, poll_deadline) != "complete":
        time.sleep(min(10, seconds_left(poll_deadline, "Poll export")))

    log.info("Export complete, downloading ZIP")
    today = datetime.date.today().isoformat()
    destination = BASE_DIR / "data" / f"qualtrics-download-{today}.zip"
    request("Download", f"{job_url}/file", headers, deadline, destination=destination)


def main():
    log.info("Starting Qualtrics download")
    try:
        download()
    except DownloadError as exc:
        log.error("Qualtrics download failed: %s", exc)
        return 1
    except OSError as exc:
        log.error("Qualtrics download failed: %s (errno %s)", type(exc).__name__, exc.errno)
        return 1
    return 0


if __name__ == "__main__":
    formatter = logging.Formatter("%(asctime)s UTC %(levelname)s %(message)s", "%Y-%m-%d %H:%M:%S")
    formatter.converter = time.gmtime
    handler = logging.StreamHandler()
    handler.setFormatter(formatter)
    log.addHandler(handler)
    log.setLevel(logging.INFO)
    sys.exit(main())
