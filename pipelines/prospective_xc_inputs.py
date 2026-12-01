"""Manual input-only observation recorder. No fitted-model or publication imports."""
from __future__ import annotations

import argparse
import hashlib
import io
import json
import os
from pathlib import Path
import re
import tarfile
from datetime import datetime
from urllib.parse import parse_qs, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener

from pipelines import model_run_evidence as evidence
from pipelines.model_capture_crypto import recipient, seal

COHORTS = {
    "dec4-classic-observation": ("52093", "2026-12-04", "Classic", "Distance_C_Ind"),
    "jan29-freestyle-candidate": ("52139", "2027-01-29", "Free", "Distance_F_Ind"),
}
SCHEMA = Path(__file__).with_suffix(".schema.json")
LIMIT = 2 * 1024 * 1024


def validate_url(url):
    u = urlsplit(url)
    allowed = {"www.fis-ski.com", "medias1.fis-ski.com", "medias2.fis-ski.com", "medias3.fis-ski.com", "medias4.fis-ski.com"}
    if u.scheme != "https" or u.hostname not in allowed or u.port not in (None, 443) or u.username or u.password or u.fragment:
        raise ValueError("Unapproved source URL")
    return url


class SourceRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        validate_url(newurl)
        return super().redirect_request(req, fp, code, msg, headers, newurl)


def fetch(url):
    validate_url(url)
    started = evidence.utc_now()
    with build_opener(SourceRedirect()).open(Request(url, headers={"User-Agent": "NordicNumbers-input-observer/1"}), timeout=25) as response:
        validate_url(response.url)
        data = response.read(LIMIT + 1)
        if len(data) > LIMIT or response.status != 200:
            raise ValueError("Source response unavailable or too large")
        return data, {"requested_url": url, "response_url": response.url, "http_status": response.status,
                      "observed_from": started, "observed_at": evidence.utc_now(), "clock_status": "producer_clock",
                      "body_sha256": hashlib.sha256(data).hexdigest()}


def valid_timestamp(value):
    if value is None:
        return
    d = datetime.fromisoformat(value.replace("Z", "+00:00"))
    if d.tzinfo is None or d.utcoffset() is None:
        raise ValueError("Timezone required for requested cutoff")


def validate_request(request):
    required = {"schema_id", "run_id", "cohort", "declared_stage", "declared_target", "requested_information_cutoff", "recipient_sha256", "roster_url", "identity_mapping", "inputs"}
    if set(request) != required or request["schema_id"] != "nordicnumbers.prospective-input-request/v1":
        raise ValueError("Closed request schema required")
    evidence.safe_run_id(request["run_id"])
    if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9:_-]*", request["run_id"]):
        raise ValueError("Recorder run IDs exclude dots")
    if request["cohort"] not in COHORTS or not re.fullmatch(r"[0-9a-f]{64}", request["recipient_sha256"]):
        raise ValueError("Unknown cohort or recipient digest")
    for name in ("declared_stage", "declared_target"):
        if request[name] is not None and (not isinstance(request[name], str) or not re.fullmatch(r"[a-z][a-z0-9_-]{0,63}", request[name])):
            raise ValueError("Invalid declared stage/target")
    valid_timestamp(request["requested_information_cutoff"])
    if request["roster_url"] is not None:
        validate_url(request["roster_url"])
    mapping = request["identity_mapping"]
    if mapping is not None and (not isinstance(mapping, dict) or set(mapping) != {"path", "revision", "sha256"}):
        raise ValueError("Mapping path, revision and digest required")
    if not isinstance(request["inputs"], list) or len(request["inputs"]) > 12:
        raise ValueError("Bounded input list required")
    names = set()
    for item in request["inputs"] + ([mapping] if mapping else []):
        keys = {"name", "role", "path", "revision", "sha256"} if item is not mapping else {"path", "revision", "sha256"}
        if not isinstance(item, dict) or set(item) != keys or not re.fullmatch(r"[0-9a-f]{64}", item["sha256"]) or not isinstance(item["revision"], str) or not item["revision"]:
            raise ValueError("Exact input hash/revision required")
        if item is not mapping:
            if item["role"] not in {"code", "history", "schedule", "identity"} or not re.fullmatch(r"[a-z][a-z0-9_-]{0,63}", item["name"]) or item["name"] in names:
                raise ValueError("Unique bounded input role/name required")
            names.add(item["name"])
        if not isinstance(item["path"], str) or not item["path"]:
            raise ValueError("Input path required")


def hash_input(item, limit=64 * 1024 * 1024):
    path = Path(item["path"])
    if path.is_symlink() or not path.is_file() or path.stat().st_size > limit:
        raise ValueError("Input unavailable or too large")
    actual = evidence.digest(path)
    if actual != item["sha256"]:
        raise ValueError("Input digest mismatch")
    return {**item, "sha256": actual, "hash_observed_at": evidence.utc_now(), "availability_at": None}


def mapping_bytes(item):
    receipt = hash_input(item, LIMIT)
    data = Path(item["path"]).read_bytes()
    if hashlib.sha256(data).hexdigest() != receipt["sha256"]:
        raise ValueError("Mapping changed while reading")
    rows = json.loads(data)
    required = {"source_namespace", "source_athlete_id", "canonical_namespace", "canonical_athlete_id"}
    if not isinstance(rows, list) or not rows:
        raise ValueError("Nonempty identity map required")
    seen = set()
    for row in rows:
        if not isinstance(row, dict) or set(row) != required or any(not isinstance(v, str) or not v for v in row.values()):
            raise ValueError("Lossless source-qualified string IDs required")
        key = (row["source_namespace"], row["source_athlete_id"])
        if key in seen:
            raise ValueError("Duplicate source identity")
        seen.add(key)
    return data, receipt


def event_facts(data, race_id, expected_date, technique):
    s = data.decode("utf-8")
    label = re.search(r'<option value="' + race_id + r'" selected[^>]*>(.*?)</option>', s, re.S)
    expected = f"Men's 10km Interval Start {technique}"
    if not label or expected not in label.group(1):
        raise ValueError("Official response event/format mismatch")
    date = re.search(r'data-date="([0-9-]+)"', s)
    clock = re.search(r'data-time="([^"]*)"', s)
    if not date or date.group(1) != expected_date:
        raise ValueError("Official response date mismatch")
    value = clock.group(1) if clock and re.fullmatch(r"[0-2][0-9]:[0-5][0-9]", clock.group(1)) else None
    return {"page_date": date.group(1), "page_clock": value, "page_clock_timezone": "unknown",
            "scheduled_start_utc": None, "actual_start_utc": None, "stage_target_verified": False}


def archive_bytes(files, context):
    out = io.BytesIO()
    with tarfile.open(fileobj=out, mode="w:gz") as archive:
        for name, data in {**files, "input-context.json": evidence.canonical(context)}.items():
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mode = 0o600
            archive.addfile(info, io.BytesIO(data))
    return out.getvalue()


def validate_public(summary):
    import jsonschema
    jsonschema.validate(summary, json.loads(SCHEMA.read_text()))
    evidence.public_safety(summary)


def collect(request, output, public_key, acquire=fetch):
    """Collect actual source bytes or explicit misses. Always unready for experiments."""
    validate_request(request)
    output = Path(output)
    resolved = output.resolve()
    if any((parent / ".git").exists() for parent in [resolved, *resolved.parents]):
        raise ValueError("Outputs must stay outside Git and website trees")
    # A newly created private directory only; never adopt an existing/symlink root.
    output.mkdir(mode=0o700, parents=False, exist_ok=False)
    os.chmod(output, 0o700)
    race_id, date, technique, route = COHORTS[request["cohort"]]
    url = f"https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid={race_id}"
    attempts = [{"role": role, "status": "pending"} for role in ["event_page", "roster", "identity_mapping", "input_hashes", "encryption"]]
    source_files = {name: evidence.digest(Path(__file__).parent / name) for name in ["prospective_xc_inputs.py", "prospective_xc_inputs.schema.json", "model_capture_crypto.py", "model_run_evidence.py"]}
    facts = {"page_date": None, "page_clock": None, "page_clock_timezone": "unknown", "scheduled_start_utc": None, "actual_start_utc": None, "stage_target_verified": False}
    summary = {"schema_id": "nordicnumbers.prospective-input-summary/v1", "content_kind": "inputs_only",
               "run_id": request["run_id"], "cohort": request["cohort"], "source_namespace": "FIS:CC", "source_event_id": race_id,
               "route": route, "source_url": url, "stage_target_status": "declared_or_missing_not_verified",
               "request_sha256": evidence.hash_value(request), "recorder_source_sha256": evidence.hash_value(source_files), "status": "inputs_only_unready", "ready": False,
               "model_execution_enabled": False, "publication_disabled": True, "independent_retention": None,
               "history_availability": "unknown", "rating_chronology": "unknown", "registration": "not_approved",
               "requested_information_cutoff": request["requested_information_cutoff"], "cutoff_status": "requested_not_independently_frozen",
               "source_observed_at": None, "clock_status": "producer_clock", "local_written_at": None,
               "event_body_sha256": None, "roster_body_sha256": None, "mapping_sha256": None, "input_set_sha256": None,
               "encrypted_artifact_sha256": None, "recipient_sha256": request["recipient_sha256"], "facts": facts, "attempts": attempts}
    # Safe bootstrap exists before network/file operations. No raw fields are public.
    validate_public(summary)
    evidence.write(output / "summary.json", summary)
    files = {}
    context = {"content_kind": "inputs_only", "request": request, "observations": [], "inputs": [], "recorder_source_files": source_files, "attempts": attempts[:4]}
    try:
        recipient(public_key)
        if evidence.digest(Path(public_key)) != request["recipient_sha256"]:
            raise ValueError("Recipient not matching requested digest")
    except Exception:
        for attempt in attempts:
            attempt["status"] = "blocked"
        summary["status"] = "acquisition_failed_unready"
    else:
        def stage(index, action):
            try:
                action()
                attempts[index]["status"] = "collected"
            except Exception as error:
                attempts[index]["status"] = "failed"
                # Only encrypted context retains details; public has closed statuses.
                context.setdefault("errors", []).append({"role": attempts[index]["role"], "error_class": type(error).__name__})
        def event():
            data, receipt = acquire(url)
            files["official-event.html"] = data
            context["observations"].append(receipt)
            summary["event_body_sha256"] = hashlib.sha256(data).hexdigest()
            summary["source_observed_at"] = receipt["observed_at"]
            facts.update(event_facts(data, race_id, date, technique))
        stage(0, event)
        if request["roster_url"] is None:
            attempts[1]["status"] = "missing"
        else:
            def roster():
                data, receipt = acquire(request["roster_url"])
                files["claimed-roster-source.bin"] = data
                context["observations"].append(receipt)
                summary["roster_body_sha256"] = hashlib.sha256(data).hexdigest()
                # Acquired bytes do not certify official roster/event/completeness.
            stage(1, roster)
        if request["identity_mapping"] is None:
            attempts[2]["status"] = "missing"
        else:
            def mapping():
                data, receipt = mapping_bytes(request["identity_mapping"])
                files["identity-map.json"] = data
                context["mapping_receipt"] = receipt
                summary["mapping_sha256"] = receipt["sha256"]
            stage(2, mapping)
        if not request["inputs"]:
            attempts[3]["status"] = "missing"
        else:
            def inputs():
                # Every requested file gets a result even if an earlier one fails.
                failed = False
                for item in request["inputs"]:
                    try:
                        context["inputs"].append({"status": "hashed", **hash_input(item)})
                    except Exception as error:
                        context["inputs"].append({**item, "status": "failed", "error_class": type(error).__name__})
                        failed = True
                summary["input_set_sha256"] = evidence.hash_value(context["inputs"])
                if failed:
                    raise ValueError("Some input hashes failed")
            stage(3, inputs)
        # Preserve available bytes regardless of failed source steps; no plaintext fallback.
        try:
            envelope = seal(archive_bytes(files, context), public_key, request["run_id"])
            evidence.write(output / "private-inputs.nncapture", envelope)
            os.chmod(output / "private-inputs.nncapture", 0o600)
            summary["encrypted_artifact_sha256"] = evidence.digest(output / "private-inputs.nncapture")
            attempts[4]["status"] = "collected"
        except Exception:
            attempts[4]["status"] = "failed"
        if any(a["status"] == "failed" for a in attempts):
            summary["status"] = "acquisition_failed_unready"
    summary["local_written_at"] = evidence.utc_now()
    evidence.write(output / "attempt-ledger.json", {"schema_id": "nordicnumbers.prospective-input-attempts/v1", "content_kind": "inputs_only", "run_id": request["run_id"], "attempts": attempts})
    # Validation/projection is after encryption, so its failure cannot lose raw retention.
    validate_public(summary)
    evidence.write(output / "summary.json", summary)
    index = {"schema_id": "nordicnumbers.prospective-input-index/v1", "content_kind": "inputs_only", "independent_retention": None,
             "files": {name: evidence.digest(output / name) for name in ["summary.json", "attempt-ledger.json", "private-inputs.nncapture"] if (output / name).is_file()}}
    evidence.write(output / "index.json", index)
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--request", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--recipient", type=Path, default=Path(".github/model-capture-recipient.pem"))
    args = parser.parse_args()
    try:
        result = collect(json.loads(args.request.read_text()), args.output, args.recipient)
    except Exception:
        print("Input recorder failed; no model execution or plaintext fallback.")
        return 2
    print(json.dumps({"status": result["status"], "ready": False, "model_execution_enabled": False}))
    return 0 if result["status"] == "inputs_only_unready" else 2


if __name__ == "__main__":
    raise SystemExit(main())
