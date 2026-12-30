"""Shared direct Tour point and immutable-output contracts.
Extracted from the reviewed private vertical; no multi-target admission path.
"""
import hashlib, bisect, json, os, re, tempfile, stat
from datetime import datetime, timezone
from decimal import Decimal, InvalidOperation
from fractions import Fraction
from pathlib import Path
from pipelines.cross_country_fantasy_optimizer import _sex_frontier
class Held(ValueError):
    """An incomplete or unsupported contract cannot produce a recommendation."""

def canonical(value):
    return (json.dumps(value, sort_keys=True, ensure_ascii=False,
                       allow_nan=False, separators=(",", ":")) + "\n").encode()

def bounded_bytes(path, limit):
    path = Path(path)
    before = path.lstat()
    if not stat.S_ISREG(before.st_mode) or before.st_size > limit:
        raise Held("nonregular or oversized product")
    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    try:
        opened = os.fstat(fd)
        if (opened.st_dev, opened.st_ino, opened.st_size) != (before.st_dev, before.st_ino, before.st_size) or not stat.S_ISREG(opened.st_mode):
            raise Held("product changed during admission")
        with os.fdopen(fd, "rb", closefd=False) as handle:
            content = handle.read(limit + 1)
        after = os.fstat(fd)
        if len(content) != opened.st_size or len(content) > limit or (after.st_size, after.st_mtime_ns, after.st_ctime_ns) != (opened.st_size, opened.st_mtime_ns, opened.st_ctime_ns):
            raise Held("product changed during bounded read")
        return content
    finally:
        os.close(fd)

def number(value):
    if isinstance(value, bool):
        raise Held("boolean numeric value")
    try:
        n = Decimal(str(value))
    except (InvalidOperation, ValueError) as exc:
        raise Held("invalid numeric value") from exc
    if not n.is_finite() or n < 0:
        raise Held("nonfinite or negative value")
    return n

def text(value):
    if not isinstance(value, str) or not value or len(value) > 160 or re.search(r"[\x00-\x1f\x7f]", value):
        raise Held("missing, untyped or oversized identity")
    return value

def utc(value):
    # Preserve exact microseconds across controller, ROOT lease and retained
    # capture timestamps. Only explicit UTC is admitted; never truncate/round.
    if not isinstance(value, str) or not re.fullmatch(
            r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d{1,6})?(?:Z|\+00:00)", value):
        raise Held("full UTC timestamp required")
    try:
        return datetime.fromisoformat(value.replace("Z", "+00:00"))
    except ValueError as exc:
        raise Held("invalid timestamp") from exc

def keyed(rows, key, *, allow_empty=False):
    if not isinstance(rows, list) or not (0 if allow_empty else 1) <= len(rows) <= 500:
        raise Held("empty or oversized field")
    result = {}
    for row in rows:
        identity = text(row[key])
        if identity in result:
            raise Held("duplicate identity")
        result[identity] = row
    return result

def expected_award(outcomes, rules):
    """Exact mass/count semantics, then the bound official shared-rank award."""
    scale = [number(x) for x in rules["rank_awards"]]
    if not 1 <= len(scale) <= 100 or any(a < b for a,b in zip(scale,scale[1:])):
        raise Held("missing or unordered rank scale")
    if rules["tie_policy"] != "official_shared_rank" or rules["nonfinish_award"] != "0":
        raise Held("unbound tie/nonfinish policy")
    if not isinstance(outcomes,list) or not 1 <= len(outcomes) <= 1000:
        raise Held("missing or oversized distribution")
    mass, expectation = Fraction(0), Fraction(0)
    for outcome in outcomes:
        if "count" in outcome or "simulations" in outcome:
            count,size=outcome.get("count"),outcome.get("simulations")
            if "probability" in outcome or type(count) is not int or type(size) is not int or not 0 <= count <= size or not 1 <= size <= 1000000:
                raise Held("invalid conserved count/denominator")
            probability=Fraction(count,size)
        else:probability=Fraction(number(outcome["probability"]))
        if probability > 1:raise Held("probability exceeds one")
        mass += probability
        status=outcome["status"];rank=outcome["rank"];tied=outcome["tied"]
        if status in ("DNS","DNF","DSQ","UNCLASSIFIED"):
            if rank is not None or type(tied) is not int or tied != 0:raise Held("unclassified actor has rank")
            award=Decimal(0)
        elif status=="FINISHED":
            if type(rank) is not int or rank < 1 or type(tied) is not int or not 1 <= tied <= 500:raise Held("invalid official rank/tie")
            award=scale[rank-1] if rank <= len(scale) else Decimal(0)
        else:raise Held("unknown status: do not silently award zero")
        expectation += probability*Fraction(award)
    if mass != 1:raise Held("distribution mass is not exactly one")
    # Only serialization/optimizer arithmetic rounds; exact mass is never rounded.
    return Decimal(expectation.numerator)/Decimal(expectation.denominator)

def validate_coverage(coverage,field,cutoff, *, expected_fixture=True):
    if not isinstance(coverage,dict) or coverage.get("fixture") is not expected_fixture or set(coverage.get("by_sex",{}))!={"M","L"} or coverage.get("probability_scope")!="CONDITIONAL_ON_INCLUDED_ACTORS_CLASSIFYING":
        raise Held("missing declared partial-field coverage")
    identity_sources=coverage.get("identity_sources",{})
    if set(identity_sources)!={"legacy_registry_sha256","unified_registry_sha256","game_relation_sha256"} or any(not isinstance(v,str) or not re.fullmatch(r"[0-9a-f]{64}",v) for v in identity_sources.values()):raise Held("coverage registry/game source binding missing")
    for sex,c in coverage["by_sex"].items():
        if c.get("field_source") not in ("OFFICIAL","SOCIAL_ESTIMATED","MAX_SEASON_ESTIMATED","PROVISIONAL_TOP50_ELO") or type(c.get("estimated")) is not bool or c["estimated"]!=(c["field_source"]!="OFFICIAL"):
            raise Held("coverage source tier mismatch")
        if not c.get("source_url") or utc(c["source_as_of"])>cutoff or not re.fullmatch(r"[0-9a-f]{64}",c.get("source_sha256","")) or not re.fullmatch(r"[0-9a-f]{64}",c.get("model_query_sha256","")):
            raise Held("coverage provenance missing/postcutoff")
        for key in ("original_count","included_count","excluded_count"):
            if type(c.get(key)) is not int or c[key]<0:raise Held("invalid coverage counter")
        originals=c.get("original_native_ids");included=c.get("included");excluded=c.get("excluded")
        if not isinstance(originals,list) or not isinstance(included,list) or not isinstance(excluded,list) or c["original_count"]!=len(originals) or c["included_count"]!=len(included) or c["excluded_count"]!=len(excluded) or len(originals)!=len(included)+len(excluded) or len(originals)!=len(set(originals)):
            raise Held("coverage count/partition mismatch")
        native=[r["source_native_id"] for r in included+excluded]
        if len(native)!=len(set(native)) or set(native)!=set(originals):raise Held("coverage native partition mismatch")
        for row in excluded:
            text(row["source_native_id"]);text(row["name"]);text(row["reason"])
        supplied=[(text(a["model_id"]),text(a["athlete_id"])) for a in field if a["sex"]==sex]
        covered=[(text(a["model_id"]),text(a["athlete_id"])) for a in included]
        if not covered or len(covered)!=len(set(covered)) or set(covered)!=set(supplied):raise Held("coverage differs from actual modeled field")
    return coverage

def optimize_rows(rows, *, budget, max_per_sex):
    """Use the existing at-most knapsack frontier; combine the two sex pools.

    The ordinary weekend wrapper requires exactly eight per sex. Tour's public
    selection metadata says MAXIMUM eight, so use the already-maintained
    at_most=True frontier rather than inventing dummy athletes or padding teams.
    """
    pools = {sex: [r for r in rows if r["sex"] == sex] for sex in ("M", "L")}
    frontiers = {sex: _sex_frontier(pool, objective_field="total_points", athletes_per_sex=max_per_sex, budget=budget, at_most=True)
                 for sex, pool in pools.items()}
    ladies_costs = sorted(frontiers["L"])
    best = None
    for men_cost, men in frontiers["M"].items():
        index = bisect.bisect_right(ladies_costs, budget - men_cost) - 1
        if index < 0:
            continue
        ladies_cost = ladies_costs[index]
        ladies = frontiers["L"][ladies_cost]
        selected = [pools["M"][i] for i in men.selected] + [pools["L"][i] for i in ladies.selected]
        key = (-(men.value + ladies.value), men_cost + ladies_cost,
               tuple(sorted(r["fis_code"] for r in selected)))
        if best is None or key < best[0]:
            best = (key, selected)
    if best is None:
        raise Held("no feasible roster")
    return best[1], -best[0][0], best[0][1]

def persist(path, content):
    """Immutable/idempotent installation, including file and directory fsync."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists():
        if bounded_bytes(path, 2 * 1024**2) == content:
            return
        raise Held("output collision: existing result preserved")
    fd, temporary = tempfile.mkstemp(prefix=".tour-", dir=path.parent)
    try:
        with os.fdopen(fd, "wb") as handle:
            handle.write(content)
            handle.flush()
            os.fsync(handle.fileno())
        try:
            os.link(temporary, path)  # O_EXCL semantics; never replace a result.
        except FileExistsError:
            if bounded_bytes(path, 2 * 1024**2) != content:
                raise Held("concurrent output collision")
        directory = os.open(path.parent, os.O_RDONLY)
        try:
            os.fsync(directory)
        finally:
            os.close(directory)
    finally:
        os.unlink(temporary)
