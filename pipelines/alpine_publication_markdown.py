"""Render the canonical Hugo page for validated Alpine race predictions."""

from __future__ import annotations

from datetime import date
import html


def publication_markdown(logical_date: date, genders: list[str], identity_quality: dict | None = None, component_scope: dict | None = None) -> bytes:
    labels = {"men": "Men", "ladies": "Ladies"}
    date_key = logical_date.strftime("%Y%m%d")
    lines = [
        "---",
        f'title: "Race Picks for {logical_date.strftime("%m/%d/%Y")}"',
        f"date: {logical_date.isoformat()}T00:00:00+00:00",
        "draft: false",
        'tags: ["predictions", "skiing", "race-picks"]',
        "---",
        "",
        (
            "*See [Race Picks Methodology](/post/alpine/methods/race-picks/) for "
            "details on how these predictions are generated.*"
        ),
        "",
        "## Alpine",
    ]
    if component_scope:
        for event in component_scope.get("pending_rating_events", []):
            label = "Men" if event["Sex"] == "M" else "Ladies"
            lines.extend(["", f"**Pending section — {label} · {html.escape(str(event['Distance']))}:** "
                          "dependent rating inputs are held. No native field was acquired or modeled for this section; "
                          "its athlete count and probabilities are unavailable. Independently qualified predictions follow."])
    if identity_quality:
        for event in identity_quality["events"]:
            label = "Men" if event["sex"] == "M" else "Ladies"
            lines.extend(["", f"{label} · {event['discipline']} (FIS {event['race_id']}): "
                          f"{event['modeled_athletes']} of {event['official_athletes']} official-source athletes modeled; "
                          f"{event['unknown_omissions']} omitted with unresolved identities. "
                          "Probabilities are conditional on the identified pool. Omitted athletes have unknown probabilities; "
                          "they are not marked out or assigned zero."])
            if event.get("as_of"):
                lines.append(f"Source/as-of: {event['as_of']}. Coverage: "
                             + ("unavailable; no usable prediction field." if not event['modeled_athletes']
                                else "partial" if event['unknown_omissions'] else "complete") + ".")
            for row in event.get("excluded_identities", []):
                # Native facts are retained for review, never guessed canonical IDs.
                name = html.escape(str(row['fis_name'])).replace("[", "&#91;").replace("]", "&#93;")
                lines.append(f"- Pending review: {name} (FIS native {row['fis_competitor_id']}): {row['reason']}.")
    for gender in genders:
        lines.extend(
            [
                "",
                f"### {labels[gender]}",
                "",
                "#### Position Probabilities",
                "",
                (
                    "{{< alpine/datatable "
                    f'"alpine/drafts/race-picks/{date_key}/'
                    f'{gender}_position_probabilities" >}}}}'
                ),
            ]
        )
    return ("\n".join(lines) + "\n").encode()
