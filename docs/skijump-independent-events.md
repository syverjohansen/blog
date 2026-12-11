# Independent ski-jumping event publication

`pipelines.skijump_event_predictions` gives each accepted schedule event its own
single-event schedule, official acquisition, normalization, unchanged shadow model,
and workbook parity check. Missing entries, unresolved identities and model failures
stay pending without suppressing another ready event. Simulation count, seed,
normalization rules and scientific model inputs follow the existing shadow contract.
Two events in the same category run separately, including team events.

The hosted workflow resolves Ski to an exact SHA and uses the triggering Blog SHA.
Publication runs that same Blog implementation against fresh main. It stages each
passed event independently; schedule, source HTML, entrant counts, normalization,
code pins, event category, model hash and workbook parity must agree. Detailed
errors remain in evidence artifacts; public pending text uses a generic status.
No new forecasts are acquired or published after their logical schedule date.

## Retention and output

- `events.json` records artifact-relative event report paths and each event's status.
- Each event retains its acquired and normalized evidence and failed model reports.
  Disposable source symlinks are removed before upload. Histories are prepared only
  when an event has an entry source; no-work runs read no histories or model body.
- JSON uses `fis-<native-id>-<workbook>.json` under the normal daily data directory.
- `race-picks/fragments/<date>/ski-jumping-events/<native-id>.md` holds one section;
  its adjacent JSON records event identity, entry basis, original source commits,
  model hash and accepted file hashes. Retention uses metadata, never Markdown text.
- The daily `ski-jumping.md` fragment assembles all persisted sections and current
  pending events. Adding a forecast preserves earlier accepted event bytes.
- A complete accepted event is retained without reacquisition or resimulation.
  Conflicting or incomplete evidence blocks that event. All candidate conflict and
  parity checks happen in scratch space before repository writes begin.

An old daily aggregate without event metadata requires reviewed migration before
adding event forecasts. Projected-to-official replacement also requires explicit
reviewed integration; reruns never replace an accepted forecast automatically.
The optional `--project-teams` hook lazily loads a separately integrated projected
team module. The hosted workflow runs official entries only.

## Event dates

The logical date selects the accepted schedule row. The section separately displays
its `Final_Date`. For example, the December 11 women’s roster event FIS 7824 has a
December 12 scheduled final: its section labels that final date, without claiming
a qualification-result forecast. The unavailable men’s team event FIS 7808 remains
pending while the women’s event can run.

## Local interface

Run outside both source repositories and supply exact source SHAs:

```sh
python3 -m pipelines.skijump_event_predictions run \
  --blog-root /checkout/blog --ski-root /checkout/ski \
  --output-root /scratch/sj-events --logical-date 2026-12-11 \
  --run-id local-review --n-simulations 250 --random-seed 20260210 \
  --blog-commit "$BLOG_SHA" --ski-commit "$SKI_SHA"
python3 -m pipelines.skijump_event_predictions stage \
  --artifact /scratch/sj-events --repository /checkout/blog \
  --report /scratch/sj-publication.json
```

`run` retains evidence and has publication disabled. `stage` writes guarded local
publication candidates; committing and pushing remain workflow responsibilities.
The fixture suite mocks external acquisition and R execution. It does not establish
that a live forecast has run successfully.
