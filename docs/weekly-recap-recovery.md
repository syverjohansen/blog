# Weekly recap publication and recovery

The November 30, 2026 recap had no workflow run. Its old `workflow_run` hook did not fire after the explicitly dispatched prediction chain. The repaired lifecycle explicitly dispatches from Monday team-prediction completion and also has an independent Monday schedule. Manual dispatch accepts the current UTC week's Monday, including recovery later in that week.

A recap requires successful, dated results receipts through Sunday for every eligible sport. Inputs are prepared outside the source checkout, with Monday/later rows excluded. Ski-jumping history comes from accepted `relay/excel365` results rather than its stale forecast cache. The input report records source hashes, row counts and latest result dates. Accepted source histories remain unchanged.

The current recap covers its existing four sports: Alpine, cross-country, ski jumping and biathlon. Every eligible sport must produce all validated artifacts before publication. Per-sport model logs and input/receipt reports are retained. A failed sport causes an incomplete-recap error rather than a silent partial post.

The daily supervisor now treats Monday's required recap as part of release completion: missing posts receive bounded recovery, active runs suppress duplicates, and the public page must contain the week dates and expected sport headings. Its checkout includes weekly recap posts for that check.

Recap runtime is pinned to the workflow's exact commit. Publication uses a separate checkout of main and copies only validated recap data and the post, so testing a repaired workflow branch cannot push its code commits into main. A feature-branch recovery can publish the requested recap while the lifecycle code remains in a reviewable PR.

Verification includes offline tests of dispatch wiring, date/receipt requirements, source immutability and accepted SJ input selection. Actual prepared histories for both sexes across all four sports reached November 29 before the November 30 recovery calculation.

Generation also distinguishes identity/rating history from the model's numeric
inputs. Biathlon, XC and ski jumping share `content/post/shared/recap_history.R`:
offseason places produce scalar zero points; list-valued history is normalized;
sparse disciplines use a finite model estimate or a logged athlete-history mean;
missing model and history evidence stops generation. Open-season prediction
cohorts use active athletes' latest accepted post-race ratings, because the new
season does not yet have Summer rows. Empty training cohorts are handled before
feature selection.

The source checkout lists individual histories, schedules, elevation and alias
files explicitly. It includes accepted SJ relay histories and the shared
standings contract without downloading unrelated archive directories.

For recovery verification, successful R processes and all six artifacts per
sport are required before the combined post is rendered. After deployment,
verify the canonical URL, the correct week and sport headings, and all 24 HTML
tables against the retained JSON artifacts, including every row and visible
numeric value. An older cached HTTP 200 page alone does not verify a newly
published recovery.

The pre-publication Hugo check renders the generated recap with the repository's
real templates and data, using a temporary content root and an empty static root.
This validates the new post, tables, homepage preview and generated tag pages
without repeatedly rendering unrelated historical posts or copying unchanged
static data. Production deployment continues to build the full site. A bounded
render of the recovered November 30 post matched all 24 tables and 1,352 rows.

To resume after model generation passed but rendering/publication failed, dispatch
with `reuse_run_id` set to the completed source run. Recovery requires a trusted
weekly workflow, a successful generation-and-validation step, byte-identical R
models/shared helper/converter, identical accepted history hashes and complete
sport/gender coverage for the current UTC week. Every artifact is validated before
any payload is copied. The retained `recovery-report.json` records the source run,
revision and model/payload hashes. Changed inputs or code require fresh generation.
Recovery skips model execution, then uses the same coverage,
render and publication checks as normal generation.
Athlete profile publication now shares `site_athletes.display_offseason_ratings`
across all five sports. It derives each displayed Summer Elo from the matching
Pelo using 85/15 regression toward 1300, including discipline columns. This makes
delayed and already-regressed source generations display consistently without
mutating accepted model histories or applying a second discount. Both full
profile chunks and latest-season overlays use this rule; result archives and
prediction model inputs retain their own source contracts.

Recovery now requires a v2 complete material-input receipt generated before models
and sealed after all artifacts validate. It binds calendars, prepared plain and
elevation histories, actual refreshed standings, aliases/lookup presence, model/
shared-parameter/converter/preparation/standings code, generation command settings
and resolved Python/R package environment. Comparison performs the same input
preparation/standings refresh and metadata-only runtime inspection, without fitting
models. Runtime dependencies are installed on reuse so the environment can be
compared. Changed/missing/unsealed/legacy inputs reject before any payload copy.
The source run/attempt/revisions and each output digest must match the generating
workflow; older retained artifacts cannot be retrospectively certified. Render/
publication-only workflow changes do not change the bound generation plan.
# Failure email

The weekly recap workflow has an independent `notify-failure` job. It runs when
`recap-and-publish` fails, including failures before the R/model or publication
steps. It uses the existing `FANTASYXC_NOTIFICATION_EMAIL` repository variable
(default Syver's existing notification address) and `FANTASYXC_EMAIL_APP_PASSWORD`
secret. It does not depend on the recap runtime checkout or model dependencies.

The message links the exact run/attempt and includes retained per-sport results
status when the correctly dated results receipt is available. Missing/corrupt
evidence still produces a generic failure alert with details explicitly
unavailable; it does not prevent sending. This is a workflow failure alert,
separate from the athlete identity digest. It does not claim the recap was
published or retry ingestion/model generation.

The `recap-failure-notification-RUN-ATTEMPT` artifact retains pending, failed or
SMTP-submission-confirmed status. Confirmation is SMTP submission, not inbox
delivery. SMTP/receipt IO errors produce static warnings without server exception
bodies. If sending succeeds but final receipt IO fails, there is no automatic
resend. If the pending receipt cannot be written, SMTP is not attempted. No actual
email is sent by the offline tests; merge and a real failed run are needed to
verify the hosted notification path.

