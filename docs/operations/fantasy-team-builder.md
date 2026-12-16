# FantasyXC team builder: reader contract and isolated component

Source candidate only. No published post, model, price catalogue, rule or account is changed. A versioned fictional fixture demonstrates the component inside the normal picks-post shortcode boundary.

## Invocation and data

The explicit shortcode is `{{< fantasy-team-builder data="fantasy-team-builder/selection-version.json" >}}`. The file lives under Hugo `data/fantasy-team-builder/`. It is embedded as escaped JSON; no browser/provider/account requests occur. A post without the shortcode is unchanged. No Testing Zone or model-weight controls are exposed.

Data follows B6 `fantasy-team-builder/v1`: dataset/model/forecast version and timestamps; rules with budget price units and exact/max M/L roster sizes; selection deadline; price snapshot; all eligible priced game IDs; per-event list state/authority/refresh time; explicit projections for every athlete/event; and unavailable joint uncertainty. `rules.selection_deadline_utc` is required by this component and B6's aligned validator. The fixture uses fictional two-per-sex rules, not a change to the normal eight-per-sex individual rules or team-sprint rules.

Complete means exactly the full eligible priced catalogue, including athletes with null model means or unknown participation. It does not mean a confirmed startlist. Partial/unknown pools remain visibly partial/unknown; there is no globally optimal lineup claim. The component does not optimise, submit, auto-select, fit or infer identities.

## Means and participation

Source probabilities remain immutable. Browser edits are personal provisional assumptions keyed by versioned dataset/game/event. An unknown source probability stays null on reset. Known DNS is source q0 and locked. A confirmed starter begins at source q1; readers may explore personal assumptions without changing the issued forecast.

Expected team points are the sum of `personal_or_source_q * conditional_mean_points` for ordinary supported events. Unconditional model means are not divided by q or multiplied again. Missing conditional means or unknown q make the full team expectation unknown, with the known subtotal and unresolved contribution count shown. Explicit q0 uses an ordinary-race no-start-zero-contribution assumption. An unsupported stage/overall law stays unknown even at q0; retained overall/stage bonuses require a separate dated component contract.

Units are visible: the current fictional example uses a **legacy performance-point surrogate**, not official World Cup/game points. Actual producer data must state its target. Supported ordinary formats may work while an unsupported stage event remains unknown.

Joint team uncertainty is explicitly unavailable in this prototype. Marginal SD/interval metadata never becomes a team SD/quantile. Genuine scenarios need a separately admitted common-scenario producer/body contract; the prototype rejects such an unsupported claim rather than fabricating independence.

## Source updates and registry names

Source changes require a new immutable dataset version. Stale local controls cannot silently change a new version; the source/price versions participate in the browser storage key. Normal upstream admission prefers official input, keeps announcement/projected source distinct and never overwrites accepted first forecasts. This editor is not a source-admission authority.

`label` is the producer's resolved display name. It must come from the **single registry display-name resolver** keyed by stable sport/sex/local identity when a verified bridge exists. Keep source/provider labels in separate provenance fields; keep game/local/FIS IDs unchanged. Game-only records use the original catalogue label. Do not add UI-specific override/name-matching lists. A owns the versioned resolver; connecting that real export boundary remains an explicit dependency, not an accomplished global integration. The fictional pool has only game identities and invents no native/local bindings.

## Controls, persistence and accessibility

Native checkboxes, number fields, search/select and buttons support keyboard access; each is labelled. Known-DNS fields are disabled and described. Live summary uses polite atomic status. Controls have visible focus, at least 44px primary targets and responsive one/two-column cards. Reset clears selections and restores source q including unknowns. Local storage denial leaves a usable in-memory editor. Inputs and labels use text nodes, never HTML injection. A no-JavaScript message leaves static picks intact. Model/price/source provenance and closed-deadline warnings remain visible.

Tests cover actual mount/edit/reset callbacks, valid/invalid budget and roster, unknown/DNS, no unconditional double multiplication, source immutability, unsupported stage, local version invalidation and no summed marginal uncertainty. Actual Hugo renders the shortcode with the entire fictional pool and script-injection witnesses. Desktop light and mobile dark previews have no console errors. This is not a completed VoiceOver/browser keyboard audit or a full production-theme certification.

## Remaining real-data dependencies

- A complete dated eligible price pool and rules/deadline admitted by the normal game adapter.
- Versioned per-event conditional-on-start means or explicit unknowns. Current aggregate workbook totals alone cannot be turned into conditional means by arbitrary division.
- Accepted source/identity/participation receipts, plus A's shared display-name export interface.
- Any future stage/scoring or genuine joint-scenario law requires its own producer contract.

These dependencies do not block review of this working fictional component. No source/catalogue/model/account access is requested by the prototype.
