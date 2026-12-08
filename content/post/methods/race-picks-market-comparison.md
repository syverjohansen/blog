---
title: "Race Picks and the market: season-to-date comparison"
date: 2026-12-06T00:00:00Z
draft: true
tags: ["race-picks", "methodology"]
---

How do the Race Picks probabilities compare with the market? This comparison is being prepared for cross-country and biathlon. There are no approved paired season-to-date results to report yet.

We will compare the model's archived winner probabilities with market probabilities for the same race, athletes and information cutoff. Both snapshots must be verifiably available before the race starts. Late publications and timing-unknown reconstructions belong in a separate development analysis.

The main measure will be the Brier score: the squared difference between a predicted probability and the outcome, where the winner is1 and everyone else is0. Lower is better. Each race will receive equal weight, using the same covered athletes for model and market. A calibration chart will show whether probabilities match observed frequencies. These are probability scores, not an accuracy percentage.

Winner-market probabilities will use proportional removal of the bookmaker margin from a complete field at one bookmaker and time. That is an explicit comparison assumption, not a uniquely determined fair price. A missing athlete or price will not be assigned zero, and the joined field will not be renormalized. We will show field coverage, dates, sample sizes, selected bookmakers and exclusions alongside the scores.

Historical market coverage and the event/athlete mappings still need verification. Top-three and top-ten market comparisons are unavailable until their market completeness and settlement rules are established. No performance conclusion follows from this draft.

[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)
