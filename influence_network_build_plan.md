# Influence Network — Build Plan for Claude Code

## Project Summary
Analyze Last.fm scrobble data across 5 accounts (listener_a, listener_b, listener_c, listener_d, listener_e) to detect plausible artist-adoption cascades — evidence that one person's listening pattern preceded and possibly influenced another's. Output is a dark-themed interactive Shiny app with a directed influence network graph as the centerpiece, deployed live for easy sharing (not static HTML — avoids prior inlining issues).

**Architecture:** 3 scripts, matching existing project conventions.
1. `get_raw_data.R` — API fetch, cache to `.rds` (extend existing script/cache if already present for these 5 accounts)
2. `influence_analysis.R` — reads cache only, does all scoring/classification/stats, outputs scored `.rds` objects
3. `influence_shiny_app.R` — reads scored data, renders 3-tab app

Do not modify sibling project folders. New work goes in its own project directory, following existing folder conventions.

---

## Before Starting Phase 0 — Required Checkpoint

This project folder contains a subfolder called **"FORMER PROJECTS TO PULL FROM"** — it contains everything needed from prior projects (Soundings, 7 Day Burst, Artist Loyalty Half-Life): existing `.rds` cache files/schemas, API fetch scripts with retry-with-backoff logic, artist name normalization utilities, graph-rendering code, and dark-theme Shiny styling conventions.

Before writing any code:
1. Inspect the full contents of "FORMER PROJECTS TO PULL FROM" — identify which existing scripts, cache files, and utilities are reusable or extendable for this project (especially: existing `.rds` cache for these 5 accounts if present, artist normalization logic, dark bathymetric theme/CSS from Soundings, graph-rendering approach)
2. Inspect the actual schema/column structure of any existing `.rds` cache files directly — do not assume a shape
3. Report back a short summary: what's reusable, what needs to be built fresh, the actual cache schema found, and confirm the deployment method used for the Soundings Shiny app (e.g. shinyapps.io) so Phase 12 can follow the same process
4. **Wait for confirmation before proceeding past this checkpoint into Phase 0.**

---

## Phase 0 — Diagnostic Pass (do this first, before any scoring logic)
**Goal:** validate that the dataset can actually support this analysis before building on top of it.

1. Confirm `.rds` caches exist and are current for all 5 accounts; run `get_raw_data.R` fetch/refresh for any missing/stale ones
2. Compute overlapping scrobble date range across all 5 accounts (shortest history sets the window)
3. Compute scrobble density per week per person — flag any gaps that could fake a "discovery" signal
4. Compute raw count of artists meeting the "≥3 of 5 people" shared-artist bar within the overlap window
5. Report back: overlap window size, gap flags, shared-artist count — **thresholds in Phase 2 may get revised based on these numbers**

**Step count: 5**

---

## Phase 1 — Data Prep & Normalization
**Goal:** clean, deduplicated, comparable data across all 5 accounts.

6. Build artist name normalization step (MBID-first match, fallback lowercased/punctuation-stripped string match) — apply across all 5 cached datasets
7. Truncate all 5 datasets to the common overlap window established in Phase 0
8. Build a unified long-format table: `person | artist | week | play_count`, this becomes the shared substrate for everything downstream

**Step count: 3**

---

## Phase 2 — Discovery Date Extraction
**Goal:** determine, per person per artist, if/when a "discovery" event occurs.

9. Implement discovery rule: first week with ≥3 plays in 7 days OR ≥5 plays in 14 days
10. Implement quiet-period rule: exclude discoveries preceded by discovery-threshold-level listening in the prior 8 weeks (filters re-engagement from fresh discovery)
11. Filter to artists meeting the shared-artist bar (≥3 of 5 people) — **revisit this threshold using Phase 0 numbers if too sparse/dense**
12. Output: `discovery_events` table — `person | artist | discovery_date`

**Step count: 4**

---

## Phase 3 — Classification (Cascade / Convergent / Isolated)
**Goal:** tag every shared artist with its spread pattern.

13. Implement spread-window check: max 12 weeks first-to-last discovery = eligible for Cascade; **revisit if Phase 0 data suggests otherwise**
14. Implement Cascade vs. Convergent split: staggered/ordered discovery dates = Cascade; all discoveries within ~1 week = Convergent
15. Tag remaining artists (no clear order, no tight clustering, or exceeds max spread window) as Isolated
16. Output: `artist_classification` table — `artist | classification | discovery_dates_by_person`

**Step count: 4**

---

## Phase 4 — Statistical Validation
**Goal:** separate real signal from coincidence before anything gets called a "cascade" in the UI.

17. Implement permutation test: for each candidate cascade artist, shuffle which person got which discovery-offset, 10,000 iterations, compute how often observed order arises by chance
18. Apply Benjamini-Hochberg FDR correction across all cascade significance tests
19. Drop/downgrade any Cascade-classified artist that fails corrected significance to Isolated
20. Output: `validated_cascades` table with confidence scores attached

**Step count: 4**

---

## Phase 5 — Scoring & Edge Weight Computation
**Goal:** turn validated cascades into a directed, weighted graph structure.

21. For each validated cascade, generate all pairwise directed relationships (A-before-B for every pair, not just adjacent-in-chain)
22. Apply recency-decay weighting per pairwise relationship (closer discovery dates = stronger weight)
23. Aggregate pairwise weights into a 5x5 directed edge-weight matrix, normalized 0–1
24. Compute node-level stats: outbound sum (taste-leader score), inbound sum (most-influenced score), Patient Zero count (originator of cascades reaching 3+ people)
25. Output: `graph_edges`, `graph_nodes` — final scored objects, cached as `.rds`

**Step count: 5**

---

## Phase 6 — Supporting Data for Tabs 2 & 3
**Goal:** prep the non-graph data the other two tabs need.

26. Build per-cascade chain-visual data (ordered list of person + discovery date + lag from previous) for Tab 2 cards
27. Flag "full-group relay" cascades (caught all 5) for the hero section
28. Build Leaderboard summary stats: Cascade/Convergent/Isolated counts, average spread time, fastest full relay, per-pair taste-convergence overlap (if included — confirm scope decision first)

**Step count: 3**

---

## Phase 7 — Shiny App: Tab 1 (Network Graph)
29. Build circular 5-node layout, dark bathymetric theme consistent with Soundings
30. Render directed weighted edges (thickness = weight, opacity = confidence, arrowhead = direction) with legend
31. Node sizing by outbound-weight sum
32. Click-node interaction: isolate outbound/inbound edges, toggle direction
33. Click-edge interaction: side panel listing contributing cascade artists, weighted by contribution

**Step count: 5**

---

## Phase 8 — Shiny App: Tab 2 (Cascades)
34. Searchable/sortable card or table view of validated cascades, with chain-visual per row
35. Hero section at top for full-group relay cascades
36. Bottom section for Convergent artists, clearly separated/labeled
37. Filters: by originator, by spread time, by confidence

**Step count: 4**

---

## Phase 9 — Shiny App: Tab 3 (Leaderboard)
38. Patient Zero ranking, Most Influenced ranking
39. Cascade/Convergent/Isolated breakdown chart (stacked bar)
40. Summary stat header (total shared artists, total cascades, avg spread time, fastest relay)
41. Isolated-artist aggregate acknowledgment stat

**Step count: 4**

---

## Phase 10 — Copy, Framing & Polish
42. Write hedged, non-declarative UI copy throughout ("looks like," "possible influence," confidence shown, not "X caused Y")
43. Add a brief methodology/caveats note in-app (directionality assumption, small-N caveat) — keeps it honest and fun rather than feeling like a verdict
44. Final dark-theme styling pass for visual consistency with existing projects
45. Decide/finalize app name

**Step count: 4**

---

## Phase 11 — QA & Threshold Tuning
46. Sanity-check output against a few artists you know the real story behind — do the cascades match your memory?
47. Revisit any thresholds flagged in Phases 0/2/3 based on real output quality
48. Cross-check a few Convergent-classified artists to confirm they're not actually missed cascades

**Step count: 3**

---

## Phase 12 — Deployment
49. Deploy Shiny app live (same method as Soundings/listener_a deployment)
50. Test shared link end-to-end (no local-dependency issues, since this avoids the static-HTML inlining problem entirely by design)
51. Share with the group

**Step count: 3**

---

## Total: ~51 discrete steps across 13 phases (0–12)

## Notes for Claude Code
- This is exploratory/analytical — expect Phase 0 findings to trigger revisions to thresholds locked in Phases 2–3. Don't hard-code thresholds deep into logic; keep them as named, easily adjustable constants at the top of `influence_analysis.R`.
- Reuse existing artist-normalization or graph-rendering utilities from the Soundings project where applicable, rather than rebuilding from scratch, if compatible.
- Prefer R throughout, matching existing project conventions. Long compute times (permutation testing, cross-correlation) are acceptable.
- Do not touch sibling project folders (7 Day Burst, Soundings, Artist Loyalty Half-Life).
