# Project notes

## Writing technical reports (curtailment/incident analysis notes)

- Stay factual to the data. These are technical, informative notes — do not
  comment on what changed between versions/drafts of a document (no "this was
  previously missing", "now recovered", etc.); each version states the
  current facts only.
- Use one consistent text format for all written prose within a section — do
  not vary font style/size/colour between the part describing the data
  universe/sample and the part with interpretation. Headings may differ from
  body text; body text itself stays uniform. Bullet lists are fine for an
  actual list (e.g. a recommendations section), not as a way to visually set
  apart "data" from "interpretation" within running prose.
- A curtailment log entry near a fatality date does NOT by itself identify
  the event associated to that fatality. A fatality more typically happens
  when NO curtailment is triggered at all, and the bird is detected already
  inside or very close to the rotor-swept zone (roughly under 100m from the
  turbine). To identify the actual fatality-associated event more precisely,
  analyse the TRACK data (track_dt, not the curtailment log) of the species
  involved, for the relevant days near the turbine, and look for the track(s)
  whose last recorded position ends close to the turbine — a bird observed
  approaching from a few hundred meters, with the track stopping being
  recorded near the turbine, is a stronger collision indicator than a
  curtailment log entry.
- The recorded "incident date" of a fatality is the date the carcass was
  found during a turbine ground survey, NOT the date the bird actually died
  from the collision. Never describe the incident date as "the date of
  mortality", and do not over-focus the analysis on that single day — this
  is exactly why the analysis looks at a window of days before the incident
  (8 days by default in the reports so far; may need to be longer for other
  cases, since survey frequency and carcass detectability vary).

- The monthly report's calculation logic is the reference for methods text.
  The Zarafshan validation report (older, written with less knowledge of the
  system) is only a model for structure and wording, never for thresholds or
  definitions. When the text of any report/methods note disagrees with what
  the code actually does, correct the TEXT to match the code (and the
  monthly logic), not the other way round.

## Language of xlsx exports

- Every xlsx produced by the pipeline (annexes, exploratory workbooks like
  offline_curtailment_overlap_check.xlsx, anything else written via
  write_xlsx_local()/writexl/openxlsx) must be entirely in English — sheet
  names, column headers, and any text VALUES inside cells (e.g. a
  classification/category column), not just the structure. These files
  circulate to the client and other stakeholders beyond Paulo, unlike the
  Portuguese working conversation and code comments. This mirrors the
  report .docx templates (report/*.rmd), which are already English-only —
  the xlsx side needs the same deliberate check, since it doesn't get the
  same template-level review.
- Code comments and console messages/warnings stay in Portuguese as
  everywhere else in this codebase — this rule is about what ends up
  inside a delivered xlsx file, not about the R source itself.

## Communicating about this project (emails, messages)

- All exchanges with Shahin, or about this project generally (emails,
  messages), are written in English — never Portuguese, even though the
  working conversation with Paulo is in Portuguese.
- Write these in Paulo's own voice: a competent non-native English speaker,
  native to Portugal. Natural idiosyncrasies of that voice — slightly formal
  phrasing, direct/literal constructions translated from Portuguese, minor
  non-idiomatic prepositions or word choices — are fine and expected. Do not
  flatten it into polished native-level English, but do not exaggerate it
  into a caricature either; it should read as genuinely natural, not as a
  parody of an accent.

## Naming objects in tests/ (R)

- A synthetic/test object must never share its name with a real pipeline
  object from IDF_analysis.R (track_dt, curtl_dt, scada_dt, heartb_dt, wtg,
  idf, tier, tier3, and their *_unfilt variants). Give it a `_test` suffix
  instead (e.g. `track_dt_test`, `curtl_dt_test`) — otherwise, sourcing the
  test file in the same R session as a real analysis run silently
  overwrites the real object with tiny synthetic data.
- The only exception is a test that deliberately exercises the real
  in-memory object from an already-run pipeline (e.g.
  tests/smoke_test_coverage_3d.R) — there, use the original name, since
  that's the object under test.
- Test-only helper objects with no equivalent in IDF_analysis.R (e.g.
  `check_a`, `expected_risk`, `richness_dt` when there's no real pipeline
  object of that exact name) don't need the suffix — the rule is about
  avoiding collisions with real objects, not renaming everything in
  tests/.
