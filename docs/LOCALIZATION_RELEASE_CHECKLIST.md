# Full Localization Release Checklist

**Release blocked until every acceptance item is verified.** The resumable
record is [review-progress.json](../i18n/review-progress.json). Keep the
unchanged baseline at `JSDMStudio_0.4.8_Localization_20261201/FullLanguageQA`
under the workspace root. Work from its review queue, and record new audit
files separately. Counts of unchanged strings are screening evidence, not
completion percentages or a count of confirmed errors.

## Work Queue

- [x] Preserve the previous catalog, 15-locale browser audit, and candidate
  inventory. Preserve its verified display checks without describing the
  whole locale as accepted.
- [ ] Complete a concept-based termbase with a definition, context, approved
  terms in all 15 locales, invariant identifiers, and a primary reference.
- [ ] Review Home, Project, Engine Guide, Support, Compare Models, Guides,
  navigation, settings, notifications, popups and shortcuts.
- [ ] Review each of Hmsc, Hmsc-HPC, jSDM, GJAM, spOccupancy, sjSDM, and
  boral: upload, preview, settings, prior/sampler or optimizer, advanced
  controls, conditional inputs, progress, diagnostics, plots and downloads.
- [ ] Review every Universal Benchmark mode: simulated, observed, built-in
  and uploaded, engine eligibility and dependencies, run states, comparison
  rules, standardized tables, and archives.
- [ ] Enumerate conditional branches from the R and JS sources. Exercise
  each user-facing branch with fixtures. Check no-input, incompatible input,
  dependency failures, check failures, fit failures, model-only, in-progress,
  completed and partial outputs.
- [ ] Check on-screen chart titles, axes, legends and annotations and localize
  download controls. Verify that newly exported report and chart text is
  English with no language selector. Preserve user-supplied labels and raw
  scientific files.
- [ ] Review desktop shell, startup dialogs, platform installer language,
  and direct recovery instructions. Preserve third-party diagnostics as
  raw data, with a localized Studio explanation when shown to users.
- [ ] Complete semantic review for all locales, and check desktop and
  narrow layouts including RTL. Validate controls, entered values, uploaded
  data and original parameters survive switches in both directions.
- [ ] After the review gate passes, build all platform installers from the
  same source. Verify real install/startup on supported platform targets
  including Windows offline, both macOS architectures and Linux.
- [ ] Deliver all installers, source, termbase, signed-off test evidence and
  SHA-256 manifest. Do not label a partial result as a release.

## Per-Locale Acceptance

No locale is accepted by a partial audit. Use one acceptance entry per locale
in the progress record after all seven checks below have evidence:

| Check | Required Evidence |
| --- | --- |
| Meaning | Source concepts, definitions, constraints and qualifiers checked against primary references, including English. |
| Terminology | Labels, help, tables, messages and summaries use the approved contextual terms. |
| Coverage | Source inventory and actual expanded UI; every unresolved English candidate classified with evidence. |
| Runtime | Each engine and conditional mode exercises relevant warning, failure, completion and export states. |
| Layout | Wide/narrow windows, long labels, dropdowns, table scrolling and RTL. |
| Invariants | Parameters, public identifiers, input data and scientific output schemas unchanged. |
| Installer language | Locale-specific setup and launcher text checked in QA fixtures or test builds; final platform distribution tests follow the production rebuild. |

Locales: `en`, `zh-CN`, `fi`, `fr`, `ko`, `ja`, `es`, `pt-BR`,
`de`, `ru`, `ar`, `hi`, `bn`, `id`, and `vi`.

## Checkpoint Protocol

1. Select the first pending batch and record its ID and scope in
   `review-progress.json` before editing.
2. Add complete translations in a named catalog file. Run
   `node i18n/build.cjs --check` after rebuilding, and test the precise
   user-visible locations and conditions against an isolated live app.
   For a single reviewed page use `tests/localization_review_batch.cjs`
   with its catalog path, page name and evidence output. Its report records
   the catalog hash and per-locale visible assertions.
   Hmsc random-level catalogs use `# modes:` to associate prose with the
   mode that makes it visible. The `--hmsc-random` fixture switches through
   those modes and checks preservation of selection codes and entered names.
   The `--hmsc-group` fixture tests row insertion/removal, a synthetic
   data upload, app-owned placeholder/title text and unchanged data labels.
   The `--hmsc-xrrr` fixture checks both visibility branches and unchanged
   paths, formulas, rank, scaling and level selections.
   The `--hmsc-mcmc` fixture exercises all four preset codes, verifies their
   rendered labels and sampler values, and checks that language switches
   retain the custom sampler values.
3. Record the catalog, reviewed scope, primary references, test evidence and
   any unresolved cases immediately. Do not mark whole engine or language
   tasks verified for a partial batch. Resume from the next pending batch.
4. Keep published release files intact. Use the full acceptance gate and
   packaging checks on the final combined tree; do not infer semantic review
   from an automated source/target comparison.

Run `node i18n/checkpoints.cjs WORKSPACE_ROOT` on resume to verify the saved
evidence and identify the next pending batch. Before starting production
packaging, run it with `--release-gate`; pending semantic or locale
acceptance is a hard failure. Then verify the rebuilt installers before
delivery.

The initial termbase uses `i18n/term-concepts.json` for definitions,
references and display keys. The catalog build generates `i18n/termbase.json`
from the actual locale output. Expand the registry as vocabulary is reviewed.
Adjacent app-authored strings can coalesce before localization; use
`i18n/adjacent_text_inventory.R` and check the resulting UI rather than
assuming that the presence of matching catalog keys is sufficient.
`i18n/dynamic_surface_inventory.R` enumerates direct Shiny conditional
panels and named output registrations. Add outputs created indirectly by
registration helpers, package callbacks, JavaScript and download scripts
before declaring branch and export coverage complete.

Use `tests/Start_Localization_Review_QA.ps1` to start an isolated Windows
test stage against the audited runtime without changing the installed app.
For dynamic evidence, `tests/localization_file_runtime.cjs` checks all
seven upload controls and file tables; `tests/localization_hmsc_runtime.cjs`
checks live progress, stage logs, and two downloaded archives.
`tests/localization_hmsc_validation.cjs` exercises the response and
predictor checks with actual CSV fixtures rather than injected UI output.
Run `i18n/file_preview_inventory.R REPORT.json` to enumerate every
registered preview selector role and the locale packs missing it. Do not
count translated preview messages as coverage of those dropdown options.
`tests/localization_file_preview_roles.cjs` checks every registered option
against uploaded fixtures, the original ID/filename inventory, and both
wide and narrow layouts. It also checks that selecting an option shows the
same raw file and metadata after switching languages.
`tests/localization_file_preview.cjs` exercises the shared preview states
against a stage from `tests/Start_Localization_Review_QA.ps1`. Its missing-file
fixture removes only a uniquely marked upload inside that stage's QA temp
directory. Raw uploaded headings and cell contents are compared verbatim.
`tests/localization_upload_form_inventory.cjs` captures the original
upload controls and guidance across seven workflows and both benchmark
upload branches. The upload forms and the preview dropdowns are distinct
review surfaces.
`tests/localization_upload_labels.cjs` compares localized upload titles with
the matching live Guides rows, checks unmodified filenames, code identifiers
and accepted extensions, and verifies that changing language does not
change the source parameter-reference CSV. The optional Hmsc-HPC report also
checks the eight reviewed file descriptions in both surfaces.
`tests/localization_jsdm_gjam_uploads.cjs` verifies corresponding guidance on
the jSDM and GJAM forms and in Guides. It also triggers six real upload
validation cases, switches across all locales, then checks that corrected
fixtures remove the corresponding messages. These are input checks, not
model fits or evidence of convergence.
Pass `spocc=REPORT.json` and `sjsdm=REPORT.json` to the upload-label
test to compare revised guidance on both forms and in Guides.
`tests/localization_spocc_sjsdm_upload_checks.cjs` exercises repeat visits,
nondetection versus missing visits, new-site coordinate requirements,
missing responses, the `intercept-only` option, and `generateSpatialEV`
input checks with actual uploads. Check coverage is separate from fit and
prediction coverage.
Pass `benchmark=REPORT.json` to the upload-label test to compare observed
data and simulation ZIP guidance on the forms and in Guides in all locales.
`tests/localization_benchmark_upload_checks.cjs` uploads observed CSV
fixtures and compares both the summary and popup in all locales. It also
checks that an already visible popup updates and that corrected fixtures
pass. Neither test verifies the benchmark fit or ZIP import.
Pass `boral=REPORT.json` to the upload-label test to match the nine boral
upload descriptions in the form and Guides. Run
`tests/boral_trial_contract.R BASELINE_STAGE REPORT.json` from the current
QA stage with its R runtime to reproduce the former denominator errors
and fit a small standalone replay with per-response counts. A fitted
status in this test does not certify convergence.
`tests/localization_boral_trial_checks.cjs` exercises real trial-size
uploads, checks that a leading count of one is retained, and compares
localized diagnostics and the scalar fallback help in the form and guide.
Pass `hmsc=REPORT.json` to the upload-label test for nine Hmsc upload
descriptions. `tests/localization_hmsc_prediction_notice.cjs` checks the
notice at two widths and exercises both coordinate-only and ID-only
upload states. Run `tests/hmsc_upload_prediction_contract.R REPORT.json`
with the QA runtime for a fitted intercept-only prediction and a fresh
standalone replay. `tests/hmsc_multilevel_smoke.R REPORT.json` covers a
prediction with covariates and multiple random levels. Neither is
evidence of adequate sampling or convergence.
Add `--numeric-looking-ids` after the Hmsc prediction contract report path
to test that site IDs such as `001` remain literal in app and replay CSVs.
The contract uses a deliberately reordered coordinate file to check
both application plots and the generated plotting helper.
`tests/benchmark_input_contract.R PREVIOUS_STAGE REPORT.json` verifies the
packaged example, unchanged historical files, and the runner's unchanged
computational expressions. `tests/localization_benchmark_matrix_states.cjs`
fits Hmsc and jSDM across two generating structures and checks transient,
completed, missing-table and unavailable-case states in all languages.
`tests/benchmark_summary_zip_fixtures.R FIXTURE_DIR` makes two non-production
ZIP files from the packaged example. Use those with
`tests/localization_benchmark_summaries.cjs` for real accepted and rejected
imports, observed and synthetic summaries, source choices and data-table
file identities. This verifies the common 28-file contract and one new
file-role label, not all role, dependency and result-table text.
An archive check verifies the expected status and selected members, not
the complete localization of its reports, plots or log files.
