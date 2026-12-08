# JSDM Studio 0.4 workbench reference

## Choose a workflow

Use **Project** to record the research question and data profile. The suggestions do not change any model settings. **Engine Guide** lists the input contract, principal outputs and limits of each workflow. **Support** links to installation documentation, GitHub Releases and the public issue form. On Windows, **File**, **Analysis**, **View** and **Help** also provide local examples, the output folder, navigation, zoom, a startup log and an on-demand update check. The update check reads the public release tag; it does not install anything or submit research data.

Each engine opens to its input section. The **Inputs**, **Check data**, **Model** and **Run & results** buttons jump to sections without starting a run. Read **Before fitting** for the key input requirement and expand **Interpretation notes** for limits specific to that engine. The Hmsc reduced-rank formula, dimension and scaling controls appear only when XRRR is enabled.

### Project match scores

Scores are advisory points for a declared analysis, not model validation
or a ranking of predictive accuracy. A compatible response earns two
points. A direct match to the objective earns six points; a different
but potentially useful model earns two. Additional supported traits,
phylogeny, spatial inputs or requested new-site prediction can each earn
one point when they are not already part of the objective. Read the
per-workflow score details and limitations. A tie is shown as a tie.

The system checks the response structure and the features connected in
Studio before assigning points. Unspecified families have provisional
points without a primary recommendation. A single 0/1 value per site is
not a repeat-visit detection history. Spatial occupancy also needs
coordinates. Only the single-species integration/SVC workflows are
connected; multi-season occupancy is not connected. Choosing a trait or
phylogeny objective requires the corresponding matched data. A
taxonomy-derived tree is not equivalent to a molecular phylogeny.

For mixed scales, GJAM needs a response type for each column. Joint
compositions and individual bounded proportions are separate cases.
GJAM's `PREDICTX` can summarise inverse predictions for the fitted
response records; this is not a workflow for new response rows.

Package references: [Hmsc manual](https://cran.r-project.org/web/packages/Hmsc/Hmsc.pdf),
[GJAM manual](https://cran.r-project.org/web/packages/gjam/gjam.pdf),
[spOccupancy function guide](https://doserlab.com/files/spoccupancy-web/), and
[boral manual](https://cran.r-project.org/web/packages/boral/boral.pdf).
Upstream functions not connected to Studio do not receive a score.

## Hmsc with more than one random level

Upload `studyDesign.csv` with one row per observation and a column per grouping factor. Use `site_id` as the first column to align rows by ID when Y has explicit site IDs, or supply rows in Y order. For example, `plot` and `year` may be crossed; unit labels for plots nested in sites must include the site when plot labels repeat. In **Random effects and spatial settings**, choose a primary level if needed, then use **Add grouping level** to add each additional column. A column can be used only once. The primary level can be spatial Full, NNGP or GPP; additional levels are nonspatial. This editor is for the R Hmsc workflow.

For prediction with grouping levels, supply the corresponding grouping columns in `prediction_studyDesign.csv`, aligned to `newdata.csv`. Reuse training labels only for units already observed. For new spatial units also supply `newcoords.csv` in the same units and CRS as training. The output records each level and unit count in `tables/S1_random_level_summary.csv`. The exported Hmsc scripts reconstruct the random levels and the prediction design.

## Inputs, checks and outputs in 0.4.2

In single-engine workflows, use `site_id` as the first column of site tables and
`species_id` as the first column of trait tables. Use unique, nonempty IDs.
IDs in paired training tables must be in the same order; tables without IDs
are paired by row position. A numeric sequence or a text predictor with
unique values is still a predictor. Fitting rereads and checks the current
uploads and settings even if **Check data** was run earlier.

**Compare Models** inspects run folders without changing them. A file with
only NA placeholders does not provide estimates. The audit reports whether
numerical results exist; it does not certify that response scales, terms or
held-out observations are comparable. For matched observed predictions,
use the independent test inputs in Universal Benchmark.

Studio's spOccupancy workflow supports PGOcc, spPGOcc, msPGOcc, spMsPGOcc,
lfMsPGOcc, intPGOcc and svcPGOcc. It uses repeat-visit detection histories,
exports latent occupancy separately from observed detection and requires
matching projected coordinates for spatial prediction at new sites. The
adapter sets priors in the replay script; Studio does not run the package's
native k-fold workflow here.

## Universal Benchmark with observed data

Choose **Observed data** in Universal Benchmark. The baseline uses common environmental terms with engine-specific binary response models. It does not fit trait, phylogenetic, spatial, count or continuous models; use the individual workflows for those analyses.

| File | Required | Contents |
|---|---|---|
| `Y.csv` | Yes | `site_id`, then species columns with observed 0/1 incidence. At least ten sites and two species; both classes must occur for each species. |
| `XData.csv` | Yes | `site_id` and selected numeric or categorical predictors. IDs match Y; no missing values or collinear design columns. |
| `visits.csv` | For spOccupancy | `site_id,visit_id`, then the same species and 0/1 detections for each genuinely conducted visit. At least two visits per site. Y must match the indicator for detection in at least one visit. |
| `newdata.csv` | For projections | New `site_id` values plus the same predictors. No unseen factor levels. These IDs must not overlap the training sites. |
| `test_y.csv` | For evaluation | Observed 0/1 outcomes from independent sites, with exactly the IDs in newdata and species in Y. |

Use UTF-8 CSV with a header. Do not repeat an ID or use blank cells. For example, a Y header is `site_id,Abies_concolor,Acer_circinatum`, with rows such as `site_001,1,0`. A corresponding X header can be `site_id,TMG,habitat`. The loader matches rows and species by ID, and exports the internal ID mapping, numeric scaling and factor references. It does not create pseudo-visits or impute predictors.

Check the inputs, then select **Standard** or **Quick workflow check** under run settings. Standard is not proof of convergence. All engines receive an explicit status. Without repeated surveys, spOccupancy is **not applicable**; if run, it reports latent occupancy and detection quantities separately from the other engines' observed incidence. Associations and link-scale coefficients remain model-specific. New-site Brier scores and mean within-species AUC are reported only for complete predictions against the same supplied test outcomes and compatible targets. AUC excludes species with only one test class. Keep sampling and detection effort comparable between training and testing.

The ZIP includes input snapshots, per-engine outputs and diagnostics, harmonised tables with original labels, and configurations and replay scripts. Replicate simulation modes remain separate and are the only modes that use simulated truth. For a recorded empirical run, extract its ZIP, set `JSDM_STUDIO_DIR` to the installed Studio source directory and run `Rscript 08_reproducible_scripts/replay_empirical_benchmark.R` from the extracted master folder.
