# Interface language and settings

Choose **Language** in the top bar. The tab, uploaded files, current
selections and analysis options stay in place. The gear opens **Settings**:

- Interface language: the same setting as the top selector.
- Text size: standard, large or extra large.
- Inline parameter help: translated, original English, or hidden. This
  affects the short explanations next to controls, not the warning banners.
- Reset to defaults: English, standard text, and visible parameter help.

Preferences are stored locally under the user's JSDMStudio configuration
directory and shared by future launches on the machine. No accounts or
translation service are needed to change languages.

The 15 options are English, Simplified Chinese, Finnish, French, Korean,
Japanese, Spanish, Brazilian Portuguese, German, Russian, Arabic, Hindi,
Bengali, Indonesian and Vietnamese. Finnish is included by request; this
is a curated language list, not a list of countries or native-speaker counts.

Translations apply to the Studio interface. Model formulas, internal values,
file and field names, user data, package diagnostics and scientific exports
are preserved. Windows setup sources include the same 15 languages; the
previously published 0.4.8 installers do not include this change. Raw runtime
diagnostics, startup errors before the interface loads and package-defined
reports can remain in English. Static translations were
drafted locally using AI, screened for identifier and numeral preservation,
and supplemented with terminology and technical-text overrides. Advanced
explanations that have not been checked remain in English. For exact source
wording, select **Original English** for inline parameter help.

## Source and verification

Reviewed application messages are maintained in `i18n/*.psv`, with English
source text followed by the 14 target languages in the order in
`i18n/build.cjs`. Named placeholders stand for unchanged technical values.
Chinese terminology revisions are in `i18n/zh-*.json`. Run
`node i18n/build.cjs` to regenerate the packs, then use `--check` to
detect stale outputs. The browser localizes presentation, not model inputs.
Project names, uploaded tables (including headers), paths, logs and exported
files must not be translated as application labels.

Shiny's table renderer (`R/studio_localization.R`) uses the same catalog.
Each call lists the columns containing application-owned descriptions, state
codes or Booleans. Column labels and DataTables messages are applied before
the widget is built, so displayed values are also the searchable values.
`table:` and `status:` keys distinguish dataset headers and state codes from
ordinary prose. A locale change rebuilds display tables; table searches and
sort state can reset, but model inputs and downloaded schemas do not change.

The interface language does not change the language of newly generated results.
Exported report text and plot captions are English. The HTML reports do not
include a language selector. User-provided text, non-ASCII identifiers, raw
diagnostics, and existing archives are not translated or rewritten. When a
plot contains non-ASCII identifiers, the PDF can use 300 dpi font-shaped
pages instead of vector text.

An observed benchmark includes `07_reports/observed_benchmark_report.html`;
simulation archives include `07_reports/master_report.html` and
`06_compare_models/compare_models_report.html`. The two-structure run offers
`design_matrix_report.html` in the interface. All these files can be read offline.
Original inputs and CSV results keep their schemas, values, and identifiers.
Use `tests/english_export_policy.R` to check current artifacts; earlier
multilingual export evidence describes only the historical policy.

`www/studio-identifiers.json` lists names and code symbols that are not
ordinary UI text. The catalog builder rejects translations that drop an
engine/package name, while the engine menu explicitly marks those names as
non-translatable. The app also opts out of browser page translation so that
its built-in language selector is the only translator. This is advisory for
external extensions; it cannot prevent software that ignores HTML attributes
from rewriting the page.

`www/studio-statistical-choices.json` maps scientific dropdowns by both
control ID and the option's immutable code. Context matters: `gaussian`
can denote a normal response or a Gaussian covariance function, and
`exponential` can denote a distribution or a covariance function. The
translated label can change, but the value sent to Shiny never does.
`node i18n/build.cjs --check` requires every mapped term to have a reviewed
translation in all 14 non-English catalogs.

Project separates composition, open-interval proportions, counts, and
repeated detection histories. Many zeros alone do not establish zero
inflation. See [Warton (2005)](https://doi.org/10.1002/env.702),
[the boral manual](https://search.r-project.org/CRAN/refmans/boral/html/boral.html),
[the gjam manual](https://cran.r-project.org/web/packages/gjam/refman/gjam.html),
and [the spOccupancy reference](https://doserlab.com/files/spoccupancy-web/).

The Windows wizard uses Inno Setup's installed language files and five
translations from [Inno Setup 6.5.4](https://github.com/jrsoftware/issrc/tree/is-6_5_4/Files/Languages/Unofficial).
The upstream files are unmodified; missing wizard strings are maintained in
`installer/localization/setup-compat.psv`. Studio-specific messages are in
`setup-messages.psv` in the same folder. Regenerate using
`node installer/localization/build-setup.cjs`. The installer failure fixture
checks the localized error, nonzero exit and absence of a success marker
in every language. This fixture does not install the application payload.

Run `tests/localization_rendered.cjs` against a separate live Shiny process
with isolated preferences, supplying its URL and a JSON report path. It
opens the 14 tabs, expands disclosures, checks rendered workflow tables and
run summaries, exercises no-input validation, and verifies uploaded strings
such as `Home` remain untouched. Its unchanged-text inventory includes
identifiers, hidden controls and legitimate cognates. A passing runtime
test does not certify that every remaining phrase has been translated.
Set `JSDM_STRICT_LOCALIZATION=1` to fail the rendered audit if unchanged
English candidates of seven words or more remain. This conservative gate
does not distinguish scientific identifiers from prose; inspect the report.
The table and failed-run tests cover localized search, unchanged downloads,
missing input and archived completed outputs. The live benchmark test
launches real fits; use an isolated copy with bundled engines.

### Full-language release review

Use the rendered audit in strict mode after updating the language catalogs.
Run `node i18n/rendered_review_queue.cjs rendered-audit.json review-queue.json`
to group unchanged strings by their English source and record every matching
locale, page and accordion section. The separate short-text and dropdown lists
must also be reviewed: a length cutoff cannot distinguish an invariant code
from a short untranslated label. Only preserve English deliberately for
identifiers, user content and raw diagnostic output; do not remove explanatory
text to make the count pass.

The `i18n/reviewed-*.psv` entries have checks for literal scientific tokens,
numeric values and placeholders. The browser audit checks those entries
against rendered text in each locale, including the Engine Guide table cells.
An unchanged-text check cannot establish that a non-English translation is
scientifically correct. Confirm the meaning of each locale's prose separately,
and exercise conditional controls, populated and failed runs, file previews,
downloads, and installer messages before publishing a fully localized release.

Terminology references: [Hmsc sampling](https://search.r-project.org/CRAN/refmans/Hmsc/html/sampleMcmc.html),
[Hmsc random levels](https://search.r-project.org/CRAN/refmans/Hmsc/html/HmscRandomLevel.html),
[Hmsc-HPC](https://github.com/hmsc-r/hmsc-hpc), [jSDM](https://ecology.ghislainv.fr/jSDM/),
[gjam](https://cran.r-project.org/package=gjam), [spOccupancy](https://cran.r-project.org/package=spOccupancy),
[sjSDM](https://cran.r-project.org/package=sjSDM) and [boral](https://cran.r-project.org/package=boral).
Always check the installed package version and the Studio adapter before
describing a feature as available in Studio.
