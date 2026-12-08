const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, scope = "predictions", alignmentReport] = process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname === "127.0.0.1" &&
  ["predictions", "scales", "notes", "unavailable", "detection"].includes(scope) && (scope !== "notes" || alignmentReport),
  "Usage: node tests/localization_benchmark_prediction_categories.cjs QA_URL REPORT STAGE [predictions|scales|notes|unavailable|detection] [ALIGNMENT_REPORT]");
const scales = scope === "scales";
const name = { predictions: "prediction-categories", scales: "model-scales", notes: "result-notes",
  unavailable: "result-unavailable", detection: "detection-export" }[scope];
const catalogs = [[name, report], ...(alignmentReport ? [["alignment", alignmentReport]] : [])].map(([label, filename]) => {
  const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-" + label + "-01.psv"));
  const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
  return { entries, sha256: crypto.createHash("sha256").update(catalog).digest("hex"), filename };
});
const entries = catalogs.flatMap(result => result.entries);
const reviewed = new Map(entries.map(row => [row[0], row]));
const hash = file => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
const training = "Predictions at training sites";
const projected = "New-site predictions without observations";
const held = "Predictions at held-out sites";
const occ = "Latent occupancy probability";
const observed = "Probability of an observed response of 1";
const dataDir = "04_unified_standard_results";
const species = ["Predictions", "sp_b", "sp_c"];
const toCsv = (header, rows) => [header, ...rows].map(row => row.join(",")).join("\n") + "\n";
const sites = Array.from({ length: 24 }, (_, i) => ({
  id: "site_" + (i + 1),
  x: (i * 11 % 25) - 12,
  values: [Number((i * 5 + 3) % 11 < 4), Number((i * 4 + 2) % 13 < 6), Number((i * 7 + 6) % 17 < 8)]
}));
const samples = {
  y: toCsv(["site_id", ...species], sites.map(({ id, values }) => [id, ...values])),
  x: toCsv(["site_id", "Covariate"], sites.map(({ id, x }) => [id, x])),
  visits: toCsv(["site_id", "visit_id", ...species], sites.flatMap(({ id, values }, i) => [0, 1, 2].map(visit =>
    [id, "visit" + (visit + 1), ...values.map((value, j) => Number(value && (i + j + visit) % 3 !== 2))]))),
  new_x: toCsv(["site_id", "Covariate"], [-8, -6, -3, 2, 5, 8].map((v, i) => ["new_" + (i + 1), v])),
  test_y: toCsv(["site_id", ...species], [0, 1, 2, 3, 4, 5].map(i =>
    ["new_" + (i + 1), i % 2, Number(i % 3 === 0), Number(i > 2)]))
};

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [];
  const runs = [];
  const stageRoot = fs.realpathSync(stage);
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert(entries.every(row => row.length === locales.length));
    const checked = locales.map(locale => ({ locale, keys: new Set(), cases: [] }));
    const packs = Object.fromEntries(locales.slice(1).map(code => [code,
      JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + code + ".json"), "utf8"))]));
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    const mode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const widget = (id, locale) => page.locator("#" + id + " table.studio-table-lang-" + locale + ":has(tbody)");
    const headers = table => table.evaluate(el => window.jQuery(el).DataTable().columns().header().toArray().map(node => node.textContent));
    const switchLocale = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
    };
    const upload = async key => {
      const id = "univ_empirical_" + key;
      await page.locator("#" + id).setInputFiles({ name: key + ".csv", mimeType: "text/csv", buffer: Buffer.from(samples[key]) });
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true }).waitFor();
    };
    let previous;
    const run = async (name, expected) => {
      await page.locator("#univ_run_all").click();
      const [master, archive] = await page.waitForFunction(last => {
        const summary = document.getElementById("univ_run_summary")?.textContent.trim().split(/\r?\n/u) ?? [];
        const values = ["Master folder: ", "Master ZIP: "].map(prefix =>
          summary.find(line => line.startsWith(prefix))?.slice(prefix.length));
        return values.every(value => value && value !== "None yet") && values[1] !== last && values;
      }, previous ?? null, { timeout: 420000 }).then(handle => handle.jsonValue()).catch(async cause => {
        throw Error((await page.locator("#univ_run_summary").textContent()) + "\n" + (await page.locator("#univ_log").textContent()), { cause });
      });
      previous = archive;
      const base = fs.realpathSync(master);
      const rel = path.relative(stageRoot, base);
      assert(!path.isAbsolute(rel) && rel.startsWith("output" + path.sep), rel);
      const desired = Array.isArray(expected) ? expected.map(engine => [engine, "fitted"]) : Object.entries(expected);
      const outcomes = widget("univ_status_table", "en");
      await outcomes.locator("tbody td").getByText(desired[0][0], { exact: true }).first().waitFor();
      const states = await outcomes.locator("tbody tr").evaluateAll(rows => rows.map(row => [row.cells[0].textContent, row.cells[1].textContent]));
      assert.deepEqual(states.sort(), desired.sort(), name);
      const simulated = name.startsWith("simulation");
      const files = [archive, ...["effects_all_models_long.csv", "predictions_all_models_long.csv", "associations_all_models_long.csv",
        ...(simulated ? ["model_status_matrix.csv"] : ["detection_effects.csv", "engine_status_matrix.csv"])]
        .map(file => path.join(base, dataDir, file)),
      path.join(base, "06_compare_models", simulated ? "compare_models_summary.csv" : "universal_benchmark_comparison.csv")];
      const hashes = Object.fromEntries(files.map(file => [file, hash(file)]));
      runs.push({ name, states, hashes });
      console.log("Benchmark completed:", name, states.map(([engine, state]) => engine + "=" + state).join(", "));
      return base;
    };
    const checkFilter = async (locale, id, column, choices, selected) => {
      const table = widget(id, locale);
      await table.waitFor();
      const index = (await headers(table)).indexOf(column);
      assert(index >= 0, locale + " " + column);
      const box = page.locator("#" + id + " .dataTables_scrollHead thead td[data-type]").nth(index);
      assert.equal(await box.getAttribute("data-type"), "factor", locale + " " + column);
      const filter = box.locator("input[placeholder]").first();
      const rowsMatch = () => page.waitForFunction(({ id, index, selected }) => {
        const cells = [...document.querySelectorAll("#" + id + " tbody tr")].map(row => row.cells[index]?.textContent);
        return cells.length > 0 && cells.every(value => value === selected);
      }, { id, index, selected });
      if (choices.length === 1) {
        assert(await filter.isDisabled(), locale + " " + column + ": single-category filter");
        await rowsMatch();
        return;
      }
      await filter.scrollIntoViewIfNeeded();
      await filter.click();
      const options = box.locator(".selectize-dropdown .option");
      for (const choice of choices) await options.getByText(choice, { exact: true }).waitFor();
      assert.deepEqual((await options.allTextContents()).sort(), choices.slice().sort(), locale + " " + column);
      await options.getByText(selected, { exact: true }).click();
      await rowsMatch();
      await box.locator(".selectize-input input").press("Escape");
      await page.locator("#" + id + " .dataTables_filter input").focus();
      await box.locator("input[placeholder]").first().evaluate(el => window.jQuery(el).val("").trigger("input"));
    };
    const each = async (name, callback) => {
      for (const [index, locale] of locales.entries()) {
        await switchLocale(locale);
        const t = key => {
          const value = packs[locale]?.[key] ?? key;
          if (reviewed.has(key)) {
            assert.equal(value, reviewed.get(key)[index], locale + ": " + key);
            checked[index].keys.add(key);
          }
          return value;
        };
        await callback(locale, t);
        checked[index].cases.push(name);
      }
      await switchLocale("en");
      const evidence = checked.map(({ keys, ...status }) => ({ ...status, keys: [...keys] }));
      fs.writeFileSync(report + ".partial", JSON.stringify({ scope: "Partial evidence only", checked: evidence, runs, errors }, null, 2) + "\n");
      console.log("Verified 15 locales:", name);
    };
    const byEngine = async (locale, id, column, expected) => {
      const selector = "#" + id + " table.studio-table-lang-" + locale + ":has(tbody)";
      const table = page.locator(selector);
      await table.waitFor();
      const index = (await headers(table)).indexOf(column);
      assert(index >= 0, locale + " " + column);
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(1000).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const engines = new Set([...document.querySelectorAll(selector + " tbody tr")].map(row => row.cells[0].textContent));
        return expected.every(name => engines.has(name));
      }, { selector, expected: Object.keys(expected) });
      const rows = await table.locator("tbody tr").evaluateAll((els, index) => els.map(row =>
        [row.cells[0].textContent, row.cells[index].textContent]), index);
      const actual = Object.fromEntries(rows);
      assert.deepEqual(actual, expected, locale + " " + id + " " + column);
      assert(rows.every(([engine, value]) => value === expected[engine]), locale + " " + column);
    };
    await mode("empirical");
    await page.locator("#univ_empirical_profile").evaluate(el => el.selectize.setValue("quick"));
    for (const key of scope === "unavailable" ? ["y", "x"] : ["y", "x", "visits", "new_x"]) await upload(key);
    const engines = ["Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "sjSDM", "boral"];
    const message = async (locale, tableId, text, engine) => {
      const table = widget(tableId, locale);
      const rows = engine ? table.locator("tbody tr").filter({ has: page.locator("td:first-child").getByText(engine, { exact: true }) })
        : table.locator("tbody");
      await rows.getByText(text, { exact: true }).first().waitFor();
    };
    const statusKey = (t, code) => t("status:" + code) === "status:" + code ? code : t("status:" + code);
    const statusNote = (t, key, code = "fitted") => t(key).replace("{status}", statusKey(t, code));
    const failedStates = {
      Hmsc: "fitted", "Hmsc-HPC": "fit_failed", jSDM: "fitted", GJAM: "fitted",
      spOccupancy: "Not applicable", sjSDM: "fit_failed", boral: "fitted"
    };
    const checkObserved = async context => each(context, async (locale, t) => {
      const id = "univ_predictions_table";
      const table = widget(id, locale);
      await table.waitFor();
      assert((await headers(table)).includes(t("Observed detection at the site")));
      await checkFilter(locale, id, t("Prediction context"), [t(training), t(context)], t(context));
      await checkFilter(locale, id, t("Prediction scale"), [t(occ), t(observed)], t(occ));
      const detection = widget("univ_detection_table", locale);
      await detection.locator("tbody td").getByText(t("Detection-process effects"), { exact: true }).first().waitFor();
      const effects = widget("univ_effects_table", locale);
      await effects.waitFor();
      const effectColumn = (await headers(effects)).includes(t("Effect type")) ? t("Effect type") : "effect_type";
      await checkFilter(locale, "univ_effects_table", effectColumn, [t("Environmental effects"), t("Occupancy-process effects")],
        t("Occupancy-process effects"));
    });
    if (scope === "detection") {
      const master = await run("observed with detection", engines);
      await message("en", "univ_detection_table", "Detection-process effects", "spOccupancy");
      const file = path.join(master, dataDir, "detection_effects.csv");
      const before = fs.readFileSync(file);
      const newline = before.indexOf(10);
      assert(newline > 0 && newline + 1 < before.length);
      const saved = file + ".qa-copy";
      assert(!fs.existsSync(saved));
      fs.renameSync(file, saved);
      try {
        // Keep the real header and fitted run state; omit only exported rows.
        fs.writeFileSync(file, before.subarray(0, newline + 1), { flag: "wx" });
        const empty = "No detection effects were exported for this run.";
        await switchLocale("zh-CN");
        await message("zh-CN", "univ_detection_table", packs["zh-CN"][empty]);
        await each("fitted with a valid header-only detection export", async (locale, t) => {
          await message(locale, "univ_detection_table", t(empty));
          await message(locale, "univ_status_table", statusKey(t, "fitted"), "spOccupancy");
        });
      } finally {
        if (fs.existsSync(file)) fs.unlinkSync(file);
        fs.renameSync(saved, file);
      }
      await switchLocale("zh-CN");
      await message("zh-CN", "univ_detection_table", "spOccupancy");
    } else if (scope === "notes") {
      await run("projection", engines);
      await each("observed notes", async (locale, t) => {
        const source = statusNote(t, "Source: standard/effects_long.csv. Run status: {status}.");
        await message(locale, "univ_effects_table", source, "Hmsc");
        await byEngine(locale, "univ_associations_table", t("Note"), Object.fromEntries(engines.filter(e => e !== "spOccupancy")
          .map(e => [e, statusNote(t, e === "Hmsc-HPC" ?
            "Hmsc-HPC associations are derived from random-level loadings, not raw Lambda. Values are not numerically interchangeable across engines. Run status: {status}." :
            "Association estimates are not numerically interchangeable across engines. Run status: {status}.")])));
        await message(locale, "univ_detection_table", t("Coefficient for the detection process, not an effect on occupancy."), "spOccupancy");
        await byEngine(locale, "univ_compare_table", t("Note"), Object.fromEntries(engines.map(e => [e, t(e === "spOccupancy" ?
          "Occupancy probability is not the observed detection target." : "No independent test responses supplied.")])));
        await byEngine(locale, "univ_status_table", t("Prediction note"), Object.fromEntries(engines.map(e =>
          [e, t("New-site prediction completed")])));
      });
    } else if (scope === "unavailable") {
      const withNoNew = await run("no surveys and no new sites", failedStates);
      const expectedReason = "No observed visits.csv was supplied. Detection histories were not generated.";
      const nativeReason = JSON.parse(fs.readFileSync(path.join(withNoNew, "03_engine_outputs/Hmsc-HPC/diagnostics/engine_status.json"), "utf8")).errors;
      assert(nativeReason.length);
      await each("no repeat surveys or prediction file", async (locale, t) => {
        await message(locale, "univ_status_table", t("Not applicable"), "spOccupancy");
        await message(locale, "univ_status_table", t(expectedReason), "spOccupancy");
        await message(locale, "univ_status_table", t("No newdata.csv supplied."), "Hmsc");
        await message(locale, "univ_detection_table", t("No observed-data detection model has been fitted."));
        await message(locale, "univ_status_table", Array.isArray(nativeReason) ? nativeReason.join("; ") : nativeReason, "Hmsc-HPC");
      });
      await upload("new_x");
      await upload("test_y");
      await run("no surveys with new sites", failedStates);
      await each("no fitted model for new sites", async (locale, t) => {
        await message(locale, "univ_status_table", t("No fitted model is available for prediction."), "spOccupancy");
        await message(locale, "univ_compare_table", t("No fitted model is available for prediction."), "Hmsc-HPC");
      });
    } else if (scales) {
      await upload("test_y");
      await run("held-out", engines);
      await each("observed effect, detection and association scales", async (locale, t) => {
        await byEngine(locale, "univ_effects_table", t("Scale"), {
          Hmsc: t("Probit link scale"), "Hmsc-HPC": t("Probit link scale"), jSDM: t("Probit link scale"),
          GJAM: t("GJAM latent scale"), spOccupancy: t("Occupancy logit link scale"),
          sjSDM: t("sjSDM probit model scale"), boral: t("Binomial logit link scale")
        });
        await byEngine(locale, "univ_associations_table", t("Association type"), {
          Hmsc: "Omega", "Hmsc-HPC": t("Association derived from Lambda ({level})").replace("{level}", "sample"),
          jSDM: t("Residual correlation"), GJAM: "corMu", sjSDM: t("Covariance"), boral: t("Residual correlation")
        });
        await byEngine(locale, "univ_associations_table", t("Scale"), {
          Hmsc: t("Engine-specific association scale"), "Hmsc-HPC": t("Derived association scale"),
          jSDM: t("Engine-specific association scale"), GJAM: t("Engine-specific association scale"),
          sjSDM: t("Engine-specific association scale"), boral: t("Engine-specific association scale")
        });
        await byEngine(locale, "univ_detection_table", t("Scale"), { spOccupancy: t("Detection logit link scale") });
      });
    } else {
      await run("projection", engines);
      await checkObserved(projected);
      await upload("test_y");
      await run("held-out", engines);
      await checkObserved(held);
    }
    if (scope !== "detection") {
      await mode("synthetic");
      const selected = scope === "unavailable" ? ["Hmsc-HPC"] : scales || scope === "notes" ?
        ["Hmsc", "jSDM", "GJAM", "spOccupancy"] : ["Hmsc", "jSDM"];
      await page.locator("#univ_engines input").evaluateAll((inputs, selected) => inputs.forEach(input => {
        if (input.checked !== selected.includes(input.value)) input.click();
      }), selected);
      for (const [key, value] of Object.entries({ n_sites: 30, n_species: 5, hmsc_samples: 12, hmsc_transient: 20,
        jsdm_mcmc: 100, jsdm_burnin: 40 })) {
        await page.locator("#univ_" + key).fill(String(value));
        await page.locator("#univ_" + key).press("Tab");
      }
      await run("simulation", scope === "unavailable" ? { "Hmsc-HPC": "fit_failed" } : selected);
      if (scope === "notes") {
        const checkAlignment = (structure, matching, matchLabel) => each(structure, async (locale, t) => {
          for (const id of ["univ_status_table", "univ_compare_table"]) {
            await byEngine(locale, id, t("Generating structure"), Object.fromEntries(selected.map(e => [e, t(structure)])));
            await byEngine(locale, id, t("Template alignment"), Object.fromEntries(selected.map(e =>
              [e, t(matching.includes(e) ? matchLabel : "Different or unknown generating structure")])));
          }
        });
        await checkAlignment("Latent probit structure", ["Hmsc", "jSDM"], "Partial match by link function");
        await page.locator("#univ_generating_structure").evaluate(el => el.selectize.setValue("logit_occupancy_detection"));
        await run("simulation occupancy", selected);
        await checkAlignment("Logit occupancy with repeated detection surveys", ["spOccupancy"], "Partial match by observation process");
      } else if (scope === "unavailable") {
        await each("fit failed and no standard estimates exported", async (locale, t) => {
          await message(locale, "univ_effects_table", statusNote(t, "No fitted effects table was exported. Run status: {status}.", "fit_failed"));
          await message(locale, "univ_associations_table", statusNote(t, "No fitted association table was exported. Run status: {status}.", "fit_failed"));
          await byEngine(locale, "univ_associations_table", t("Association type"), { "Hmsc-HPC": t("Not exported") });
          await byEngine(locale, "univ_effects_table", t("Scale"), { "Hmsc-HPC": t("Not fitted or not exported") });
        });
      } else if (scales) {
        await each("simulated effect scales", async (locale, t) => byEngine(locale, "univ_effects_table", t("Scale"), {
          Hmsc: t("Engine-specific link scale"), jSDM: t("Engine-specific link scale"),
          GJAM: t("GJAM observation or latent scale"), spOccupancy: t("Occupancy link scale")
        }));
      } else {
        await each("simulation", async (locale, t) => checkFilter(locale, "univ_predictions_table",
          t("Prediction scale"), [t("Occurrence probability")], t("Occurrence probability")));
      }
    }
    for (const { hashes } of runs) for (const [file, digest] of Object.entries(hashes)) assert.equal(hash(file), digest, file);
    assert.deepEqual(errors, []);
    for (const { entries, sha256, filename } of catalogs) {
      const sourceMessages = entries.map(row => row[0]);
      const result = checked.map(({ keys, ...status }) => {
        for (const key of sourceMessages) assert(keys.has(key), status.locale + ": missing " + key);
        return { ...status, displayed: sourceMessages.length };
      });
      fs.writeFileSync(filename, JSON.stringify({ sha256, sourceMessages, checked: result, errors, runs }, null, 2) + "\n");
    }
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
