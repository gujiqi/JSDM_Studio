const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, profileReport, samplerReport, stage] = process.argv.slice(2);
assert(url && profileReport && samplerReport && stage && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_settings.cjs QA_URL PROFILE_REPORT SAMPLER_REPORT STAGE");
const load = name => {
  const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-" + name + "-01.psv"));
  const entries = bytes.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
    .map(line => line.split("|"));
  return { entries, sha256: crypto.createHash("sha256").update(bytes).digest("hex") };
};
const profiles = load("profile-controls");
const samplers = load("samplers");
const labels = { recovery: "Recovery profile", quick: "Quick-check profile", association_stress: "Association stress-test profile" };
const structures = {
  probit_latent: "Latent probit structure",
  logit_occupancy_detection: "Logit occupancy with repeated detection surveys"
};
const sliders = [
  ["univ_hmsc_samples","Hmsc samples","Posterior draws retained per chain after burn-in and thinning.",500],
  ["univ_hmsc_transient","Hmsc transient","Initial MCMC iterations discarded before collecting posterior draws.",500],
  ["univ_hmsc_thin","Hmsc thin","Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing.",1],
  ["univ_hmsc_nChains","Hmsc nChains","Number of MCMC chains to run. This is not the number of parallel workers.",2],
  ["univ_hmschpc_samples","Hmsc-HPC samples","Posterior draws retained per chain after burn-in and thinning.",500],
  ["univ_hmschpc_transient","Hmsc-HPC transient","Initial MCMC iterations discarded before collecting posterior draws.",500],
  ["univ_hmschpc_thin","Hmsc-HPC thin","Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing.",1],
  ["univ_hmschpc_chains","Hmsc-HPC chains","Number of MCMC chains to run. This is not the number of parallel workers.",1],
  ["univ_jsdm_burnin","jSDM burnin","Initial MCMC iterations discarded before collecting posterior draws.",200],
  ["univ_jsdm_mcmc","jSDM mcmc","Iterations after burn-in and before thinning. Retained draws per chain: mcmc / thin.",300],
  ["univ_jsdm_thin","jSDM thin","Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing.",5],
  ["univ_gjam_ng","GJAM ng","Total MCMC iterations, including burn-in.",700],
  ["univ_gjam_burnin","GJAM burnin","Initial MCMC iterations discarded before collecting posterior draws.",150],
  ["univ_spocc_n_batch","spOccupancy n.batch","Number of MCMC batches per chain. Total iterations are n.batch * batch.length.",30],
  ["univ_spocc_batch_length","spOccupancy batch.length","Iterations per MCMC batch. Total iterations are n.batch * batch.length.",10],
  ["univ_spocc_n_burn","spOccupancy n.burn","Initial MCMC iterations discarded before collecting posterior draws.",100],
  ["univ_spocc_n_thin","spOccupancy n.thin","Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing.",5],
  ["univ_spocc_n_chains","spOccupancy n.chains","Number of MCMC chains to run. This is not the number of parallel workers.",1],
  ["univ_sjsdm_iter","sjSDM iter","Number of fitting iterations during optimization.",100],
  ["univ_sjsdm_sampling","sjSDM sampling","Number of Monte Carlo samples for likelihood integration, not posterior draws.",1000],
  ["univ_sjsdm_step_size","sjSDM step_size","Batch size for stochastic gradients. Studio caps it at the number of data rows.",32],
  ["univ_sjsdm_learning_rate","sjSDM learning_rate","Learning rate used by the Adamax optimizer.",0.01],
  ["univ_sjsdm_weight_decay","sjSDM weight_decay","Adamax weight decay. It is separate from the regularization of species associations.",0],
  ["univ_sjsdm_biotic_lambda","sjSDM biotic_lambda","Strength of the penalty on off-diagonal species covariance terms.",0.001],
  ["univ_boral_n_burnin","boral n.burnin","Initial MCMC iterations discarded before collecting posterior draws.",250],
  ["univ_boral_n_iteration","boral n.iteration","Total MCMC iterations, including burn-in.",750],
  ["univ_boral_n_thin","boral n.thin","Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing.",10],
];
const signals = ["effect_scale", "association_strength", "residual_sd", "observation_noise_sd"];
const hash = file => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
const renderPause = () => new Promise(resolve => setTimeout(resolve, 10));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [];
  const checked = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 }, acceptDownloads: true });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert([...profiles.entries, ...samplers.entries].every(row => row.length === locales.length));
    const packs = Object.fromEntries(locales.slice(1).map(code => [code,
      JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + code + ".json"), "utf8"))]));
    const t = (locale, key) => packs[locale]?.[key] ?? key;
    const open = async (name, change) => page.evaluate(({ name, change }) => {
      if (change) studioNavigate(name);
      const pane = document.querySelector('.tab-pane[data-value="' + name + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    }, { name, change });
    const mode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
    };
    const set = (id, value) => page.locator("#" + id).evaluate((el, value) => el.selectize.setValue(value), value);
    const starter = page.locator("#univ_hmsc_samples");
    const configuration = page.locator("#univ_truth_profile + .selectize-control");
    const validateOptions = async (id, locale, expected) => {
      const select = page.locator("#" + id);
      const visible = page.locator("#" + id + " + .selectize-control .selectize-input");
      await visible.click();
      const labels = Object.fromEntries(Object.entries(expected).map(([code, key]) => [code, t(locale, key)]));
      await page.waitForFunction(({ id, labels }) => {
        const control = document.getElementById(id)?.selectize;
        if (!control?.isOpen) return false;
        const key = control.settings.labelField;
        return Object.entries(labels).every(([code, label]) => control.options[code]?.[key] === label);
      }, { id, labels }, { timeout: 8000 }).catch(async cause => {
        const snapshot = await select.evaluate(el => ({ open: el.selectize.isOpen, options: el.selectize.options }));
        throw Error(locale + ": options for " + id + " " + JSON.stringify(snapshot), { cause });
      });
      const raw = await select.evaluate(el => Object.keys(el.selectize.options));
      assert.deepEqual(raw.slice().sort(), Object.keys(expected).sort(), locale + ": values for " + id);
      await visible.locator("input").press("Escape");
    };
    await open("Universal Benchmark", true);
    await mode("synthetic");
    await configuration.waitFor();
    await set("univ_truth_profile", "association_stress");
    await set("univ_generating_structure", "logit_occupancy_detection");
    const signalValues = await Promise.all(signals.map(id => page.locator("#univ_" + id).inputValue()));
    const rowSelector = "[data-sync-id]";
    for (const [index, locale] of locales.entries()) {
      await change(locale);
      for (const entry of [...profiles.entries, ...samplers.entries]) assert.equal(t(locale, entry[0]), entry[index], locale + ": " + entry[0]);
      const truthHelp = profiles.entries[4][index];
      await page.waitForFunction(({ label, help }) =>
        document.getElementById("univ_truth_profile-label")?.textContent.trim() === label &&
        document.getElementById("univ_truth_profile-meaning")?.textContent.trim() === help,
      { label: profiles.entries[0][index], help: truthHelp });
      await validateOptions("univ_truth_profile", locale, labels);
      await validateOptions("univ_generating_structure", locale, structures);
      assert.equal(await page.locator("#univ_truth_profile").inputValue(), "association_stress");
      assert.equal(await page.locator("#univ_generating_structure").inputValue(), "logit_occupancy_detection");
      assert.deepEqual(await Promise.all(signals.map(id => page.locator("#univ_" + id).inputValue())), signalValues);
      const expected = sliders.map(([id, label, help, value]) => ({ id, label, help: t(locale, help), value }));
      const mismatches = ({ expected, rowSelector, wait }) => {
        const differences = expected.flatMap(item => {
          const row = document.querySelector(rowSelector + '[data-sync-id="' + item.id + '"]');
          const actual = {
            label: row?.querySelector('label[for="' + item.id + '_range"]')?.textContent.trim(),
            help: document.getElementById(item.id + "-meaning")?.textContent.trim(),
            value: Number(row?.querySelector('input[type="number"]')?.value)
          };
          return Object.keys(actual).every(key => actual[key] === item[key]) ? [] : [{ item, actual }];
        });
        return wait ? differences.length === 0 : differences.slice(0, 3);
      };
      await page.waitForFunction(mismatches, { expected, rowSelector, wait: true }, { timeout: 8000 }).catch(async cause => {
        const snapshot = await page.evaluate(mismatches, { expected, rowSelector, wait: false });
        throw Error(locale + ": sampler controls " + JSON.stringify(snapshot), { cause });
      });
      await page.setViewportSize({ width: 390, height: 800 });
      await page.waitForFunction(({ expected, truthHelp }) => {
        const elements = expected.map(({ id }) => document.getElementById(id + "-meaning"));
        const profileHelp = document.getElementById("univ_truth_profile-meaning");
        if (profileHelp?.textContent.trim() !== truthHelp) return false;
        elements.push(profileHelp);
        return document.documentElement.scrollWidth <= innerWidth + 1 &&
          elements.every(el => el && el.clientWidth > 0 && el.scrollWidth <= el.clientWidth + 1);
      }, { expected, truthHelp });
      await page.setViewportSize({ width: 1180, height: 800 });
      for (const type of ["builtin", "upload"]) {
        await mode(type);
        await configuration.waitFor({ state: "hidden" });
        await starter.waitFor();
        assert(!(await page.locator("#univ_n_sites").isVisible()), type);
      }
      await mode("empirical");
      await starter.waitFor({ state: "hidden" });
      await page.waitForFunction(value => {
        const help = document.getElementById("univ_empirical_profile-meaning");
        return help?.getClientRects().length && help.textContent.trim() === value;
      }, profiles.entries[5][index]);
      await mode("synthetic");
      await configuration.waitFor();
      assert.equal(await page.locator("#univ_truth_profile").inputValue(), "association_stress", locale);
      checked.push({ locale, samplerControls: expected.length, rawValues: true, dataModes: 4, widths: [1180, 390] });
    }
    console.log("Profile, modes and all sampler controls verified in 15 languages.");
    await change("en");
    await set("univ_generating_structure", "probit_latent");
    const generated = [];
    for (const profile of Object.keys(labels)) {
      await set("univ_truth_profile", profile);
      await page.locator("#univ_generate").click();
      const folder = await page.waitForFunction(() => {
        const text = document.getElementById("univ_data_summary")?.textContent ?? "";
        const line = text.trim().split(/\r?\n/u).find(line =>
          line.startsWith("Data folder: ") && /\/studio_simulation_[^/]+$/u.test(line));
        return line?.slice("Data folder: ".length);
      }, null, { timeout: 70000 }).then(handle => handle.jsonValue());
      const relative = path.relative(fs.realpathSync(stage), fs.realpathSync(folder));
      assert(!path.isAbsolute(relative) && !relative.startsWith(".." + path.sep), relative);
      const metadata = path.join(folder, "truth/data_generation_config.yml");
      const deadline = Date.now() + 30000;
      while (!fs.existsSync(metadata) || !fs.readFileSync(metadata, "utf8").includes("truth_profile: " + profile)) {
        assert(Date.now() < deadline, "Preset was not recorded: " + profile);
        await renderPause();
      }
      const files = ["Y_occurrence.csv", "Y_count.csv", "Y_normal.csv", "XData.csv",
        "truth/true_environment_effects.csv", "truth/true_species_associations.csv"];
      generated.push({ profile, hashes: Object.fromEntries(files.map(file => [file, hash(path.join(folder, file))])) });
    }
    for (const entry of generated) assert.deepEqual(entry.hashes, generated[0].hashes, entry.profile);
    assert.deepEqual(errors, []);
    fs.writeFileSync(profileReport, JSON.stringify({
      sha256: profiles.sha256, sourceMessages: profiles.entries.map(row => row[0]),
      checked: checked.map(row => ({ ...row, displayed: profiles.entries.length })), errors, generated
    }, null, 2) + "\n");
    console.log("Same sliders and seed produce identical data in all three profile choices.");

    await open("Guides", true);
    const exported = {};
    for (const locale of locales) {
      await change(locale);
      const table = page.locator("#parameter_dictionary_table table.studio-table-lang-" + locale + ":has(tbody)");
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("univ_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      const expect = sliders.map(([id, label, help]) => ({ id, label, help: t(locale, help) }));
      await page.waitForFunction(({ selector, expect }) => {
        const rows = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expect.every(({ id, label, help }) => rows.get(id)?.[0] === label && rows.get(id)?.[1] === help);
      }, { selector: "#parameter_dictionary_table table.studio-table-lang-" + locale, expect });
      if (["en", "zh-CN"].includes(locale)) {
        const pending = page.waitForEvent("download");
        await page.locator("#parameter_dictionary_download").click();
        exported[locale] = hash(await (await pending).path());
      }
    }
    assert.equal(exported.en, exported["zh-CN"], "Parameter reference CSV changed by locale");
    assert.deepEqual(errors, []);
    fs.writeFileSync(samplerReport, JSON.stringify({
      sha256: samplers.sha256, sourceMessages: samplers.entries.map(row => row[0]),
      checked: checked.map(row => ({ ...row, displayed: samplers.entries.length, guidesRows: sliders.length })),
      errors, exported, rawIdentifiers: Object.fromEntries(sliders.map(([id, label]) => [id, label]))
    }, null, 2) + "\n");
    console.log("Guides match all 27 controls and the CSV is unchanged by locale.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
