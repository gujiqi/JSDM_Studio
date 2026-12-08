const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, variant, stage] = process.argv.slice(2);
assert(!variant || (variant === "--size" && stage));
const size = variant === "--size";
assert(url && report && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_simulation_signals.cjs QA_URL REPORT [--size STAGE]");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-simulation-" +
  (size ? "size" : "signals") + "-01.psv"));
const rows = catalog.toString("utf8").trimEnd().split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const fields = size ? ["n_sites", "n_species", "n_visits", "seed"] :
  ["effect_scale", "association_strength", "residual_sd", "observation_noise_sd"];
const defaults = size ? [120, 12, 3, 20260601] : [1.6, 1.65, 1.05, 0.15];
const custom = size ? [130, 13, 4, 20260730] : [1.9, 0, 0.65, 0.3];
const noteId = size ? "univ_simulation_size_note" : "univ_recovery_note";
assert(rows.length === (size ? 10 : fields.length + 1) && rows.every(row => row.length === locales.length));
const expected = texts => ({
  labels: size ? fields.map((_, i) => texts[i * 2]) : fields,
  helpers: size ? fields.map((_, i) => texts[i * 2 + 1]) : texts.slice(0, fields.length),
  note: texts.at(-1), checkbox: size ? texts.at(-2) : null
});
const sha256 = bytes => crypto.createHash("sha256").update(bytes).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = section => page.evaluate(section => {
      studioNavigate(section);
      const pane = document.querySelector('.tab-pane[data-value="' + section + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    }, section);
    const mode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const labelsInLocale = async index => {
      const locale = locales[index];
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
      return rows.map(row => row[index]);
    };
    const input = label => page.locator("#univ_" + label);
    const values = () => Promise.all(fields.map(async field => Number(await input(field).inputValue())));
    const allowFull = page.locator("#univ_allow_large");
    await open("Universal Benchmark");
    await mode("synthetic");
    assert.deepEqual(await values(), defaults);
    for (const [i, field] of fields.entries()) await input(field).fill(String(custom[i]));
    if (size) {
      assert(await allowFull.isChecked());
      await allowFull.uncheck();
    }

    for (const [index, locale] of locales.entries()) {
      const display = expected(await labelsInLocale(index));
      for (const width of [1180, 390]) {
        await page.setViewportSize({ width, height: 800 });
        await page.waitForFunction(({ fields, display, noteId }) => {
          const prose = fields.map(field => document.getElementById("univ_" + field + "-meaning"));
          prose.push(document.getElementById(noteId));
          const texts = [...display.helpers, display.note];
          return document.documentElement.scrollWidth <= innerWidth + 1 &&
            fields.every((field, i) => document.querySelector('label[for="univ_' + field + '_range"]')
              ?.textContent.trim() === display.labels[i]) &&
            (!display.checkbox || document.getElementById("univ_allow_large")
              ?.closest("label")?.textContent.trim() === display.checkbox) &&
            prose.every((element, i) => element?.textContent.trim() === texts[i] &&
              element.clientWidth > 0 && element.scrollWidth <= element.clientWidth + 1);
        }, { fields, display, noteId }, { timeout: 12000 });
      }
      await page.setViewportSize({ width: 1180, height: 800 });
      for (const value of ["builtin", "upload", "empirical"]) {
        await mode(value);
        await page.locator("#" + noteId).waitFor({ state: "hidden" });
      }
      await mode("synthetic");
      await page.locator("#" + noteId).waitFor();
      assert.deepEqual(await values(), custom, locale);
      if (size) assert(!(await allowFull.isChecked()), locale);
      checked.push({ locale, displayed: rows.length, widths: [1180, 390], dataModes: 4, rawValues: true });
    }
    const generated = [];
    if (size) {
      await labelsInLocale(0);
      for (const [full, seed] of [[true, custom[3]], [false, custom[3]], [false, custom[3] + 1], [false, custom[3]]]) {
        await allowFull.setChecked(full);
        await input("seed").fill(String(seed));
        await page.locator("#univ_generate").click();
        const folder = await page.waitForFunction(() => {
          const text = document.getElementById("univ_data_summary")?.textContent ?? "";
          const line = text.split(/\r?\n/u).find(line =>
            line.startsWith("Data folder: ") && /\/studio_simulation_[^/]+$/u.test(line));
          return line?.slice("Data folder: ".length);
        }, null, { timeout: 30000 }).then(handle => handle.jsonValue());
        const relative = path.relative(fs.realpathSync(stage), fs.realpathSync(folder));
        assert(!path.isAbsolute(relative) && !relative.startsWith(".." + path.sep), relative);
        const metadata = path.join(folder, "truth/data_generation_config.yml");
        const enabled = full ? "(?:yes|true)" : "(?:no|false)";
        const cfg = new RegExp("^seed: " + seed + "\\r?$[\\s\\S]*^allow_large: " + enabled + "\\r?$", "mi");
        const deadline = Date.now() + 30000;
        while (!fs.existsSync(metadata) || !cfg.test(fs.readFileSync(metadata, "utf8"))) {
          assert(Date.now() < deadline, JSON.stringify({ full, seed, folder }));
          await new Promise(resolve => setTimeout(resolve, 30));
        }
        const [sites, species, visits] = full ? custom : [40, 8, custom[2]];
        const matrixFiles = ["Y_occurrence.csv", "Y_count.csv", "Y_normal.csv", "spOccupancy_y_detection.csv"];
        const hashes = {};
        for (const filename of matrixFiles) {
          const bytes = fs.readFileSync(path.join(folder, filename));
          const lines = bytes.toString("utf8").trimEnd().split(/\r?\n/u);
          assert.equal(lines.length - 1, sites, filename);
          const columns = filename === "spOccupancy_y_detection.csv" ? species * visits : species;
          assert.equal(lines[0].split(",").length - 1, columns, filename);
          if (columns !== species) {
            const lastSpecies = String(species).padStart(2, "0");
            assert(lines[0].endsWith('"sp_' + lastSpecies + "_rep" + visits + '"'), filename);
          }
          hashes[filename] = sha256(bytes);
        }
        generated.push({ full, seed, sites, species, visits, hashes });
      }
      assert.notEqual(generated[1].hashes["Y_occurrence.csv"], generated[2].hashes["Y_occurrence.csv"]);
      assert.deepEqual(generated[1].hashes, generated[3].hashes);
    }
    await open("Guides");
    for (const [index, locale] of locales.entries()) {
      const display = expected(await labelsInLocale(index));
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)");
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("univ_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      await page.waitForFunction(({ selector, fields, display }) => {
        const rendered = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return fields.every((field, i) => rendered.get("univ_" + field)?.[0] === display.labels[i] &&
          rendered.get("univ_" + field)?.[1] === display.helpers[i]);
      }, { selector, fields, display });
      checked[index].guideRows = fields.length;
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: sha256(catalog), sourceMessages: rows.map(row => row[0]), checked, errors,
      ...(size ? { generated } : {})
    }, null, 2) + "\n");
    console.log("Simulation controls, explanatory note and guide rows passed in all 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
