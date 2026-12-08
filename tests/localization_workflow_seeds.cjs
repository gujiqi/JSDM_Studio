const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const [url, evidence] = process.argv.slice(2);
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-workflow-seeds-01.psv");
const hpcSource = read("i18n/reviewed-hmschpc-seed-replay-01.psv");
const parse = bytes => bytes.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const rows = [parse(hpcSource)[0], ...parse(source).slice(1)];
const phrases = rows.map(row => row[0]);
const sha = data => crypto.createHash("sha256").update(data).digest("hex");
const settings = [
  ["Hmsc Workflow", "hmsc_seed", "seed", 8801, "Initializes the random-number generator. The Studio default is 1234. Record the data, settings and software versions as well when reproducing a run."],
  ["Hmsc-HPC Workflow", "hmschpc_seed", "rngseed", 0, phrases[0]],
  ["jSDM Workflow", "jsdm_seed", "seed", 8803, phrases[1]],
  ["GJAM Workflow", "gjam_seed", "seed", 8804, phrases[2]],
  ["spOccupancy Workflow", "spocc_seed", "seed", 8805, phrases[2]],
  ["s-jSDM Workflow", "sjsdm_seed", "seed", 8806, phrases[3]],
  ["boral Workflow", "boral_seed", "mcmc.control$seed", 8807, phrases[4]],
  ["Universal Benchmark", "univ_seed", "Simulation seed", 8808, "Random-number seed for reproducing simulated data with the same settings and software versions."]
];
const stableCodes = ["seed", "rngseed", "mcmc.control$seed"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [], downloads = {};
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(tab => {
        studioNavigate(tab);
        const pane = [...document.querySelectorAll(".tab-pane")].find(el => el.dataset.value === tab);
        pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
        pane.querySelectorAll("details").forEach(details => { details.open = true; });
      }, tab);
      if (tab === "Universal Benchmark") {
        const synthetic = page.locator('input[name="univ_data_source"][value="synthetic"]');
        if (!await synthetic.isChecked()) await synthetic.check();
      }
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const bound = async (id, value) => page.waitForFunction(({id, value}) =>
      Shiny.shinyapp.$inputValues[id + ":shiny.number"] === value, {id, value});
    await change("en");
    for (const [tab, id, , value] of settings) {
      await open(tab);
      const number = page.locator("#" + id);
      assert.equal(await number.inputValue(), id === "univ_seed" ? "20260601" : "1234");
      assert.equal(await number.getAttribute("min"), id === "hmschpc_seed" ? "0" : "1");
      assert.equal(await number.getAttribute("step"), "1");
      if (id === "boral_seed") {
        await page.locator("#" + id + "_range").evaluate((el, value) => {
          el.value = value;
          el.dispatchEvent(new Event("input", { bubbles: true }));
          el.dispatchEvent(new Event("change", { bubbles: true }));
        }, String(value));
      } else {
        await number.fill(String(value));
        await number.press("Tab");
      }
      await bound(id, value);
    }
    for (const [i, locale] of locales.entries()) {
      await page.setViewportSize({ width: 1180, height: 800 });
      await change(locale);
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const t = key => pack[key] ?? key;
      assert(rows.every(row => t(row[0]) === row[i]));
      for (const code of stableCodes) assert.equal(t(code), code, locale + " " + code);
      const matched = new Set();
      const fields = [];
      for (const [tab, id, code, value, help] of settings) {
        await open(tab);
        const group = page.locator('[data-sync-id="' + id + '"]');
        const label = group.locator('label[for="' + id + '_range"]');
        const number = page.locator("#" + id);
        await number.waitFor();
        await page.waitForFunction(({id, help}) => document.getElementById(id + "-meaning")?.textContent.trim() === help,
          {id, help: t(help)});
        assert.equal((await label.textContent()).trim(), t(code));
        if (id !== "univ_seed") {
          assert.equal(await label.locator("[data-studio-no-i18n]").textContent(), code);
          assert.equal(await number.getAttribute("aria-label"), locale === "en" ? code + " value" : code + " · " + t("Value"));
        }
        assert.equal(await number.inputValue(), String(value));
        assert.equal(await group.locator('input[type="range"]').inputValue(), String(value));
        assert((await number.getAttribute("aria-describedby")).includes(id + "-meaning"));
        await bound(id, value);
        for (const width of [390, 1180]) {
          await page.setViewportSize({ width, height: 800 });
          const inBounds = await group.evaluate(el => {
            const bounds = [el, el.querySelector("label"), el.querySelector("input[type=range]")].map(x => x.getBoundingClientRect());
            return bounds.every(r => r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1);
          });
          assert(inBounds, locale + " " + id + " " + width);
          if (width === 390 && id === "boral_seed" && ["vi", "ar"].includes(locale))
            await group.screenshot({ path: path.join(path.dirname(evidence), "workflow-seed-" + locale + ".png") });
        }
        if (phrases.includes(help)) matched.add(help);
        fields.push({ id, code, value });
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("seed");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      const expected = settings.map(([, id, code, , help]) => [id, t(code), t(help)]);
      await page.waitForFunction(({selector, expected}) => {
        const all = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expected.every(([id, label, help]) => all.get(id)?.[0] === label && all.get(id)?.[1] === help);
      }, {selector, expected});
      if (["en", "vi", "ar"].includes(locale)) {
        const event = page.waitForEvent("download");
        await page.locator("#parameter_dictionary_download").click();
        const bytes = fs.readFileSync(await (await event).path());
        assert(bytes.toString("utf8").includes('"boral_seed","mcmc.control$seed","' + phrases[4] + '"'));
        downloads[locale] = sha(bytes);
      }
      checked.push({ locale, displayed: matched.size, fields, dictionary: true, widths: [390, 1180] });
    }
    assert.equal(new Set(Object.values(downloads)).size, 1, "English CSV changed when switching locale");
    assert.deepEqual(errors, []);
    fs.writeFileSync(evidence, JSON.stringify({ sha256: sha(source), hpcCatalogSha256: sha(hpcSource),
      sourceMessages: phrases, checked, downloads, errors }, null, 2) + "\n");
    console.log("Reviewed seven workflow seeds plus the benchmark seed in all 15 locales; parameters, values and English CSV stayed unchanged.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
