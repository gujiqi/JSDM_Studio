const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [report, normal, missingModules, noPython] = process.argv.slice(2);
assert(report && [normal, missingModules, noPython].every(url => new URL(url).hostname === "127.0.0.1"),
  "Usage: node tests/localization_benchmark_preflight.cjs REPORT DEFAULT_URL MISSING_MODULES_URL NO_PYTHON_URL");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-dependency-preflight-01.psv"));
const rows = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const reviewed = new Map(rows.map(row => [row[0], row]));
const rPackages = ["shiny", "DT", "yaml", "jsonlite", "zip", "Hmsc", "coda", "ape", "jSDM", "gjam", "spOccupancy",
  "sjSDM", "reticulate", "boral", "rjags", "R2jags"];
const pythonPackages = [
  ...["numpy", "pandas", "patsy", "PyYAML", "h5py", "scipy", "tensorflow", "tensorflow_probability", "ujson", "pyhmsc"]
    .map(name => "Hmsc-HPC Python:" + name),
  ...["torch", "torch_optimizer", "pyro", "madgrad"].map(name => "sjSDM Python:" + name)
];
const runtime = "Shared Python runtime";
const help = "Checks whether R packages and Python modules can load, locates the Python executable, and checks whether rjags can load. It does not fit a model.";
const widths = [1180, 390];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = new Map();
  const errors = [];
  const environments = {};
  try {
    for (const [scenario, url] of Object.entries({ normal, missingModules, noPython })) {
      const page = await browser.newPage({ viewport: { width: widths[0], height: 800 } });
      page.on("pageerror", e => errors.push(scenario + ": " + e.message));
      await page.goto(url, { waitUntil: "networkidle" });
      await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
      const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
      assert.equal(locales.length, 15);
      assert(rows.every(row => row.length === locales.length));
      await page.evaluate(() => {
        studioNavigate("Universal Benchmark");
        const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
        pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      });
      let t, record, table;
      const setLocale = async (locale, index) => {
        if (!checked.has(locale)) checked.set(locale, { locale, keys: new Set(), states: [] });
        record = checked.get(locale);
        const pack = index ? JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8")) : {};
        t = (key, tableHeader = false) => {
          const code = tableHeader && Object.hasOwn(pack, "table:" + key) ? "table:" + key : key;
          if (index) assert(Object.hasOwn(pack, code), locale + ": missing " + code);
          const value = pack[code] ?? key;
          if (reviewed.has(key)) {
            assert.equal(value, reviewed.get(key)[index], locale + ": " + key);
            record.keys.add(key);
          }
          return value;
        };
        await page.selectOption("#studio-language", locale);
        await page.waitForFunction(code => document.documentElement.lang === code, locale);
        table = page.locator("#univ_preflight_table table.studio-table-lang-" + locale + ":has(tbody)");
        await table.waitFor({ timeout: 150000 });
      };
      const click = page.locator("#univ_preflight");
      if (scenario === "normal") {
        for (const [index, locale] of locales.entries()) {
          await setLocale(locale, index);
          await click.locator("..").getByText(t(help), { exact: true }).waitFor();
          await table.locator("tbody td").getByText(t("Dependency preflight has not been run."), { exact: true }).waitFor();
          record.states.push("not run");
        }
      }
      await setLocale("en", 0);
      await click.click();
      await table.getByText("shiny", { exact: true }).waitFor({ timeout: 150000 });
      let versions = null;
      for (const [index, locale] of locales.entries()) {
        await setLocale(locale, index);
        await table.evaluate(el => window.jQuery(el).DataTable().page.len(50).draw());
        await page.waitForFunction(() => document.querySelectorAll("#univ_preflight_table tbody tr").length === 32);
        const cells = await table.locator("tbody tr").evaluateAll(els => els.map(el => [...el.cells].map(cell => cell.textContent)));
        const headers = await table.evaluate(el => window.jQuery(el).DataTable().columns().header().toArray().map(node => node.textContent));
        assert.deepEqual(headers, ["Component", "Kind", "Available", "Version", "Note"].map(key => t(key, true)), locale);
        const data = new Map(cells.map(([name, ...rest]) => [name === t(runtime) ? runtime : name, rest]));
        assert.deepEqual([...data.keys()], [...rPackages, runtime, ...pythonPackages, "JAGS"], locale + ": identifiers");
        const actualVersions = {};
        const check = (name, type, available, note) => {
          const [kind, ok, version, observed] = data.get(name);
          assert.equal(kind, t(type), locale + ": " + name);
          assert.equal(ok, t(available ? "Yes" : "No"), locale + ": " + name);
          assert.equal(observed, t(note), locale + ": " + name);
          actualVersions[name] = version;
          if (!available) assert.equal(version, "", name);
        };
        const missingR = new Set(["rjags", "R2jags", "boral"]);
        for (const name of rPackages) {
          const found = !(scenario === "missingModules" && missingR.has(name));
          check(name, "R package", found, found ? "Loaded successfully" : "Not installed or could not be loaded");
          if (found) assert.match(actualVersions[name], /^\d+(\.\d+)+/, name);
        }
        check(runtime, "Runtime environment", scenario !== "noPython", scenario === "noPython" ?
          "Python was not found. Check the installation instructions for your platform." : "Used by Hmsc-HPC and sjSDM");
        if (scenario !== "noPython") assert(fs.existsSync(actualVersions[runtime]), actualVersions[runtime]);
        for (const name of pythonPackages) {
          check(name, "Python package", scenario === "normal", scenario === "normal" ? "Imported successfully" :
            scenario === "noPython" ? "Python interpreter unavailable; import not tested" :
              "Import failed. Check the dependency diagnostics for your platform.");
        }
        check("JAGS", "System dependency", scenario !== "missingModules", "boral requires JAGS and the R packages rjags and R2jags.");
        if (scenario !== "missingModules") assert.match(actualVersions.JAGS, /^\d+(\.\d+)+/);
        if (!versions) versions = actualVersions;
        else assert.deepEqual(actualVersions, versions, locale + ": runtime path and versions");
        for (const width of widths) {
          await page.setViewportSize({ width, height: 800 });
          await page.waitForFunction(() => {
            const bound = document.querySelector("#univ_preflight_table .dataTables_scrollBody")?.getBoundingClientRect();
            return bound && bound.width > 0 && bound.left >= -1 && bound.right <= innerWidth + 1;
          });
        }
        await page.setViewportSize({ width: widths[0], height: 800 });
        record.states.push(scenario);
      }
      environments[scenario] = versions;
      await page.close();
      console.log("Verified benchmark preflight:", scenario);
    }
    assert.deepEqual(errors, []);
    const results = [...checked.values()].map(({ keys, ...locale }) => {
      assert.deepEqual([...keys].sort(), [...reviewed.keys()].sort(), locale.locale);
      return { ...locale, displayed: keys.size, widths };
    });
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages: [...reviewed.keys()], checked: results, errors, environments
    }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
