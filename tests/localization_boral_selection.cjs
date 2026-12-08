const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(report && stage && new URL(url).hostname === "127.0.0.1", "Expected a localhost QA server, report and staging directory");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-boral-selection-01.psv");
const rows = source.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const fields = [
  ["boral_which_traits", "which.traits", "1,2;0;2"],
  ["boral_ssvs_index", "prior.control$ssvs.index", "-1,0,2,2"],
  ["boral_ssvs_traitsindex", "prior.control$ssvs.traitsindex", "0,-1;-1;0"],
  ["boral_ssvs_g", "prior.control$ssvs.g", "0.001"],
  ["boral_save_model", "save.model", true]
];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => { details.open = true; });
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    await change("en");
    await open("boral Workflow");
    for (const [id, , value] of fields) {
      const field = page.locator("#" + id);
      if (typeof value === "boolean") await field.setChecked(value);
      else {
        await field.fill(value);
        await field.press("Tab");
      }
    }
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("boral Workflow");
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const expected = [];
      for (const [j, [id, label, value]] of fields.entries()) {
        const [english] = rows[j];
        const message = rows[j][i];
        assert.equal(pack[english] ?? english, message);
        const field = page.locator("#" + id);
        const row = page.locator('[data-studio-control="' + id + '"]');
        await page.locator("#" + id + "-meaning").getByText(message, { exact: true }).waitFor();
        assert.equal(await row.locator(".studio-setting-label [data-studio-no-i18n]").first().textContent(), label);
        assert.equal(typeof value === "boolean" ? await field.isChecked() : await field.inputValue(), value);
        await page.waitForFunction(({ id, value }) => {
          const inputs = Shiny.shinyapp.$inputValues;
          return id === "boral_ssvs_g" ? inputs[id + ":shiny.number"] === Number(value) : inputs[id] === value;
        }, { id, value });
        expected.push([id, label, message]);
      }
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        assert(await page.evaluate(ids => ids.every(id => {
          const row = document.querySelector('[data-studio-control="' + id + '"]');
          return [row.querySelector(".studio-setting-label"), document.getElementById(id + "-meaning")]
            .map(el => el.getBoundingClientRect())
            .every(r => r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1);
        }), fields.map(field => field[0])), locale + " " + width);
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("boral_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expected.every(([id, label, message]) => byId.get(id)?.[0] === label && byId.get(id)?.[1] === message);
      }, { selector, expected });
      checked.push({ locale, displayed: expected.length, dictionary: true, widths: [390, 1180] });
    }
    assert.deepEqual(errors, []);
    const adapterCheck = [
      'source("R/boral_adapter.R")',
      'source("R/studio_plot_exports.R")',
      'out <- tempfile(); dir.create(file.path(out,"tables"),recursive=TRUE)',
      'script <- write_boral_reproducible_script(out)',
      'names <- c("%||%","parse_numeric_vector","parse_which_traits","parse_ssvs_index","parse_ssvs_traitsindex")',
      'for (expr in parse(script)) if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) && as.character(expr[[2]]) %in% names) eval(expr)',
      'grouped <- parse_which_traits("1,2;0;2", 2, 2)',
      'stopifnot(identical(grouped, list(c(1L,2L),0L,2L)), identical(parse_which_traits("2",2,2), rep(list(2L),3)))',
      'stopifnot(identical(parse_ssvs_traitsindex("0,-1;-1;0",TRUE,grouped),list(c(0L,-1L),-1L,0L)))',
      'stopifnot(identical(parse_ssvs_traitsindex("",TRUE,grouped),list(c(0L,0L),-1L,0L)))',
      'stopifnot(identical(parse_ssvs_index("-1,0,2,2",TRUE,4),c(-1L,0L,2L,2L)), identical(parse_ssvs_index("",TRUE,4),rep(0L,4)))',
      'cat("boral", as.character(packageVersion("boral")), "parser checks passed")'
    ];
    const adapter = execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", adapterCheck.join("; ")], { cwd: stage, encoding: "utf8" }).trim();
    assert.match(adapter, /parser checks passed/u);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, adapter, errors
    }, null, 2) + "\n");
    console.log("Verified five boral selection and JAGS settings across 15 locales and exercised the R parser branches.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
