const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, reportDir, stage, mode, resume] = process.argv.slice(2);
assert(url && reportDir && stage && ["notifications", "input-diagnostics"].includes(mode) &&
  (!resume || resume === "--resume") && new URL(url).hostname === "127.0.0.1",
"Usage: node tests/localization_benchmark_diagnostics.cjs QA_URL REPORT_DIR STAGE notifications|input-diagnostics");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-" + mode + "-01.psv"));
const rows = catalog.toString("utf8").trimEnd().split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const keys = rows.map(row => row[0]);
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const packs = { en: {}, ...Object.fromEntries(locales.slice(1).map(code => [code,
  JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + code + ".json"), "utf8"))])) };
const sha = data => crypto.createHash("sha256").update(data).digest("hex");
const t = (code, key, fields = {}) => (packs[code][key] ?? key)
  .replace(/\{(\w+)\}/gu, (match, name) => String(fields[name] ?? match));
const fixture = Array.from({ length: 14 }, (_, i) => [
  "site" + (i + 1), Number(i % 2 === 0), Number(i % 3 === 0)
]);
const predictorRows = fixture.map(([id], i) => [id, ((i * 11) % 17) - 8]);
const predictorName = "Home";
const csv = (header, data) => [header, ...data].map(row => row.join(",")).join("\n") + "\n";
const y = csv(["site_id", "sp1", "sp2"], fixture);
const x = csv(["site_id", predictorName], predictorRows);
const body = (name, buffer, mimeType = "text/csv") => ({ name, mimeType, buffer: Buffer.from(buffer) });

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const report = path.join(reportDir, "benchmark-" + mode + "-01.json");
  const prior = resume && JSON.parse(fs.readFileSync(report + ".partial", "utf8"));
  const checked = prior?.checked ?? locales.map(locale => ({ locale, displayed: 0, cases: [] }));
  const errors = prior?.errors ?? [];
  const proofs = prior?.proofs ?? [];
  if (prior) {
    assert(!prior.sha256 || prior.sha256 === sha(catalog));
    assert.deepEqual(checked.map(row => row.locale), locales);
    for (const row of checked) assert.deepEqual(row.cases.map(item => item.key), proofs.map(item => item.key));
    assert.deepEqual(errors, []);
  }
  try {
    assert(rows.every(row => row.length === locales.length));
    const page = await browser.newPage({ viewport: { width: 1180, height: 820 } });
    page.on("pageerror", err => errors.push(err.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(el => el.open = true);
    });
    const change = async code => {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(code => document.documentElement.lang === code, code);
    };
    await change("en");
    const dataMode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const click = id => page.locator("#" + id).click();
    const dismiss = () => page.locator(".shiny-notification-close").evaluateAll(els => els.forEach(el => el.click()));
    const file = async (id, contents) => {
      await page.locator("#" + id).setInputFiles(contents);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const upload = (suffix, text) => file("univ_empirical_" + suffix, body(suffix + ".csv", text));
    const observe = (code, key, params) => page.waitForFunction(({ key, params, text, mode }) => {
      const notices = document.querySelectorAll(".shiny-notification-content-text [data-studio-message]");
      const notice = [...notices].find(el => el.dataset.studioMessage === key && el.textContent.trim() === text);
      if (!notice || !Object.entries(params).every(([name, value]) =>
        JSON.parse(notice.dataset.studioFields)[name] === value)) return false;
      const viewport = document.documentElement.clientWidth;
      const bounds = notice.closest(".shiny-notification").getBoundingClientRect();
      if (bounds.left < -1 || bounds.right > viewport + 1 || !bounds.height) return false;
      return mode !== "input-diagnostics" ||
        document.getElementById("univ_data_summary")?.textContent.trim() === text;
    }, { key, params, text: t(code, key, params), mode }, { timeout: 6500 }).catch(async cause => {
      const geometry = await page.locator(".shiny-notification").evaluateAll(nodes => nodes.map(el => {
        const { left, right, height } = el.getBoundingClientRect();
        return { left, right, height, width: document.documentElement.clientWidth };
      }));
      throw Error(code + ": " + key + "\nExpected " + t(code, key, params) + "\nPopup: " +
        (await page.locator(".shiny-notification-content-text").allTextContents()).join("\n") +
        "\nPopup geometry: " + JSON.stringify(geometry) + "\nSummary: " +
        await page.locator("#univ_data_summary").textContent(), { cause });
    });
    const check = async (key, action, params = {}) => {
      if (proofs.some(proof => proof.key === key && JSON.stringify(proof.params) === JSON.stringify(params))) return;
      await dismiss();
      await change("en");
      await action();
      await observe("en", key, params);
      for (const code of ["zh-CN", "ar"]) {
        await change(code);
        await observe(code, key, params);
      }
      for (const [i, code] of locales.entries()) {
        await change(code);
        await dismiss();
        const width = i % 2 ? 390 : 1180;
        await page.setViewportSize({ width, height: 820 });
        await action();
        await observe(code, key, params);
        if (keys.includes(key)) checked[i].displayed++;
        checked[i].cases.push({ key, width });
      }
      await dismiss();
      await page.setViewportSize({ width: 1180, height: 820 });
      await change("en");
      proofs.push({ key, params, liveSwitch: ["en", "zh-CN", "ar"] });
      fs.writeFileSync(report + ".partial", JSON.stringify({ sha256: sha(catalog), proofs, checked, errors }, null, 2) + "\n");
      console.log("Verified: " + key);
    };
    const withMissing = async (folder, filename, run) => {
      const base = fs.realpathSync(stage);
      const dir = fs.realpathSync(folder);
      const location = path.relative(base, dir);
      assert(location === path.join("examples", "universal_benchmark") || location.startsWith("qa-temp" + path.sep));
      assert.equal(filename, path.basename(filename));
      const original = path.join(dir, filename);
      const staged = original + ".qa-absent";
      assert(!fs.existsSync(staged) && fs.statSync(original).isFile());
      fs.renameSync(original, staged);
      try { await run(); }
      finally { fs.renameSync(staged, original); }
    };
    const checkObserved = () => click("univ_empirical_check");
    if (mode === "notifications") {
      await dataMode("upload");
      await check("Please upload a benchmark ZIP first.", () => click("univ_import_zip"));
      const uploadZip = contents => file("univ_data_zip", contents);
      await uploadZip(body("bad.zip", "This is not a ZIP archive.", "application/zip"));
      await check("Benchmark ZIP import failed. See raw diagnostic output.", () => click("univ_import_zip"));
      assert.match(await page.locator("#univ_raw_log").textContent(), /Cannot open zip file .*\(R_zip_list\)/u);
      await uploadZip(body("empty.zip", Buffer.from("504b0506" + "00".repeat(18), "hex"), "application/zip"));
      await check(keys[1], () => click("univ_import_zip"));
      const fixtures = path.join(reportDir, "benchmark-summary-zip-fixtures");
      await uploadZip(path.join(fixtures, "benchmark-summary-missing-reference.zip"));
      await check("The benchmark ZIP is incomplete. Examples of missing files: {files}", () => click("univ_import_zip"),
        { files: "truth/derived_phylogeny_correlation_reference.csv" });
      await check("Load a demonstration case or import a valid ZIP first.", () => click("univ_run_all"));
      await uploadZip(path.join(fixtures, "benchmark-summary-complete.zip"));
      await click("univ_import_zip");
      const folder = await page.waitForFunction(() => {
        const prefix = "Data folder: ";
        const text = document.getElementById("univ_data_summary")?.textContent;
        const line = text?.split(/\r?\n/u).find(line => line.startsWith(prefix) && line.includes("studio_benchmark_zip_"));
        return line?.slice(prefix.length);
      }).then(handle => handle.jsonValue());
      await withMissing(folder, "XData.csv", () =>
        check(keys[2], () => click("univ_run_all"), { files: "XData.csv" }));
      await dataMode("builtin");
      const demo = await page.waitForFunction(() => document.getElementById("univ_builtin_case")?.value)
        .then(handle => handle.jsonValue());
      await withMissing(demo, "XData.csv", () =>
        check(keys[0], () => click("univ_use_builtin"), { files: "XData.csv" }));
      await click("univ_use_builtin");
      await check(keys[3], () => page.evaluate(() => {
        const current = Shiny.shinyapp.$inputValues["univ_run_matrix"] ?? 0;
        Shiny.setInputValue("univ_run_matrix", current + 1, { priority: "event" });
      }));
      await dataMode("empirical");
      await upload("y", y);
      await upload("x", x);
      await page.locator("#univ_empirical_profile").evaluate(el => el.selectize.setValue("quick"));
      await click("univ_run_all");
      await page.waitForFunction(() => document.getElementById("univ_run_summary")?.textContent.includes("empirical_benchmark_"),
        null, { timeout: 360000 });
      await dataMode("synthetic");
      await check(keys[4], () => click("univ_compare"));
    } else {
      await dataMode("empirical");
      const yPath = { file: "Y.csv" }, xPath = { file: "XData.csv" };
      const siteColumn = { column: "site_id" }, predictor = { column: predictorName };
      await check(keys[0], checkObserved, yPath);
      await upload("y", "\n\n");
      await check(keys[1], checkObserved, yPath);
      await upload("y", y.replace("site_id", "sample"));
      await check(keys[2], checkObserved, { ...yPath, ...siteColumn });
      await upload("y", y.replace("site2,", "site1,"));
      await check(keys[3], checkObserved, { ...yPath, ...siteColumn });
      await upload("y", y.replace("site1,1,1", "site1,2,1"));
      await upload("x", x);
      await check(keys[6], checkObserved, yPath);
      await upload("y", y);
      await upload("x", x.replace("site1,", "absent,"));
      await check(keys[5], checkObserved, xPath);
      const input = data => upload("x", csv(["site_id", predictorName], data));
      await input(predictorRows.map(([id, value], i) => [id, i ? value : "NA"]));
      await check(keys[7], checkObserved, predictor);
      await input(predictorRows.map(([id]) => [id, 1]));
      await check(keys[8], checkObserved, predictor);
      await input(predictorRows.map(([id]) => [id, "forest"]));
      await check(keys[9], checkObserved, predictor);
      await upload("x", csv(["site_id", predictorName, "same"], predictorRows.map(([id, value]) => [id, value, value])));
      await check(keys[10], checkObserved);
      await upload("x", x);
      await upload("visits", "site_id,visit_id,sp1,sp2\n\" site1 \",v1,1,1\n");
      await check(keys[4], checkObserved, { file: "visits.csv", ...siteColumn });
      const visits = csv(["site_id", "visit_id", "sp1", "sp2"],
        fixture.flatMap(([id, a, b]) => [[id, "v1", a, b], [id, "v2", 0, 0]]));
      await upload("visits", visits);
      await upload("new_x", "site_id,Home\nsite1,0.5\n");
      await check(keys[11], checkObserved);
      await page.evaluate(datapath => Shiny.setInputValue("univ_empirical_new_x", { datapath }, { priority: "event" }),
        path.join(stage, "qa-nonexistent-upload"));
      await check(keys[12], checkObserved, { file: "newdata.csv" });
      await page.evaluate(() => Shiny.setInputValue("univ_empirical_new_x", { name: "newdata.csv" }, { priority: "event" }));
      await check(keys[13], checkObserved);
      await upload("new_x", "site_id,Home\nnew_qa,0.5\n");
      await checkObserved();
      await page.waitForFunction(() => document.getElementById("univ_data_summary")?.textContent.includes("Observed visits per site: 2"));
    }
    assert.deepEqual(errors, []);
    assert(checked.every(row => row.displayed === keys.length));
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(catalog), sourceMessages: keys, checked, errors, proofs }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
