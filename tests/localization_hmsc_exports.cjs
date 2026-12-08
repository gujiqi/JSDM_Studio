// Real Shiny runs and ZIP downloads in a dedicated QA staging directory.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { execFileSync } = require("node:child_process");
const { chromium } = require("playwright");

const [url, evidenceDir] = process.argv.slice(2);
assert(url && evidenceDir && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_hmsc_exports.cjs QA_LOOPBACK_URL EVIDENCE_DIR");
const fixture = path.join(__dirname,"../examples/HMSC");
const fitTimeout = Number(process.env.JSDM_QA_FIT_TIMEOUT_MS ?? 240000);

(async () => {
  const browser = await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page = await browser.newPage();
    const errors = [], stages = [], archives = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    const language = async locale => {
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(locale=>document.documentElement.lang === locale,locale);
      return locale === "en" ? {} : (await page.request.get(new URL("studio-locale-"+locale+".json",url).href)).json();
    };
    await page.evaluate(() => studioNavigate("Hmsc Workflow"));
    const run = page.locator("#hmsc_run");
    const reveal = async locator => {
      await locator.evaluate(el => el.closest(".accordion-item").querySelector(".accordion-button.collapsed")?.click());
      await locator.waitFor();
    };
    await reveal(run);
    const summary = page.locator("#hmsc_run_summary");
    const statusLine = (pack, code) => (pack.Status ?? "Status") + ": " + (pack["status:"+code] ?? pack[code] ?? code);
    const waitForStatus = async (pack, code) => {
      await page.waitForFunction(expected => document.getElementById("hmsc_run_summary")?.textContent
        .split(/\r?\n/)[0] === expected,statusLine(pack,code),{timeout:fitTimeout}).catch(async error => {
        throw Error("Expected " + statusLine(pack,code) + "; got " + await summary.textContent(),{cause:error});
      });
    };
    async function localeAudit(code) {
      for (const locale of locales) {
        const pack = await language(locale);
        await waitForStatus(pack,code);
        const text = await summary.textContent();
        assert(text.includes((pack["Output folder"] ?? "Output folder") + ": "));
        const table = page.locator("#hmsc_files table.studio-table-lang-"+locale);
        const cells = table.locator("tbody tr").first();
        await cells.waitFor();
        const headers = await table.locator("th").allTextContents();
        assert.deepEqual(headers,[pack["table:File"] ?? pack.File ?? "File",pack["table:Size_KB"] ?? "File size (KiB)"]);
        if (code === "Waiting") {
          assert.equal((await cells.textContent()).trim(),pack["No data available in table"] ?? "No data available in table");
        } else {
          const entries = await table.locator("tbody td:first-child").allTextContents();
          assert(entries.some(name=>name.startsWith("diagnostics/") || name.includes("RUN_")),
            locale + " " + code + " did not show original file names: " + JSON.stringify(entries));
        }
        stages.push({locale,code,summary:true,headers:true,empty:code === "Waiting"});
      }
    }
    async function download(stage, expectedStatus, marker) {
      const started = page.waitForEvent("download");
      await page.locator("#hmsc_download").click();
      const file = await started;
      assert.match(file.suggestedFilename(),/\.zip$/i);
      const target = path.join(evidenceDir,"hmsc-qa-"+stage+".zip");
      await file.saveAs(target);
      const tar = (...args)=>execFileSync("tar.exe",args,{encoding:"utf8",windowsHide:true});
      const items = tar("-tf",target).split(/\r?\n/).filter(Boolean);
      const member = suffix => items.find(value=>value===suffix || value.endsWith("/"+suffix));
      const status = JSON.parse(tar("-xOf",target,member("diagnostics/engine_status.json")));
      assert.equal(status.status,expectedStatus);
      assert(member(marker),"ZIP is missing "+marker);
      if (stage === "fitted") {
        for (const suffix of ["used_config.yml","inputs/Y.csv","inputs/XData.csv","standard/predictions_long.csv",
          "reproducible_script/run_this_HMSC_analysis.R","results/parameter_estimates.pdf"]) {
          assert(member(suffix),"Fitted ZIP is missing "+suffix);
        }
      } else {
        assert(!member("RUN_COMPLETE.txt"));
      }
      archives.push({stage,status:status.status,marker,files:items.length,localizedDownload:await page.locator("#hmsc_download").innerText()});
    }
    assert(await page.locator("#hmsc_real_fit").isChecked());
    await localeAudit("Waiting");
    await language("zh-CN");
    await download("waiting","check_failed","results/README_Hmsc_NOT_RUN.txt");
    await language("en");
    await run.click();
    await waitForStatus({},"check_failed");
    await localeAudit("check_failed");
    await language("fi");
    await download("validation","check_failed","results/README_HMSC_CHECK_FAILED.txt");

    await language("en");
    const upload = async (id,name) => {
      const field = "#hmsc_"+id+"_file";
      await page.locator(field).setInputFiles(path.join(fixture,name));
      await page.locator(field+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    await upload("Y","Y.csv");
    await upload("X","XData.csv");
    const formula = page.locator("#hmsc_XFormula");
    await reveal(formula);
    await formula.fill("~ pH + moisture");
    await reveal(run);
    await page.locator("#hmsc_real_fit").uncheck();
    await language("en");
    await run.click();
    await waitForStatus({},"model_defined");
    await localeAudit("model_defined");
    await language("ar");
    await download("defined","model_defined","RUN_MODEL_DEFINED.txt");

    await page.locator("#hmsc_real_fit").check();
    await language("en");
    await run.click();
    await waitForStatus({},"fitted");
    await localeAudit("fitted");
    await language("ja");
    await download("fitted","fitted","RUN_COMPLETE.txt");
    assert.deepEqual(errors,[]);
    fs.writeFileSync(path.join(evidenceDir,"hmsc-export-live-states.json"),
      JSON.stringify({stages,archives,errors,runningStateCovered:false},null,2)+"\n");
    console.log("PASS:",stages.length,"live status/table checks and",archives.length,"verified downloaded ZIPs");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
