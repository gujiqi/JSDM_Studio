// Real Hmsc runs in a disposable QA installation, never in a user's session.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const {execFileSync} = require("node:child_process");
const {chromium} = require("playwright");

const [url,out] = process.argv.slice(2);
assert(url && out && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_hmsc_runtime.cjs QA_LOOPBACK_URL EVIDENCE_DIR");
const catalog = fs.readFileSync(path.join(__dirname,"../i18n/reviewed-hmsc-runtime-01.psv"));
const rows = catalog.toString("utf8").split(/\r?\n/).filter(x=>x && !x.startsWith("#")).map(x=>x.split("|"));
const fixture = path.join(__dirname,"../examples/HMSC");
const missingXrrr = "Use XRRR is enabled, but XRRRData file was not found in data/ or inputs/.";
const progressKey = "Hmsc analysis in progress", prepareKey = "Preparing Hmsc files";
const steps = rows.map(row=>row[0]).filter(key=>/^S[1-7]:/.test(key) && !key.includes("{"));

(async()=>{
  const browser = await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page = await browser.newPage(), errors = [], archives = [];
    page.on("pageerror", error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    assert(rows.every(row=>row.length===locales.length));
    const packs = await Promise.all(locales.map(async locale=>locale==="en"?{}:
      (await page.request.get(new URL("studio-locale-"+locale+".json",url).href)).json()));
    const observed = locales.map(()=>new Set());
    const language = async i=>{
      await page.selectOption("#studio-language",locales[i]);
      await page.waitForFunction(lang=>document.documentElement.lang===lang,locales[i]);
    };
    const label = (i,key,fields={})=>{
      const row = rows.find(row=>row[0]===key);
      assert(row,key);
      return row[i].replace(/\{(\w+)\}/g,(_,name)=>{
        assert(Object.hasOwn(fields,name),name);
        return fields[name];
      });
    };
    await page.evaluate(()=>studioNavigate("Hmsc Workflow"));
    const reveal = async id=>{
      const el = page.locator("#"+id);
      await el.evaluate(node=>node.closest(".accordion-item").querySelector(".accordion-button.collapsed")?.click());
      return el;
    };
    const run = await reveal("hmsc_run");
    const log = page.locator("#hmsc_log"), raw = page.locator("#hmsc_log_raw");
    const progress = page.locator(".shiny-progress-notification .progress-message, .shiny-progress .progress-message").first();
    const expectProgress = async (i,key)=>{
      await progress.getByText(label(i,key),{exact:true}).waitFor({state:"visible",timeout:12000});
      observed[i].add(key);
    };
    const state = (i,code)=>packs[i]["status:"+code] ?? code;
    const expectStatus = async (i,code)=>{
      const expected = (packs[i].Status ?? "Status") + ": " + state(i,code);
      await page.waitForFunction(expected=>document.querySelector("#hmsc_run_summary")?.textContent.split(/\r?\n/)[0]===expected,
        expected,{timeout:180000});
    };
    const expectLog = async (i,key,fields={})=>{
      const text = label(i,key,fields);
      await page.waitForFunction(text=>document.querySelector("#hmsc_log")?.textContent.includes(text),text);
      observed[i].add(key);
    };
    const getRaw = ()=>raw.textContent();
    const original = raw.locator("xpath=ancestor::details[1]");
    await original.locator("summary").click();
    await language(0);
    await run.click();
    await expectStatus(0,"check_failed");
    await page.waitForFunction(()=>document.querySelector("#hmsc_log_raw")?.textContent.includes("diagnostic ZIP created:"));
    const validation = (await getRaw()).match(/HMSC check failed; diagnostic ZIP created: ([^\r\n]+)/u);
    assert(validation);

    for (const [input,file] of [["hmsc_Y_file","Y.csv"],["hmsc_X_file","XData.csv"]]) {
      await page.locator("#"+input).setInputFiles(path.join(fixture,file));
      await page.locator("#"+input+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    }
    await (await reveal("hmsc_XFormula")).fill("~ pH + moisture");
    await (await reveal("hmsc_check")).click();
    await expectLog(0,"Hmsc data check completed.");
    await reveal("hmsc_run");
    await page.locator("#hmsc_real_fit").uncheck();
    for (const [i] of locales.entries()) {
      await language(i);
      await Promise.all([expectProgress(i,prepareKey),run.click()]);
      await progress.waitFor({state:"hidden"});
      await expectStatus(i,"model_defined");
    }

    await (await reveal("hmsc_samples")).fill("300");
    await reveal("hmsc_run");
    await page.locator("#hmsc_real_fit").check();
    await language(0);
    await Promise.all([expectProgress(0,progressKey),run.click()]);
    for (const [i] of locales.entries()) {
      await language(i);
      await expectProgress(i,progressKey);
    }
    await progress.waitFor({state:"hidden",timeout:180000});
    await expectStatus(locales.length-1,"fitted");
    const fittedLog = await getRaw();
    const foundFolders = [...fittedLog.matchAll(/ - Created output folder: ([^\r\n]+)/gu)];
    const fittedFolder = foundFolders.at(-1)?.[1];
    assert(fittedFolder);

    for (const [i] of locales.entries()) {
      await language(i);
      await expectStatus(i,"fitted");
      await expectLog(i,"Starting Hmsc analysis");
      await expectLog(i,"Hmsc data check completed.");
      await expectLog(i,"Hmsc validation failed. Preparing a diagnostic ZIP.");
      await expectLog(i,"Hmsc diagnostic ZIP created. Output folder: {path}",{path:validation[1]});
      for (const step of steps) await expectLog(i,step);
      await expectLog(i,"S2: Running sampleMcmc for model {model}",{model:"main"});
      await expectLog(i,"Created output folder: {path}",{path:fittedFolder});
      await expectLog(i,"Hmsc workflow status: {state}",{state:state(i,"fitted")});
      assert.equal(await original.locator("summary").innerText(),label(i,"Original diagnostic log"));
      observed[i].add("Original diagnostic log");
      assert.equal(await getRaw(),fittedLog,locales[i]+" changed the raw log");
    }

    async function download(runState,marker) {
      const started = page.waitForEvent("download");
      await page.locator("#hmsc_download").click();
      const file = await started;
      const zip = path.join(out,"runtime-hmsc-"+runState+".zip");
      await file.saveAs(zip);
      const read = name => execFileSync("tar.exe",["-xOf",zip,name],{encoding:"utf8",windowsHide:true});
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      const pipeline = JSON.parse(read("diagnostics/HMSC_S1S7_pipeline_status.json"));
      assert.equal(status.status,runState);
      assert.equal(pipeline.status,runState);
      assert(status.runtime_seconds > 0);
      assert.equal(status.runtime_seconds,pipeline.runtime_seconds);
      assert.doesNotMatch(JSON.stringify(status.warnings),/no fitted posterior or performance evidence/u);
      assert(read(marker).trim());
      if (runState==="fit_failed") {
        assert(JSON.stringify(status.errors).includes(missingXrrr));
        assert(read("diagnostics/HMSC_S1S7_error.txt").includes(missingXrrr));
      }
      archives.push({status:runState,runtimeSeconds:status.runtime_seconds,marker,
        sha256:crypto.createHash("sha256").update(fs.readFileSync(zip)).digest("hex")});
    }
    await download("fitted","RUN_COMPLETE.txt");

    await (await reveal("hmsc_use_XRRR")).check();
    await reveal("hmsc_run");
    await language(0);
    await run.click();
    await expectStatus(0,"fit_failed");
    await page.waitForFunction(detail=>document.querySelector("#hmsc_log_raw")?.textContent.includes(detail),missingXrrr);
    const failedLog = await getRaw();
    assert(failedLog.includes("HMSC S1-S7 failed: "+missingXrrr));
    for (const [i] of locales.entries()) {
      await language(i);
      await expectStatus(i,"fit_failed");
      await expectLog(i,"Hmsc workflow status: {state}",{state:state(i,"fit_failed")});
      await expectLog(i,"Hmsc could not finish the analysis: {detail}",{detail:label(i,missingXrrr)});
      observed[i].add(missingXrrr);
      assert.equal(await getRaw(),failedLog,locales[i]+" changed the raw error");
    }
    await download("fit_failed","RUN_FAILED.txt");
    assert.deepEqual(errors,[]);
    assert(observed.every(set=>set.size===rows.length),JSON.stringify(observed.map(set=>[...set])));
    fs.writeFileSync(path.join(out,"hmsc-runtime-01.json"),JSON.stringify({
      sha256:crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages:rows.map(row=>row[0]),checked:locales.map((locale,i)=>({locale,displayed:observed[i].size})),
      archives, errors, runningStateCovered:true, failureStage:"S1 model definition"
    },null,2)+"\n");
    console.log("PASS: 15 locales, real Hmsc progress, localized stage logs, and fitted and failed ZIP metadata");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
