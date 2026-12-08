// Use a QA loopback session. Pause one real upload and control two HTTP failures.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const {chromium} = require("playwright");

const [url, report] = process.argv.slice(2);
assert(url && report && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_file_runtime.cjs QA_LOOPBACK_URL REPORT");
const catalog = fs.readFileSync(path.join(__dirname,"../i18n/reviewed-file-runtime-01.psv"));
const rows = catalog.toString("utf8").split(/\r?\n/).filter(line=>line && !line.startsWith("#")).map(line=>line.split("|"));
const workflows = [
  ["Hmsc Workflow","hmsc_Y_file","hmsc_files"],
  ["Hmsc-HPC Workflow","hmschpc_Y_file","hmschpc_files"],
  ["jSDM Workflow","jsdm_Y_file","jsdm_files"],
  ["GJAM Workflow","gjam_Y_file","gjam_files"],
  ["spOccupancy Workflow","spocc_y_file","spocc_files"],
  ["s-jSDM Workflow","sjsdm_Y_file","sjsdm_files"],
  ["boral Workflow","boral_Y_file","boral_files"]
];

(async () => {
  const browser = await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page = await browser.newPage(), errors = [];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    assert(rows.every(row=>row.length===locales.length));
    const checked = locales.map(locale=>({locale,displayed:rows.length,workflowFiles:[]}));
    const label = (source, localeIndex) => {
      const row = rows.find(row=>row[0]===source);
      assert(row,source);
      return row[localeIndex];
    };
    const language = async locale => {
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(locale=>document.documentElement.lang===locale,locale);
    };
    const reveal = async (tab,id) => {
      await page.evaluate(tab=>studioNavigate(tab),tab);
      const loc = page.locator("#"+id);
      await loc.evaluate(el => el.closest(".accordion-item")?.querySelector(".accordion-button.collapsed")?.click());
      return loc;
    };
    const upload = (id,name)=>page.locator("#"+id).setInputFiles({
      name, mimeType:"text/csv", buffer:Buffer.from("site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n")
    });
    const bar = id=>page.locator("#"+id+"_progress .progress-bar");
    const expectBar = async (id,expected) => {
      await bar(id).getByText(expected,{exact:true}).waitFor({state:"attached",timeout:10000});
      assert.equal(await bar(id).textContent(),expected);
    };
    const uploadRequest = request => request.method()==="POST" && new URL(request.url()).pathname.includes("/upload/");

    await language("zh-CN");
    await reveal(workflows[0][0],workflows[0][1]);
    // Wait to deliver the already-successful uploadEnd acknowledgement to the file widget.
    await page.evaluate(() => {
      const app = Shiny.shinyapp, makeRequest = app.makeRequest;
      app.makeRequest = function(method,args,success,...rest) {
        if (method!=="uploadEnd" || args[1]!=="hmsc_Y_file") return makeRequest.apply(this,arguments);
        app.makeRequest = makeRequest;
        return makeRequest.call(this,method,args,(...values) => {
          window.qaAcknowledgeUpload = () => success(...values);
        },...rest);
      };
    });
    let releasePost;
    const pause = new Promise(resolve=>{releasePost=resolve;});
    const pathname = requestUrl=>requestUrl.pathname.includes("/upload/");
    const hold = async route => {
      if (!uploadRequest(route.request())) return route.continue();
      await pause;
      return route.continue();
    };
    await page.route(pathname,hold);
    await upload("hmsc_Y_file","Finishing upload");
    await expectBar("hmsc_Y_file","Finishing upload");
    releasePost();
    await page.waitForFunction(()=>typeof window.qaAcknowledgeUpload==="function");
    await page.unroute(pathname,hold);
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      await expectBar("hmsc_Y_file",label("Finishing upload",i));
    }
    await page.evaluate(()=>window.qaAcknowledgeUpload());
    const fixtureNames = {hmsc_Y_file:"Finishing upload"};
    for (const [tab,id] of workflows.slice(1)) {
      await reveal(tab,id);
      fixtureNames[id] = "Home.csv";
      await upload(id,fixtureNames[id]);
      await expectBar(id,label("Upload complete",locales.length-1));
    }
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      for (const [tab,id,tableId] of workflows) {
        await reveal(tab,id);
        await expectBar(id,label("Upload complete",i));
        const shownFile = await page.locator("#"+id).evaluate(el=>el.closest(".input-group").querySelector("input[readonly]").value);
        assert.equal(shownFile,fixtureNames[id],locale+" "+id);
        await reveal(tab,tableId);
        const table = page.locator("#"+tableId+" table.studio-table-lang-"+locale);
        await table.locator("th").getByText(label("File size (KiB)",i),{exact:true}).waitFor({state:"visible"});
        checked[i].workflowFiles.push(tableId);
      }
    }

    await reveal(workflows[0][0],workflows[0][1]);
    for (const detail of ["Maximum upload size exceeded","QA transport detail: raw_sample_id"]) {
      const reject = route => uploadRequest(route.request())
        ? route.fulfill({status:413,body:detail,contentType:"text/plain"}) : route.continue();
      await page.route(pathname,reject);
      await upload("hmsc_Y_file","qa-failure.csv");
      await page.locator("#hmsc_Y_file_progress .progress-bar-danger").waitFor({state:"attached"});
      for (const [i,locale] of locales.entries()) {
        await language(locale);
        const expected = detail === "Maximum upload size exceeded" ? label(detail,i)
          : label("File upload failed: {detail}",i).replace("{detail}",detail);
        await expectBar("hmsc_Y_file",expected);
      }
      await page.unroute(pathname,reject);
    }
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages:rows.map(row=>row[0]), checked, errors
    },null,2)+"\n");
    console.log("PASS: 15 locales, seven uploads/file tables per locale, finalization and controlled upload failures");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
