const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report,stagePath]=process.argv.slice(2);
assert(url && report && stagePath && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_benchmark_matrix_states.cjs QA_URL REPORT STAGE_ROOT");
const bytes=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-benchmark-matrix-states-01.psv"));
const rows=bytes.toString("utf8").split(/\r?\n/u).filter(l=>l&&!l.startsWith("#")).map(l=>l.split("|"));
const stage=fs.realpathSync(stagePath);
const sourceMessages=rows.map(row=>row[0]);
const matrixId="univ_matrix_summary";

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:1180,height:800}});
    const errors=[];
    page.on("pageerror",e=>errors.push(e.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    assert(rows.every(row=>row.length===locales.length));
    const packs=Object.fromEntries(locales.slice(1).map(code=>[code,JSON.parse(fs.readFileSync(path.join(__dirname,"../www/studio-locale-"+code+".json"),"utf8"))]));
    const checked=locales.map(locale=>({locale,displayed:0,cases:[],keys:new Set()}));
    let i=0;
    const language=async locale=>{
      i=locales.indexOf(locale);
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const t=key=>{
      const row=rows.find(row=>row[0]===key);
      const actual=packs[locales[i]]?.[key]??key;
      if(row) {
        assert.equal(actual,row[i],key);
        checked[i].keys.add(key);
      }
      return actual;
    };
    const line=(key,value)=>t(key)+": "+value;
    const expect=async(id,lines)=>page.waitForFunction(({id,lines})=>{
      const body=document.getElementById(id)?.textContent?.trim().split(/\r?\n/u)??[];
      return lines.every(s=>body.includes(s));
    },{id,lines},{timeout:20000}).catch(async cause=>{
      throw Error(locales[i]+" / "+id+" expected "+JSON.stringify(lines)+"; got "+await page.locator("#"+id).textContent(),{cause});
    });
    const every=async(name,check)=>{
      for(const locale of locales) {
        await language(locale);
        await check();
        checked[i].cases.push(name);
      }
      await language("en");
      console.log("Verified matrix state:",name);
    };
    const reveal=()=>page.evaluate(()=>{
      studioNavigate("Universal Benchmark");
      const pane=document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
      pane.querySelectorAll("details").forEach(d=>d.open=true);
    });
    const mode=value=>page.locator('input[name="univ_data_source"][value="'+value+'"]');
    await language("en");
    await reveal();
    await mode("synthetic").check();
    // Cache the translations before the R process handles a blocking fit.
    for(const locale of locales) await language(locale);
    await language("en");
    await expect(matrixId,[t("No two-structure matrix has been run in this session.")]);
    await page.locator("#univ_engines input").evaluateAll(inputs=>inputs.forEach(input=>{
      if(input.checked!==(input.value==="Hmsc"||input.value==="jSDM")) input.click();
    }));
    const setting=async(id,value)=>{
      await page.locator("#"+id).fill(String(value));
      await page.locator("#"+id).press("Tab");
    };
    await setting("univ_n_sites",30);
    await setting("univ_n_species",5);
    await setting("univ_hmsc_samples",12);
    await setting("univ_hmsc_transient",20);
    await setting("univ_jsdm_mcmc",100);
    await setting("univ_jsdm_burnin",40);
    await page.locator("#univ_run_matrix").click();
    await every("comparison running",async()=>{
      const progress=page.locator(".shiny-progress-notification, .shiny-progress");
      await progress.getByText(t("Running both generating structures"),{exact:true}).waitFor();
      await progress.getByText(t("Sequential structure-by-engine fits started"),{exact:true}).waitFor();
    });
    await page.waitForFunction(()=>document.getElementById("univ_run_summary")?.textContent.includes("Status: Simulation comparison finished"),
      null,{timeout:240000}).catch(async cause=>{
      throw Error("Matrix process did not finish: "+await page.locator("#univ_run_summary").textContent()+
        "\n"+await page.locator("#univ_log").textContent(),{cause});
    });
    const completed=(await page.locator("#"+matrixId).textContent()).trim().split(/\r?\n/u);
    const take=(lines,key)=>{
      const match=lines.find(x=>x.startsWith(key+": "));
      assert(match,key);
      return match.slice(key.length+2);
    };
    const folder=take(completed,"Simulation comparison folder");
    const totals=Object.fromEntries(["Engine and structure combinations","Fitted combinations","Other outcomes"].map(k=>[k,take(completed,k)]));
    assert.equal(totals["Engine and structure combinations"],"4");
    assert.equal(totals["Fitted combinations"],"4");
    assert.equal(totals["Other outcomes"],"0");
    await every("comparison finished",async()=>{
      await expect("univ_run_summary",[line("Status",t("Simulation comparison finished"))]);
      await expect(matrixId,[line("Simulation comparison folder",folder),...Object.entries(totals).map(([k,v])=>line(k,v))]);
    });

    const result=fs.realpathSync(folder);
    const relative=path.relative(stage,result);
    assert(!path.isAbsolute(relative) && relative.startsWith("output"+path.sep+"universal_design_matrix_"),relative);
    const statusFile=path.join(result,"design_matrix_status.csv");
    const backup=statusFile+".qa-copy";
    assert(!fs.existsSync(backup));
    fs.renameSync(statusFile,backup);
    try {
      await language("zh-CN");
      await every("comparison table missing",async()=>{
        await expect(matrixId,[line("Simulation comparison folder",folder),t("The simulation status table is missing.")]);
      });
      fs.writeFileSync(statusFile,"unrelated_header\nnot a status table\n",{flag:"wx"});
      await language("zh-CN");
      try {
        await every("comparison table unreadable",async()=>{
          await expect(matrixId,[line("Simulation comparison folder",folder),t("The simulation status table could not be read.")]);
        });
      } finally {
        fs.unlinkSync(statusFile);
      }
    } finally {
      fs.renameSync(backup,statusFile);
    }

    // Exercise the unavailable-case branch in this isolated stage only.
    const taxonomy=path.join(stage,"examples","universal_benchmark","taxonomy.csv");
    const saved=taxonomy+".qa-copy";
    assert(!fs.existsSync(saved));
    fs.renameSync(taxonomy,saved);
    try {
      await page.reload({waitUntil:"networkidle"});
      await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
      await reveal();
      await mode("builtin").check();
      await every("no compatible built-in case",async()=>{
        await page.locator("#univ_builtin_case_ui").getByText(t("No compatible demonstration case is available."),{exact:true}).waitFor();
        assert.equal(await page.locator("#univ_builtin_case").count(),0);
      });
    } finally {
      fs.renameSync(saved,taxonomy);
    }
    assert.deepEqual(errors,[]);
    for(const row of checked) {
      assert.deepEqual([...row.keys].sort(),sourceMessages.slice().sort(),row.locale);
      row.displayed=row.keys.size;
      delete row.keys;
    }
    fs.writeFileSync(report,JSON.stringify({sha256:crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages,checked,errors,matrixDirectory:result,counts:totals},null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
