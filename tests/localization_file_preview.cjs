const assert=require("node:assert/strict");
const fs=require("node:fs");
const path=require("node:path");
const crypto=require("node:crypto");
const {chromium}=require("playwright");

const [url,report,stage]=process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_file_preview.cjs QA_LOOPBACK_URL REPORT QA_STAGE_ROOT");
const fixtureRoot=fs.realpathSync(path.join(stage,"qa-temp"));
const catalog=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-file-preview-runtime-01.psv"));
const keys=catalog.toString().split(/\r?\n/u).filter(line=>line && !line.startsWith("#")).map(line=>line.split("|")[0]);
const missingTemporary="The uploaded temporary file is no longer available.";
const workflows=[
  ["Hmsc Workflow","Hmsc","hmsc","hmsc_Y_file","hmsc_X_file"],
  ["Hmsc-HPC Workflow","Hmsc-HPC","hmschpc","hmschpc_Y_file","hmschpc_X_file"],
  ["jSDM Workflow","jSDM","jsdm","jsdm_Y_file","jsdm_X_file"],
  ["GJAM Workflow","GJAM","gjam","gjam_Y_file","gjam_X_file"],
  ["spOccupancy Workflow","spOccupancy","spocc","spocc_y_file","spocc_occ_file"],
  ["s-jSDM Workflow","sjSDM","sjsdm","sjsdm_Y_file","sjsdm_env_file"],
  ["boral Workflow","boral","boral","boral_Y_file","boral_X_file"]
];
const rawContent=["Message","Yes","No","Home"];
const files=[
  ["raw-csv","Home.csv","Message,Yes\nNo,Home\n",["Message","Yes"],["No","Home"]],
  ["raw-tsv","Yes.tsv","Message\tYes\nNo\tHome\n",["Message","Yes"],["No","Home"]],
  ["text","Yes.txt",rawContent.join("\n")+"\n",["table:Line","table:Text"],["1","Message"]],
  ["header-only","No.csv","Message,Yes\n",["Message"],["The file was readable but has no rows to preview."]],
  ["unparsed","Yes.rds","fixture",["Message"],["This file format has no preview. The file remains uploaded."]],
  ["read-error","Home.csv","",["Message"],["The preview could not read this file."]],
  ["missing-temp","Gone.csv","Marker\n"+crypto.randomUUID()+"\n",["Message"],[missingTemporary]]
];

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:1100,height:780}});
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(nodes=>nodes.map(n=>n.value));
    const packs=Object.fromEntries(locales.map(code=>[code,code==="en"?{}:JSON.parse(
      fs.readFileSync(path.join(__dirname,"../www/studio-locale-"+code+".json"),"utf8"))]));
    const checked=locales.map(locale=>({locale,displayed:keys.length,cases:[]}));
    const label=(l,k)=>packs[l][k]??k.replace(/^table:/,"");
    const change=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const open=async locator=>{
      await locator.evaluate(node=>{
        node.closest(".accordion-item")?.querySelector(".accordion-button.collapsed")?.click();
        for (let parent=node.closest("details");parent;parent=parent.parentElement.closest("details")) parent.open=true;
      });
    };
    const upload=async(id,name,body)=>{
      await page.locator("#"+id).setInputFiles({name,mimeType:"application/octet-stream",buffer:Buffer.from(body)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    for (const [tab,engine,prefix,primary,secondary] of workflows) {
      const table="#"+prefix+"_file_preview_table", meta="#"+prefix+"_file_preview_meta";
      const diagnostic="#"+prefix+"_file_preview_diagnostic", choice="#"+prefix+"_file_preview_choice";
      await change("en");
      await page.evaluate(tab=>studioNavigate(tab),tab);
      await open(page.locator(table));
      const expectedTable=async(locale,headers,cells)=>{
        await page.waitForFunction(({table,locale,headers,cells})=>{
          const el=document.querySelector(table+" table.studio-table-lang-"+locale+":has(tbody)");
          const titles=[...el?.querySelectorAll("thead th")??[]].map(n=>n.textContent.trim());
          const values=[...el?.querySelectorAll("tbody tr:first-child td")??[]].map(n=>n.textContent);
          return JSON.stringify(titles)===JSON.stringify(headers) && JSON.stringify(values)===JSON.stringify(cells);
        },{table,locale,headers,cells},{timeout:9000}).catch(async err=>{
          throw Error(prefix+" @ "+locale+" expected "+JSON.stringify({headers,cells})+"; got "+await page.locator(table).innerText(),{cause:err});
        });
      };
      for (const [i,locale] of locales.entries()) {
        await change(locale);
        const local=k=>label(locale,k);
        await expectedTable(locale,[local("Message")],[local("No uploaded file available for preview.")]);
        await page.waitForFunction(({meta,expected})=>document.querySelector(meta)?.textContent===expected,
          {meta,expected:local("No {engine} uploaded file selected.").replace("{engine}",engine)});
        const empty=page.locator("#"+prefix+"_file_preview_selector");
        await empty.getByText(local("No uploaded files yet."),{exact:true}).waitFor();
        await empty.getByText(local("Upload {engine} files in step 1, then preview them here before checking or fitting.").replace("{engine}",engine),{exact:true}).waitFor();
        checked[i].cases.push(prefix+":empty");
      }
      await change("en");
      await upload(primary,"No.csv","Field\nHome\n");
      for (const [mode,name,body,headers,cells] of files) {
        await change("en");
        await upload(secondary,name,body);
        await page.waitForFunction(choice=>document.querySelector(choice)?.selectize?.options["2"],choice);
        await page.locator(choice).evaluate(node=>node.selectize.setValue("2"));
        if (mode==="missing-temp") {
          await expectedTable("en",["Marker"],[body.split("\n")[1]]);
          await page.waitForFunction(meta=>document.querySelector(meta)?.textContent.includes("File: Gone.csv"),meta);
          const candidate=(await page.locator(meta).textContent()).split("\n").find(l=>l.startsWith("Temporary path: "));
          const file=fs.realpathSync(candidate.slice("Temporary path: ".length));
          const relative=path.relative(fixtureRoot,file);
          assert(relative && !path.isAbsolute(relative) && relative!==".." && !relative.startsWith(".."+path.sep));
          assert.equal(fs.readFileSync(file,"utf8"),body);
          await page.locator(choice).evaluate(node=>node.selectize.setValue("1"));
          await expectedTable("en",["Field"],["Home"]);
          fs.unlinkSync(file);
          await page.locator(choice).evaluate(node=>node.selectize.setValue("2"));
        }
        let rawDiagnostic;
        for (const [i,locale] of locales.entries()) {
          await change(locale);
          const local=k=>label(locale,k);
          const isRaw=mode.startsWith("raw-");
          await expectedTable(locale,
            isRaw?headers:headers.map(local),isRaw || mode==="text"?cells:cells.map(local));
          await page.waitForFunction(({choice,label})=>document.querySelector(choice)?.closest(".shiny-input-container")?.querySelector("label")?.textContent.trim()===label,
            {choice,label:local("Uploaded file")},{timeout:9000});
          assert.equal(await page.locator(choice).inputValue(),"2");
          assert((await page.locator(choice+" + .selectize-control .item").textContent()).endsWith(" - "+name));
          const lines=[["Engine",engine],["File",name],["Size",local("{bytes} bytes").replace("{bytes}",Buffer.byteLength(body))]]
            .map(([field,value])=>local(field)+": "+value);
          await page.waitForFunction(({meta,lines})=>lines.every(l=>document.querySelector(meta)?.textContent.split("\n").includes(l)),
            {meta,lines},{timeout:9000});
          if (mode==="read-error") {
            const detail=page.locator(diagnostic+" details");
            await detail.getByText(local("Original diagnostic"),{exact:true}).waitFor({state:"visible"});
            const text=await detail.locator("pre").textContent();
            rawDiagnostic??=text;
            assert(text.length>0 && text===rawDiagnostic);
          }
          checked[i].cases.push(prefix+":"+mode);
        }
      }
      console.log("Checked "+engine+" file previews in "+locales.length+" locales.");
    }
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({sha256:crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages:keys,checked,errors},null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
