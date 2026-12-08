const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report,baselinePath,...helpReports]=process.argv.slice(2);
assert(url && report && baselinePath && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_upload_labels.cjs QA_LOOPBACK_URL REPORT BASELINE_INVENTORY [ENGINE=HELP_REPORT...]");
const read=file=>fs.readFileSync(path.join(__dirname,"..",file));
const catalog=read("i18n/reviewed-workflow-upload-labels-01.psv");
const rows=new Map(catalog.toString("utf8").split(/\r?\n/u).filter(line=>line && !line.startsWith("#"))
  .map(line=>[line.split("|")[0],line.split("|")]));
const baseline=JSON.parse(fs.readFileSync(baselinePath,"utf8"));
const ids=baseline.observed.en.map(item=>item.id);
const codes={jsdm_X_file:"site_data",gjam_Y_file:"ydata",gjam_X_file:"xdata",boral_X_file:"X"};
const groups=Map.groupBy(baseline.observed.en,item=>item.page+"|"+item.source);
const packs=Object.fromEntries(baseline.locales.slice(1).map(code=>[code,
  JSON.parse(read("www/studio-locale-"+code+".json"))]));
const sha256=bytes=>crypto.createHash("sha256").update(bytes).digest("hex");
const helpIds={
  hmsc:["Y","X","Tr","study","coord","phylo","newdata","newcoords","newstudy"],
  hmschpc:["Y","X","traits","newdata","study","coord","taxonomy","phylo_tree"],
  spocc:["y","occ","det","coords","species","integrated","newdata","newcoords"],
  sjsdm:["Y","env","spatial","traits","newdata","group","spatial_new","weights","cv"],
  boral:["Y","X","traits","rowids","ranefids","distmat","offset","newdata","trials"],
  benchmark:["univ_empirical_y","univ_empirical_x","univ_empirical_visits",
    "univ_empirical_new_x","univ_empirical_test_y","univ_data_zip"]
};
const helpById=new Map();
const helpSuites=helpReports.map(argument=>{
  const [,engine,report]=/^(\w+)=(.+)$/u.exec(argument)??["","hmschpc",argument];
  assert(Object.hasOwn(helpIds,engine),engine);
  const catalog=read("i18n/reviewed-"+engine+"-upload-01.psv");
  const rows=catalog.toString("utf8").split(/\r?\n/u).filter(l=>l && !l.startsWith("#")).map(l=>l.split("|"));
  const ids=engine==="benchmark"?helpIds[engine]:helpIds[engine].map(short=>engine+"_"+short+"_file");
  assert.equal(rows.length,ids.length);
  for(const [i,id] of ids.entries()) {
    assert(!helpById.has(id),id);
    helpById.set(id,rows[i]);
  }
  return {report,catalog,ids,rows,checked:[]};
});
const revisedRequirements={
  spocc_y_file:"Required",spocc_occ_file:"Conditional",spocc_det_file:"Conditional",
  sjsdm_env_file:"Conditional",sjsdm_spatial_file:"Conditional",sjsdm_spatial_new_file:"Conditional",
  boral_traits_file:"Conditional",boral_distmat_file:"Conditional"
};

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:1180,height:800}});
    const errors=[],checked=[];
    let englishExport;
    page.on("pageerror",err=>errors.push(err.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(el=>el.value));
    assert.deepEqual(locales,baseline.locales);
    const reveal=async tab=>{
      await page.evaluate(name=>studioNavigate(name),tab);
      const pane=page.locator('.tab-pane.active[data-value="'+tab+'"]');
      await pane.waitFor();
      await pane.evaluate(node=>{
        node.querySelectorAll("details").forEach(d=>d.open=true);
        node.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
      });
      return pane;
    };
    for (const [i,locale] of locales.entries()) {
      const seen=new Set(), labels={}, help={};
      const label=key=>{
        if (!key) return key;
        if (rows.has(key)) {
          assert.equal(packs[locale]?.[key]??key,rows.get(key)[i],key+" / "+locale);
          seen.add(key);
        }
        const text=packs[locale]?.[key]??key;
        if (locale!=="en") {
          assert(Object.hasOwn(packs[locale],key),key+" absent in "+locale);
          const sharedWord=locale==="de" && key==="Optional";
          assert(text!==key || sharedWord,key+" still untranslated in "+locale);
        }
        return text;
      };
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
      for (const group of groups.values()) {
        const {page:tab,source}=group[0];
        const pane=await reveal(tab);
        if (source!=="workflow")
          await pane.locator('input[name="univ_data_source"][value="'+source+'"]').check();
        for (const original of group) {
          const id=original.id;
          const title=pane.locator('[data-studio-control="'+id+'"] > .studio-setting-body label .studio-upload-caption');
          await title.waitFor();
          const {role,files,code,qualifier}=await title.evaluate(el=>({...el.dataset}));
          assert(role,id);
          assert.equal(code,codes[id]??"",id);
          const protectedNames=original.label.match(/[\w.]+\.(?:csv|nwk|rds)\b/gu)??[];
          assert.deepEqual(files?files.split(" / "):[],protectedNames,id);
          if (/\boptional\b/u.test(original.label))
            assert.equal(qualifier,revisedRequirements[id]??(id==="jsdm_long_file"?"Conditional":"Optional"));
          if (/^Required\./u.test(original.help)) assert.equal(qualifier,"Required",id);
          if (helpById.has(id) && revisedRequirements[id])
            assert.equal(qualifier,revisedRequirements[id],id);
          const expected=(files?files+" / ":"")+label(role)+(code?" · "+code:"")+
            (qualifier?" · "+label(qualifier):"");
          await page.waitForFunction(({id,expected})=>
            document.querySelector('[data-studio-control="'+id+'"] .studio-upload-caption')?.textContent
              .replace(/\s+/gu," ").trim()===expected,
          {id,expected},{timeout:10000}).catch(async cause=>{
            throw Error(id+" / "+locale+" wanted "+expected+" got "+await title.textContent(),{cause});
          });
          assert.equal(await pane.locator("#"+id).getAttribute("accept"),original.accept,id);
          labels[id]=expected;
          if (helpById.has(id)) {
            const row=helpById.get(id);
            assert.equal(label(row[0]),row[i],id);
            await pane.locator("#"+id+"-meaning").getByText(row[i],{exact:true}).waitFor();
            help[id]=row[i];
          }
        }
      }
      await reveal("Guides");
      await page.waitForFunction(locale=>document.querySelector(
        '#parameter_dictionary_table table.studio-table-lang-'+locale+':has(tbody)'),locale,{timeout:15000});
      const table=page.locator('#parameter_dictionary_table table.studio-table-lang-'+locale+':has(tbody)');
      await table.evaluate((el,ids)=>{
        const api=window.jQuery(el).DataTable();
        api.search("").columns().search("");
        api.column(1).search("^("+ids.join("|")+")$",true,false);
        api.page.len(100).draw();
      },ids);
      await page.waitForFunction(({locale,labels,help})=>{
        const rows=document.querySelectorAll('#parameter_dictionary_table table.studio-table-lang-'+locale+' tbody tr');
        if (rows.length!==Object.keys(labels).length) return false;
        return [...rows].every(r=>{
          const id=r.cells[1]?.textContent;
          return labels[id]===r.cells[2]?.textContent && (!help[id] || help[id]===r.cells[3]?.textContent);
        });
      },{locale,labels,help},{timeout:12000}).catch(async cause=>{
        const diff=(await table.locator("tbody tr").evaluateAll(es=>es.map(e=>[e.cells[1]?.textContent,e.cells[2]?.textContent])))
          .filter(([id,text])=>labels[id]!==text);
        throw Error(locale+" mismatch in parameter guide: "+JSON.stringify(diff),{cause});
      });
      if (["en","zh-CN","ar"].includes(locale)) {
        const download=page.waitForEvent("download");
        await page.locator("#parameter_dictionary_download").click();
        const file=await download;
        assert.match(file.suggestedFilename(),/^JSDMStudio_parameter_dictionary_\d+_\d+\.csv$/u);
        const contents=fs.readFileSync(await file.path());
        assert.match(contents.toString("utf8"),/^"workflow","input_id","label","explanation"/u);
        if (englishExport) assert(contents.equals(englishExport),"CSV changed with language");
        englishExport??=contents;
      }
      assert.equal(seen.size,rows.size);
      checked.push({locale,displayed:seen.size,formLabels:Object.keys(labels).length,guideRows:ids.length});
      for (const suite of helpSuites) {
        assert(suite.ids.every(id=>Object.hasOwn(help,id)));
        suite.checked.push({locale,displayed:suite.ids.length,cases:suite.ids});
      }
      console.log(locale+": "+ids.length+" form labels match the parameter guide.");
    }
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({sha256:sha256(catalog),
      sourceMessages:[...rows.keys()],checked,errors},null,2)+"\n");
    for (const suite of helpSuites)
      fs.writeFileSync(suite.report,JSON.stringify({sha256:sha256(suite.catalog),
        sourceMessages:suite.rows.map(row=>row[0]),checked:suite.checked,errors},null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
