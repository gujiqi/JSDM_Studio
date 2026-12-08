// Verify non-default model options survive live localization unchanged.
const assert=require("node:assert/strict");
const { chromium }=require("playwright");
const fs=require("node:fs");
const path=require("node:path");
const [url,report]=process.argv.slice(2);
assert(url && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_model_values.cjs QA_LOOPBACK_URL [REPORT]");
const indexed=require("../www/studio-statistical-choices.json");
const variants={
  hmsc_distr:"normal",
  hmschpc_random_mode:"spatial_full",
  jsdm_model_type:"binomial_probit_sp_constrained",
  gjam_type_single:"CC",
  spocc_model_type:"lfMsPGOcc",
  sjsdm_env_model:"DNN",
  boral_family:"poisson"
};
(async()=>{
 const b=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
 try{
  const p=await b.newPage();
  const pageErrors=[];
  p.on("pageerror",err=>pageErrors.push(err.message));
  await p.goto(url,{waitUntil:"networkidle"});
  await p.waitForFunction(()=>Shiny.shinyapp.isConnected());
  const setLanguage=async locale=>{
    await p.selectOption("#studio-language",locale);
    await p.waitForFunction(l=>document.documentElement.lang===l,locale);
  };
  await setLanguage("en");
  const baseline = await p.evaluate(items=>{
    for(const [id, value] of Object.entries(items)){
      const select=document.getElementById(id).selectize;
      if(!Object.hasOwn(select.options,value))throw Error(id+" option "+value+" is not available");
      select.setValue(value);
    }
    document.getElementById("jsdm_site_formula").value="~ moisture + canopy";
    document.getElementById("jsdm_site_formula").dispatchEvent(new Event("change",{bubbles:true}));
    return Object.fromEntries(Object.keys(items).map(id=>[id,Object.keys(document.getElementById(id).selectize.options).sort()]));
  },variants);
  const langs=await p.locator("#studio-language option").evaluateAll(options=>options.map(o=>o.value));
  const legacyKeys=new Set(fs.readFileSync(path.join(__dirname,"../i18n/folded-choices.psv"),"utf8")
    .trim().split(/\r?\n/).filter(row=>row && !row.startsWith("#")).map(row=>row.split("|")[0]));
  // These labels were replaced by the indexed alphabet and eigenvectors choices.
  legacyKeys.delete("alphabetical");
  legacyKeys.delete("spatial eigenvectors");
  // These are stored option codes; the visible labels now carry the scientific context.
  legacyKeys.delete("custom file");
  legacyKeys.delete("non-informative/default");
  const legacy=await p.evaluate(keys=>[...document.querySelectorAll("select.selectized")]
    .flatMap(s=>Object.entries(s.selectize.options).filter(([,option])=>keys.includes(option.label))
      .map(([value,option])=>({id:s.id,value,source:option.label}))),[...legacyKeys]);
  assert.deepEqual(new Set(legacy.map(x=>x.source)),legacyKeys);
  const mapped=Object.entries(indexed).flatMap(([id,options])=>
    Object.entries(options).map(([value,source])=>({id,value,source,indexed:true})));
  const rows=[...new Map([...legacy,...mapped].map(v=>[v.id+":"+v.value,v])).values()];
  const checked=[];
  for(const locale of langs){
    await setLanguage(locale);
    const current=await p.evaluate(ids=>Object.fromEntries(ids.map(id=>{
      const select=document.getElementById(id).selectize;
      return [id,{value:select.getValue(),choices:Object.keys(select.options).sort()}];
    })),Object.keys(variants));
    for(const [id,value] of Object.entries(variants)){
      assert.equal(current[id].value,value,locale+" "+id);
      assert.deepEqual(current[id].choices,baseline[id],locale+" "+id+" option codes");
    }
    assert.equal(await p.locator("#jsdm_site_formula").inputValue(),"~ moisture + canopy");
    const catalog=locale==="en"?{}:await(await p.request.get(new URL("studio-locale-"+locale+".json",url).href)).json();
    const labels=await p.evaluate(rows=>rows.map(({id,value})=>document.getElementById(id)?.selectize?.options[value]?.label),rows);
    rows.forEach((row,i)=>{
      const {source,id,value}=row;
      const label=locale==="en"?source:catalog[source];
      assert(label,locale+" missing "+source);
      const suffix=row.indexed && !/\s/u.test(value)?" ("+value+")":"";
      assert.equal(labels[i],label+suffix,locale+" "+id+":"+value);
    });
    checked.push({locale,modelBranches:Object.keys(variants).length,dropdownLabels:rows.length});
  }
  await setLanguage("zh-CN");
  assert.deepEqual(pageErrors,[]);
  if(report)fs.writeFileSync(report,JSON.stringify({checked,errors:pageErrors},null,2)+"\n");
  console.log("PASS "+langs.length+" locales × 7 configured model branches; formula and option codes unchanged; "+rows.length+" dropdown labels per locale");
 }finally{await b.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
