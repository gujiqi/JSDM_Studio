// Verify the scientific display terms, not just the locale attribute.
const assert=require("node:assert/strict");
const {chromium}=require("playwright");
const url=process.argv[2];
const contract=require("../www/studio-statistical-choices.json");
const protectedChoices=require("../www/studio-identifiers.json").choiceCodes;
const project=["question_template","project_response_structure","project_response_family"];
const codeSelections={
  question_template:"Zero-heavy abundance or median-zero response matrix",
  project_response_family:"proportion", hmsc_distr:"normal", hmschpc_distribution:"gaussian",
  jsdm_cor_type:"median", gjam_type_single:"CA", spocc_cov_model:"gaussian",
  spocc_model_type:"svcPGOcc", hmsc_omega_order:"FPC",
  hmschpc_random_mode:"spatial_full", hmschpc_phylogeny_mode:"taxonomy",
  sjsdm_family:"gaussian_identity", boral_family:"ztpoisson",
  boral_model_mode:"correlated response GLMs"
};
const observe = (page, ids) => page.evaluate(ids=>Object.fromEntries(ids.map(id=>{
  const select=document.getElementById(id).selectize;
  return [id,{value:select.getValue(),choices:Object.fromEntries(Object.entries(select.options).map(([k,v])=>[k,v.label]))}];
})),ids);

(async()=>{
 const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
 try{
  const page=await browser.newPage({viewport:{width:1280,height:900}});
  const errors=[];
  page.on("pageerror",e=>errors.push(e.message));
  await page.goto(url,{waitUntil:"networkidle"});
  await page.waitForFunction(()=>Shiny.shinyapp.isConnected());
  const ids=[...project,...Object.keys(contract),...Object.keys(protectedChoices)];
  await page.waitForFunction(ids=>ids.every(id=>document.getElementById(id)?.selectize),ids);
  const set=async l=>{
    await page.selectOption("#studio-language",l);
    await page.waitForFunction(l=>document.documentElement.lang===l,l);
  };
  await set("en");
  await page.evaluate(values=>{
    studioNavigate("Project");
    for(const [id,v] of Object.entries(values)) document.getElementById(id).selectize.setValue(v);
  },codeSelections);
  const source=await observe(page,ids);
  assert.deepEqual(project.map(id=>Object.keys(source[id].choices).length),[30,5,6]);
  for(const [id,choice] of Object.entries(contract))
    for(const code of Object.keys(choice)) assert(Object.hasOwn(source[id].choices,code),id+" "+code);
  const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
  assert.equal(locales.length,15);
  let checks=0;
  for(const locale of locales){
    await set(locale);
    const pack=locale==="en"?{}:await(await page.request.get(url+"/studio-locale-"+locale+".json")).json();
    const now=await observe(page,ids);
    for(const id of ids){
      assert.deepEqual(Object.keys(now[id].choices),Object.keys(source[id].choices),locale+" changed code");
      assert.equal(now[id].value,source[id].value,locale+" changed selection");
      for(const [code,sourceLabel] of Object.entries(source[id].choices)){
        if(protectedChoices[id]?.includes(code)){
          assert.equal(now[id].choices[code],sourceLabel,locale+" changed identifier "+id+" "+code);
          checks++;
          continue;
        }
        const term=contract[id]?.[code]??(project.includes(id)?sourceLabel:null);
        if(!term) continue;
        const expected=locale==="en"?term:pack[term];
        assert(expected && (locale==="en"||expected!==term),locale+" missing: "+term);
        const expectedDisplay=contract[id]?.[code]&&!/\s/u.test(code)?expected+" ("+code+")":expected;
        assert.equal(now[id].choices[code],expectedDisplay,locale+" "+id+" "+code);
        checks++;
      }
    }
  }
  await set("zh-CN");
  const zh=await observe(page,ids);
  assert.equal(zh.hmsc_distr.choices.normal,"正态分布 (normal)");
  assert.equal(zh.spocc_cov_model.choices.gaussian,"高斯协方差函数 (gaussian)");
  assert.equal(zh.jsdm_cor_type.choices.median,"后验中位数 (median)");
  assert.equal(zh.project_response_family.choices.proportion,"比例响应（0 < y < 1）");
  assert.equal(zh.spocc_model_type.choices.svcPGOcc,"含空间变系数的单物种占域 (svcPGOcc)");
  assert.equal(zh.hmsc_omega_order.choices.FPC,"第一主成分排序 (FPC)");
  assert.equal(zh.boral_model_mode.choices["correlated response GLMs"],"允许响应间相关的广义线性模型");
  assert.deepEqual(errors,[]);
  if(process.argv[3]){
    await page.waitForFunction(()=>document.querySelector("#project_metadata_table")?.textContent.includes("比例响应"));
    await page.locator("#question_template").evaluate(el=>el.selectize.open());
    await page.locator(".studio-project-profile").scrollIntoViewIfNeeded();
    await page.screenshot({path:process.argv[3]});
  }
  console.log("TERMINOLOGY_OK "+checks+" labels/options in 15 languages; original codes unchanged");
 }finally{await browser.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
