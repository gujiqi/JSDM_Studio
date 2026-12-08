const assert = require("node:assert/strict");
const path = require("node:path");
const {chromium} = require("playwright");
const url = process.argv[2] || "http://127.0.0.1:4319";
const note = "Please upload a benchmark ZIP first.";
const other = "No valid built-in benchmark case is selected.";
const detection = "Use real repeat surveys. Code a surveyed nondetection as 0 and an unobserved visit as NA.";
async function main() {
  const browser = await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page = await browser.newPage();
    const errors=[];
    page.on("pageerror", e=>errors.push(e.message));
    await page.goto(url,{waitUntil:"networkidle"});
    const langs=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    async function nav(name) {
      await page.evaluate(n=>window.studioNavigate(n),name);
      await page.locator('.tab-pane.active[data-value="'+name+'"]').waitFor();
    }
    async function change(lang) {
      await page.selectOption("#studio-language",lang);
      await page.waitForFunction(l=>document.documentElement.lang===l,lang);
    }
    await change("en");
    await nav("Engine Guide");
    const active=page.locator(".tab-pane.active[data-value='Engine Guide']");
    const english=(await active.innerText()).split(/\r?\n/).map(s=>s.trim()).filter(s=>/^(Inputs|Outputs):/.test(s));
    assert.equal(english.length,14);
    await page.evaluate(n=>{const el=document.createElement("div");el.className="shiny-notification";el.id="audit-locale-message";
      el.innerHTML='<span></span><button></button><table><tbody><tr><td>Home</td></tr></tbody></table><code>Home</code>';
      el.firstChild.textContent=n; el.querySelector("button").title=n;document.body.append(el);},note);
    for (const l of [...langs.filter(l=>l!=="en"),"en"]) {
      await change(l);
      const p=l==="en"?{}:require(path.join(__dirname,"../www/studio-locale-"+l+".json"));
      await nav("Engine Guide");
      for(const src of english) {
        const target=l==="en"?src:p[src];
        assert.ok(target && (l==="en" || target!==src),l+" "+src);
        assert.ok((await active.innerText()).includes(target),l+" guide: "+src);
      }
      await nav("spOccupancy Workflow");
      const text=l==="en"?detection:p[detection];
      assert.match(text,/0/);assert.match(text,/NA/);
      assert.ok((await page.locator('.tab-pane.active[data-value="spOccupancy Workflow"]').innerText()).includes(text),l+" detection");
      const notify=page.locator("#audit-locale-message");
      assert.equal(await notify.locator("span").textContent(),p[note]||note);
      assert.equal(await notify.locator("td").textContent(),"Home");
      assert.equal(await notify.locator("code").textContent(),"Home");
      for(const src of [other,note]){
        await notify.locator("button").evaluate((b,t)=>{b.title=t;},src);
        await page.waitForFunction(t=>document.querySelector("#audit-locale-message button").title===t,p[src]||src);
      }
    }
    assert.deepEqual(errors,[]);
    console.log("PASS 15 languages: 14 engine input/output descriptions, 0/NA detection guidance, live notifications, title mutations, untouched table data and code, English restoration.");
  } finally {await browser.close();}
}
main().catch(e=>{console.error(e);process.exitCode=1;});
