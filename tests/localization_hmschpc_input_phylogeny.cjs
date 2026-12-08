const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-input-phylogeny-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [], runs = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#hmschpc_" + key);
    const pane = page.locator('.tab-pane[data-value="Hmsc-HPC Workflow"]');
    const language = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(l => document.documentElement.lang === l &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    };
    const waitCheck = text => page.waitForFunction(t =>
      document.getElementById("hmschpc_check_messages")?.textContent.includes(t), text);
    await language("en");
    await page.evaluate(() => studioNavigate("Hmsc-HPC Workflow"));
    await pane.waitFor();
    await pane.evaluate(async el => {
      for (let i = 0; i < 8; i++) {
        el.querySelectorAll("details:not([open])").forEach(node => node.open = true);
        el.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
        if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
        await new Promise(resolve => setTimeout(resolve, 100));
      }
    });
    const choose = (key, code) => field(key).evaluate((el, value) => el.selectize.setValue(value), code);
    const upload = async (key, file) => {
      await field(key).setInputFiles(file);
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    };
    const textFile = (name, text) => ({name, mimeType:"text/plain", buffer:Buffer.from(text)});
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await upload("X_file", path.join(fixture, "XData.csv"));
    const species = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").split(/\r?\n/u)[0].match(/sp\d+/g);
    assert.equal(species.length, 3);
    const [a,b,c] = species;
    await choose("distribution", "gaussian");
    await choose("phylogeny_mode", "newick");
    await field("run_sampler").uncheck();
    await field("use_traits").check();
    await upload("traits_file", textFile("traits.csv", ["species_id,wing_mm,body_mm", ...species.map((s,i) => [s,i+2,i*i+5].join(","))].join("\n") + "\n"));
    await upload("phylo_tree_file", textFile("invalid.nwk", "This is not a Newick tree.\n"));
    await field("check").click();
    await waitCheck(rows[4][0]);
    const waitRun = async (status, marker) => {
      const out = path.join(stage, "output");
      const listing = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
      const before = new Set(listing());
      await field("run").click();
      const end = Date.now() + 120000;
      while (Date.now() < end) {
        const root = listing().filter(n => !before.has(n)).map(n => path.join(out,n))
          .find(dir => fs.existsSync(path.join(dir,marker)));
        if (root) {
          const statusFile = path.join(root,"diagnostics/engine_status.json");
          assert.equal(JSON.parse(fs.readFileSync(statusFile,"utf8")).status, status);
          runs.push({root, status});
          return root;
        }
        const summary = await field("run_summary").textContent();
        if (summary.startsWith("Status: fit_failed")) throw Error(summary);
        await new Promise(resolve => setTimeout(resolve,250));
      }
      throw Error(await field("run_summary").textContent());
    };
    const failed = await waitRun("check_failed","diagnostics/Hmsc-HPC_error.txt");
    assert.match(fs.readFileSync(path.join(failed,"diagnostics/data_check_messages.csv"),"utf8"),
      /Could not derive a correlation matrix from the Newick tree/u);
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      for (const row of rows.slice(0,4)) await pane.getByText(row[i], {exact:true}).waitFor();
      await waitCheck(rows[4][i]);
      assert.equal(await field("distribution").inputValue(), "gaussian");
      assert.equal(await field("phylogeny_mode").inputValue(), "newick");
      assert.equal(await field("trait_formula").inputValue(), "~ .");
      assert(await field("use_traits").isChecked());
      checked.push({locale, displayed: rows.length});
    }
    await language("en");
    await upload("phylo_tree_file", textFile("valid.nwk", "(("+a+":1,"+b+":1):1,"+c+":2);\n"));
    await field("check").click();
    await waitCheck("Newick tree tips match Y species");
    const tree = await waitRun("model_defined","RUN_MODEL_DEFINED.txt");
    await choose("phylogeny_mode", "taxonomy");
    await upload("taxonomy_file", textFile("taxonomy.csv", "species_id,genus\n"+a+",A\n"+b+",A\n"+c+",B\n"));
    await field("check").click();
    await waitCheck("taxonomy.csv species and taxonomic-rank columns match Y species");
    const taxonomy = await waitRun("model_defined","RUN_MODEL_DEFINED.txt");
    const read = (root, file) => fs.readFileSync(path.join(root,file),"utf8");
    for (const [root, source] of [[tree,"newick_tree"],[taxonomy,"taxonomy_table"]]) {
      const yaml = read(root,"workflow_scripts/hmschpc_model.yaml");
      assert.match(yaml,/distribution: normal\b/u);
      assert.match(yaml,/X: ~ x001\b/u);
      assert.match(yaml,/trait_formula: ~ wing_mm \+ body_mm\b/u);
      assert(read(root,"tables/phylogeny_input_contract.csv").includes(source));
      assert(read(root,"data/derived_phylogeny_correlation.csv").startsWith('"","'+a+'","'+b+'","'+c+'"'));
      assert(!fs.existsSync(path.join(root,"samples/posterior.h5")));
    }
    assert.notEqual(read(tree,"data/derived_phylogeny_correlation.csv"), read(taxonomy,"data/derived_phylogeny_correlation.csv"));
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report, JSON.stringify({sha256:crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages:rows.map(r=>r[0]), checked, errors, runs},null,2)+"\n");
    console.log("Verified 15 locales, invalid Newick rejection, and Newick/taxonomy compilation.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
