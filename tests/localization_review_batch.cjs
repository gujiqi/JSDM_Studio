// Check a single reviewed batch against an isolated, live application.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, filename, section, report, fixture] = process.argv.slice(2);
const fixtures = ["--hmsc-core","--hmsc-random","--hmsc-group","--hmsc-xrrr","--hmsc-mcmc","--hmsc-priors","--hmsc-results","--hmsc-support","--hmsc-diagnostics","--hmsc-plot-options"];
if (!url || !filename || !section || !report || (fixture && !fixtures.includes(fixture))) {
  throw Error("Usage: node tests/localization_review_batch.cjs URL CATALOG PAGE REPORT [" + fixtures.join("|") + "]");
}
const catalog = fs.readFileSync(filename);
const rows = [], rowModes = [];
let modes = ["all"];
for (const line of catalog.toString("utf8").split(/\r?\n/)) {
  if (line.startsWith("# modes: ")) modes = line.slice("# modes: ".length).split(",");
  if (!line || line.startsWith("#")) continue;
  rows.push(line.split("|"));
  rowModes.push(modes);
}
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
assert(rows.length > 0 && rows.every(row => row.length === locales.length));
const hmscCore = {
  hmsc_distr:"poisson", hmsc_XFormula:"~ pH + canopy", hmsc_TrFormula:"~ height_mm",
  hmsc_use_traits:true, hmsc_use_phylogeny:true
};
const randomCases = {
  none: [],
  sample: ["hmsc_random_effect_column"],
  spatial_full: ["hmsc_longlat"],
  spatial_nngp: ["hmsc_longlat","hmsc_nNeighbours"],
  spatial_gpp: ["hmsc_longlat","hmsc_sKnot_file"]
};
const randomInputs = {
  hmsc_random_effect_column: "plot_qa", hmsc_lon_col: "x_qa", hmsc_lat_col: "y_qa",
  hmsc_sKnot_file: "knots_qa.csv"
};
const randomControls = Array.from(new Set(Object.values(randomCases).flat()));
const groupModes = ["group-placeholder","group-title"];
const xrrrModes = ["xrrr-off","xrrr-on"];
const xrrrInputs = {
  hmsc_XRRR_file:"data/covariates_qa.csv", hmsc_XRRRFormula:"~ heat_qa + water_qa - 1",
  hmsc_ncRRR:"3", hmsc_XRRRScale:false
};
const constructorInputs = {
  hmsc_Loff_file:"data/offset_qa.csv", hmsc_ranLevelsUsed:"sample,plot", hmsc_XScale:false
};
const mcmcFields = ["samples","transient","thin","nChains","nParallel","verbose"].map(x => "hmsc_"+x);
const presetFixtures = [
  ["Quick test","Software check",[50,25,1,2,1,10]],
  ["Standard","Standard sampler settings",[1000,500,5,4,1,100]],
  ["Publication","Longer sampler run",[10000,5000,10,4,1,1000]],
  ["Custom","Custom sampler settings",null]
];
const customMcmc = Object.fromEntries(mcmcFields.map((id,i) => [id,["130","75","3","3","2","0"][i]]));
const priorInputs = {
  hmsc_alignPost:false, hmsc_sample_prior:true, hmsc_pool_chains:true, hmsc_use_default_priors:false,
  hmsc_updater_GammaEta:false, hmsc_updater_Beta:false, hmsc_updater_Gamma:false, hmsc_updater_Omega:false,
  hmsc_a1:"3", hmsc_b1:"0.7", hmsc_a2:"5", hmsc_b2:"0.8", hmsc_alphapw:"0.2,0.4,2,0.6"
};
const initOptions = [
  ["fixed effects","Fixed-effect initialization"],
  ["random","Random initialization using Hmsc defaults"],
  ["current","Hmsc defaults (legacy current)"],
  ["default","Hmsc default initialization"]
];
const priorDuplicates = new Map([
  ["Legacy compatibility field. Saved in the configuration but not passed to the current Hmsc sampler.",3],
  ["Parameter of the multiplicative gamma-process shrinkage prior. Leave blank to use the existing or default prior value.",4]
]);
const supportFixture = fixture === "--hmsc-support";
const diagnosticFixture = fixture === "--hmsc-diagnostics";
const plotFixture = fixture === "--hmsc-plot-options";
const resultsFixture = fixture === "--hmsc-results" || supportFixture || diagnosticFixture || plotFixture;
const omegaOrder = {
  original:"Original species order", AOE:"Eigenvector angle", FPC:"First principal component",
  hclust:"Hierarchical clustering", alphabet:"Alphabetical by species name"
};
const resultDefaults = plotFixture ? {
  hmsc_varpart_order_explained:true, hmsc_varpart_order_raw:false, hmsc_show_sp_names_beta:false,
  hmsc_plotTree:false, hmsc_show_sp_names_omega:true, hmsc_species_list:"", hmsc_trait_list:"",
  hmsc_env_list:"", hmsc_nfolds:"2", hmsc_partition_column:"sample", hmsc_compute_sair:false
} : diagnosticFixture ? {
  hmsc_conv_beta:true, hmsc_conv_gamma:true, hmsc_conv_omega:true, hmsc_maxOmega:"10",
  hmsc_conv_rho:true, hmsc_conv_alpha:true, hmsc_effective_size:true, hmsc_gelman_psrf:true,
  hmsc_plot_beta:true, hmsc_plot_gamma:true
} : supportFixture ? {
  hmsc_out_gradients:false, hmsc_beta_support:true, hmsc_gamma_support:true, hmsc_omega_support:true
} : {
  hmsc_out_predicted:true, hmsc_out_fit:true, hmsc_out_cv:true, hmsc_out_waic:false,
  hmsc_out_diag:true, hmsc_out_params:true, hmsc_out_vp:true, hmsc_out_omega:true
};
const resultSelections = plotFixture ?
  {...resultDefaults, hmsc_varpart_order_explained:false, hmsc_varpart_order_raw:true, hmsc_plotTree:true,
    hmsc_show_sp_names_omega:false, hmsc_species_list:"sp_b,sp_a", hmsc_trait_list:"height_mm",
    hmsc_env_list:"pH,moisture", hmsc_nfolds:"7", hmsc_partition_column:"plot_qa", hmsc_compute_sair:true} :
  diagnosticFixture ?
  {...resultDefaults, hmsc_maxOmega:"23", hmsc_conv_beta:false, hmsc_gelman_psrf:false, hmsc_plot_gamma:false} :
  supportFixture ?
  {...resultDefaults, hmsc_out_gradients:true, hmsc_beta_support:false, hmsc_omega_support:false} :
  {...resultDefaults, hmsc_out_predicted:false, hmsc_out_waic:true, hmsc_out_params:false};
const resultLabels = plotFixture ? {
  hmsc_varpart_order_explained:"Order by explained variation", hmsc_varpart_order_raw:"Original plot order (legacy)",
  hmsc_show_sp_names_beta:"Show species names in Beta plots", hmsc_plotTree:"plotTree", hmsc_omega_order:"Species order in Omega plots",
  hmsc_show_sp_names_omega:"Show species names in Omega", hmsc_species_list:"species.list", hmsc_trait_list:"trait.list",
  hmsc_env_list:"env.list", hmsc_nfolds_range:"nfolds", hmsc_partition_column:"Cross-validation grouping column",
  hmsc_compute_sair:"computeSAIR"
} : diagnosticFixture ? {
  hmsc_conv_beta:"Beta", hmsc_conv_gamma:"Gamma", hmsc_conv_omega:"Omega", hmsc_maxOmega_range:"maxOmega",
  hmsc_conv_rho:"rho", hmsc_conv_alpha:"alpha", hmsc_effective_size:"effectiveSize", hmsc_gelman_psrf:"Gelman PSRF",
  hmsc_plot_beta:"plotBeta", hmsc_plot_gamma:"plotGamma"
} : supportFixture ? {
  hmsc_out_gradients:"Environmental gradients", hmsc_beta_support:"Posterior support for Beta",
  hmsc_gamma_support:"Posterior support for Gamma", hmsc_omega_support:"Posterior support for Omega"
} : {
  hmsc_out_predicted:"computePredictedValues", hmsc_out_fit:"evaluateModelFit", hmsc_out_cv:"Cross-validation",
  hmsc_out_waic:"computeWAIC", hmsc_out_diag:"MCMC diagnostics", hmsc_out_params:"Parameter estimates",
  hmsc_out_vp:"Variance partitioning", hmsc_out_omega:"Associations / Omega"
};
assert(rowModes.every(m => m.every(k => k === "all" ||
  (fixture === "--hmsc-random" && Object.hasOwn(randomCases,k)) ||
  (fixture === "--hmsc-group" && groupModes.includes(k)) ||
  (fixture === "--hmsc-xrrr" && xrrrModes.includes(k)) ||
  (fixture === "--hmsc-mcmc" && k === "preset-option") ||
  (fixture === "--hmsc-priors" && k === "init-option") || (plotFixture && k === "omega-option"))));

const readValues = (page, ids) => page.evaluate(ids => Object.fromEntries(ids.map(id => {
  const el = document.getElementById(id);
  return [id, el.type === "checkbox" ? el.checked : el.value];
})), ids);
const switchRandom = async (page, mode) => {
  await page.locator("#hmsc_random_mode").evaluate((select,mode) => select.selectize.setValue(mode), mode);
  const shown = randomCases[mode];
  for (const id of randomControls) {
    await page.locator("#" + id).waitFor({state:shown.includes(id) ? "visible" : "hidden"});
  }
  assert.equal(await page.locator("#hmsc_random_mode").inputValue(), mode);
};
const switchXrrr = async (page, enabled) => {
  await page.locator("#hmsc_use_XRRR").setChecked(enabled);
  for (const id of Object.keys(xrrrInputs))
    await page.locator("#"+id).waitFor({state:enabled ? "visible" : "hidden"});
};
const populate = async (page, inputs) => {
  for (const [id,value] of Object.entries(inputs)) {
    const input = page.locator("#"+id);
    if (typeof value === "boolean") await input.setChecked(value);
    else await input.fill(value);
  }
};
const selectPreset = async (page,code) => {
  await page.locator("#hmsc_preset").evaluate((el,code) => el.selectize.setValue(code),code);
  assert.equal(await page.locator("#hmsc_preset").inputValue(),code);
};
const selectInit = async (page,code) => {
  const loc = page.locator("#hmsc_initPar");
  await loc.evaluate((el,k) => el.selectize.setValue(k),code);
  assert.equal(await loc.inputValue(),code);
  return loc.evaluate((el,k) => el.selectize.getItem(k).text().trim(),code);
};
const waitMcmc = async (page,values) => {
  await page.waitForFunction(({ids,values}) => ids.every((id,i) =>
    document.getElementById(id)?.value === String(values[i])), {ids:mcmcFields,values});
};

const assertDisplayed = async (page, locale, section, expected) => {
  await page.waitForFunction(({section, expected}) => {
    const clean = s => s.trim().replace(/\s+/gu, " ");
    const root = Array.from(document.querySelectorAll(".tab-pane.active")).find(el => el.dataset.value === section);
    if (!root) return false;
    // Adjacent Shiny fragments may be coalesced into one DOM text node.
    const shown = clean(root.innerText);
    return expected.every(text => shown.includes(clean(text)));
  }, {section, expected}, {timeout:15000}).catch(async error => {
    const missing = await page.evaluate(expected => {
      const clean = s => s.trim().replace(/\s+/gu, " ");
      const shown = clean(document.querySelector(".tab-pane.active")?.innerText ?? "");
      return expected.filter(s => !shown.includes(clean(s)));
    }, expected);
    throw Error(locale + " missing on " + section + ": " + JSON.stringify(missing), {cause:error});
  });
};
const addGroup = async (page,n) => {
  await page.locator("#hmsc_add_group").click();
  await page.waitForFunction(id => Boolean(document.getElementById(id)?.selectize), "hmsc_group_col_"+n);
};
const assertGroupChrome = async (page,n,prompt,title) => {
  await page.waitForFunction(({n,prompt,title}) => {
    const selectize = document.getElementById("hmsc_group_col_"+n)?.selectize;
    const remove = document.getElementById("hmsc_group_remove_"+n);
    return selectize?.settings.placeholder === prompt && selectize.$control_input[0]?.placeholder === prompt &&
      remove?.title === title && remove?.getAttribute("aria-label") === title;
  }, {n,prompt,title}, {timeout:15000});
};

const open = async (page, section) => {
  await page.evaluate(section => studioNavigate(section), section);
  const pane = page.locator(".tab-pane.active[data-value=" + JSON.stringify(section) + "]");
  await pane.waitFor();
  await pane.evaluate(async el => {
    for (let i=0; i<10; i++) {
      el.querySelectorAll("details:not([open])").forEach(d => d.open = true);
      if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) return;
      el.querySelectorAll(".accordion-button.collapsed").forEach(b => {
        if (!document.getElementById(b.getAttribute("aria-controls"))?.classList.contains("collapsing")) b.click();
      });
      await new Promise(r => setTimeout(r, 100));
    }
    throw new Error("Could not expand every accordion on this page.");
  });
};

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, {waitUntil:"networkidle"});
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    assert.deepEqual(await page.locator("#studio-language option").evaluateAll(es => es.map(e => e.value)), locales);
    await open(page, section);
    if (fixture === "--hmsc-core") {
      assert.equal(section, "Hmsc Workflow");
      await page.locator("#hmsc_distr").evaluate(s => s.selectize.setValue("poisson"));
      for (const id of ["hmsc_XFormula","hmsc_TrFormula"]) await page.locator("#"+id).fill(hmscCore[id]);
      for (const id of ["hmsc_use_traits","hmsc_use_phylogeny"]) await page.locator("#"+id).check();
    }
    if (fixture === "--hmsc-random") {
      assert.equal(section, "Hmsc Workflow");
      await switchRandom(page, "sample");
      await page.locator("#hmsc_random_effect_column").fill(randomInputs.hmsc_random_effect_column);
      await switchRandom(page, "spatial_gpp");
      for (const id of ["hmsc_lon_col","hmsc_lat_col","hmsc_sKnot_file"])
        await page.locator("#"+id).fill(randomInputs[id]);
    }
    if (fixture === "--hmsc-group") {
      assert.equal(section, "Hmsc Workflow");
      await addGroup(page,1);
      await addGroup(page,2);
      await page.locator("#hmsc_study_file").setInputFiles({
        name:"studyDesign.csv", mimeType:"text/csv", buffer:Buffer.from("site_id,Home,year\ns1,plot_01,2025\ns2,plot_01,2025\n")
      });
      await page.waitForFunction(() => Object.hasOwn(document.getElementById("hmsc_group_col_2")?.selectize?.options ?? {},"Home"));
      await page.locator("#hmsc_group_col_2").evaluate(select => select.selectize.setValue("Home"));
    }
    if (fixture === "--hmsc-xrrr") {
      assert.equal(section, "Hmsc Workflow");
      await populate(page, constructorInputs);
      await switchXrrr(page,true);
      await populate(page, xrrrInputs);
    }
    if (fixture === "--hmsc-mcmc") {
      assert.equal(section, "Hmsc Workflow");
      await selectPreset(page,"Custom");
      await populate(page,customMcmc);
    }
    if (fixture === "--hmsc-priors") {
      assert.equal(section, "Hmsc Workflow");
      await selectInit(page,"current");
      await populate(page, priorInputs);
    }
    if (resultsFixture) {
      assert.equal(section, "Hmsc Workflow");
      assert.deepEqual(await readValues(page,Object.keys(resultDefaults)),resultDefaults,"Hmsc results defaults changed");
      await populate(page, resultSelections);
    }
    const omega = page.locator("#hmsc_omega_order");
    if (plotFixture) {
      assert.equal(await omega.inputValue(),"original");
      await omega.evaluate(el => el.selectize.setValue("hclust"));
    }
    for (const [i, locale] of locales.entries()) {
      const randomMode = fixture === "--hmsc-random" ? await page.locator("#hmsc_random_mode").inputValue() : null;
      const xrrrEnabled = fixture === "--hmsc-xrrr" ? await page.locator("#hmsc_use_XRRR").isChecked() : null;
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale, locale);
      const record = {locale, displayed:rows.length};
      if (fixture === "--hmsc-random") {
        assert.equal(await page.locator("#hmsc_random_mode").inputValue(), randomMode, locale + " changed a mode code");
        assert.deepEqual(await readValues(page,Object.keys(randomInputs)), randomInputs, locale + " changed a column or file name");
        record.branches = [];
        const checkedRows = new Set();
        for (const mode of Object.keys(randomCases)) {
          await switchRandom(page, mode);
          const matching = rows.flatMap((row,j) => rowModes[j].includes("all") || rowModes[j].includes(mode) ? [j] : []);
          await assertDisplayed(page, locale + "/" + mode, section, matching.map(j => rows[j][i]));
          for (const j of matching) checkedRows.add(j);
          record.branches.push({mode, displayed:matching.length});
        }
        assert.equal(checkedRows.size, rows.length);
        record.inputValuesPreserved = true;
      } else if (fixture === "--hmsc-group") {
        const attributes = groupModes.map(mode => rows[rowModes.findIndex(m => m.includes(mode))][i]);
        await assertDisplayed(page, locale, section, rows.flatMap((row,j) => rowModes[j].includes("all") ? [row[i]] : []));
        await assertGroupChrome(page,1,...attributes);
        const columns = await page.locator("#hmsc_group_col_2").evaluate(el => {
          const s = el.selectize, labels = s.settings.labelField;
          return { selected:s.getValue(), option:s.options.Home?.[labels], item:s.getItem("Home").text(),
            year:s.options.year?.[labels], input:el.value };
        });
        assert.deepEqual(columns,{selected:"Home",option:"Home",item:"Home",year:"year",input:"Home"},
          locale + " rewrote an uploaded column name");
        record.inputValuesPreserved = true;
        record.groupChromeLocalized = true;
      } else if (fixture === "--hmsc-xrrr") {
        assert.equal(await page.locator("#hmsc_use_XRRR").isChecked(), xrrrEnabled, locale + " changed the XRRR toggle");
        const entries = {...constructorInputs, ...xrrrInputs};
        assert.deepEqual(await readValues(page,Object.keys(entries)),entries, locale + " changed XRRR or constructor settings");
        record.branches = [];
        for (const mode of xrrrModes) {
          await switchXrrr(page, mode === "xrrr-on");
          const matching = rows.flatMap((row,j) => rowModes[j].includes("all") || rowModes[j].includes(mode) ? [row[i]] : []);
          await assertDisplayed(page, locale + "/" + mode, section, matching);
          record.branches.push({mode,displayed:matching.length});
        }
        record.inputValuesPreserved = true;
      } else if (fixture === "--hmsc-mcmc") {
        assert.equal(await page.locator("#hmsc_preset").inputValue(),"Custom",locale + " changed the preset code");
        assert.deepEqual(await readValues(page,mcmcFields),customMcmc,locale + " changed sampler values");
        await assertDisplayed(page,locale,section,rows.flatMap((row,j) => rowModes[j].includes("all") ? [row[i]] : []));
        record.presets = [];
        const presetRows = rows.filter((row,j) => rowModes[j].includes("preset-option"));
        assert.equal(presetRows.length,presetFixtures.length);
        for (const [code,source,values] of presetFixtures) {
          const expected = presetRows.find(row => row[0] === source)?.[i];
          assert(expected, "Missing display label for preset " + code);
          await selectPreset(page,code);
          if (values) await waitMcmc(page,values);
          else await waitMcmc(page,presetFixtures[2][2]);
          const shown = await page.locator("#hmsc_preset").evaluate((el,code) =>
            el.selectize.getItem(code).text().trim(),code);
          assert.equal(shown,expected,locale + " " + code);
          record.presets.push(code);
        }
        await populate(page,customMcmc);
        record.inputValuesPreserved = true;
      } else if (fixture === "--hmsc-priors") {
        assert.equal(await page.locator("#hmsc_initPar").inputValue(),"current",locale + " changed initPar");
        assert.deepEqual(await readValues(page,Object.keys(priorInputs)),priorInputs,locale + " changed prior settings");
        await assertDisplayed(page,locale,section,rows.flatMap((row,j) => rowModes[j].includes("all") ? [row[i]] : []));
        const optionRows = rows.filter((row,j) => rowModes[j].includes("init-option"));
        assert.equal(optionRows.length,initOptions.length);
        record.initOptions = [];
        for (const [code,source] of initOptions) {
          const expected = optionRows.find(row => row[0] === source)?.[i];
          assert(expected, "Missing display label for initPar " + code);
          assert.equal(await selectInit(page,code),expected,locale + " " + code);
          record.initOptions.push(code);
        }
        for (const [source,count] of priorDuplicates) {
          const message = rows.find(row => row[0] === source)?.[i];
          assert(message, source);
          assert.equal(await page.locator(".tab-pane.active .param-help").getByText(message,{exact:true}).count(),
            count,locale + " repeated prior help");
        }
        await selectInit(page,"current");
        record.inputValuesPreserved = true;
      } else {
        await assertDisplayed(page, locale, section, rows.flatMap((row,j) => rowModes[j].includes("all") ? [row[i]] : []));
      }
      if (fixture === "--hmsc-core") {
        const controls = await readValues(page, Object.keys(hmscCore));
        assert.deepEqual(controls, hmscCore, locale + " changed an Hmsc input");
        record.inputValuesPreserved = true;
      }
      if (resultsFixture) {
        assert.deepEqual(await readValues(page,Object.keys(resultSelections)),resultSelections,locale + " changed output settings");
        if (diagnosticFixture) {
          assert.equal(await page.locator("#hmsc_maxOmega_range").inputValue(),"23",locale + " changed the linked slider");
        }
        if (plotFixture) {
          assert.equal(await omega.inputValue(),"hclust",locale + " rewrote the selected order code");
          assert.equal(await page.locator("#hmsc_nfolds_range").inputValue(),"7",locale + " changed the linked slider");
          const options = rows.filter((row,j) => rowModes[j].includes("omega-option"));
          const codes = Object.keys(omegaOrder);
          assert.equal(options.length,codes.length);
          const expected = Object.fromEntries(codes.map(code => {
            const row = options.find(row => row[0] === omegaOrder[code]);
            assert(row, "Missing order label for " + code);
            return [code,row[i] + " (" + code + ")"];
          }));
          await page.locator("#hmsc_omega_order + .selectize-control .selectize-input").click();
          const menuOptions = page.locator("#hmsc_omega_order + .selectize-control .selectize-dropdown [data-selectable][data-value]");
          await menuOptions.first().waitFor({state:"visible"});
          const dropdown = await menuOptions.evaluateAll(shown =>
            Object.fromEntries(shown.map(e => [e.dataset.value,e.innerText.trim()])));
          await page.keyboard.press("Escape");
          assert.deepEqual(dropdown,expected,locale + " untranslated or misbound menu option");
          for (const code of codes) {
            const item = await omega.evaluate((el,code) => {
              el.selectize.setValue(code);
              return el.selectize.getItem(code).text().trim();
            },code);
            assert.equal(item, expected[code]);
            assert.equal(await omega.inputValue(),code);
          }
          await omega.evaluate(el => el.selectize.setValue("hclust"));
          record.omegaOrderCodesChecked = codes;
        }
        for (const [id,source] of Object.entries(resultLabels)) {
          const expected = rows.find(row => row[0] === source)?.[i] ?? source;
          const label = await page.locator("#"+id).evaluate(el =>
            (el.selectize?.$control_input[0] ?? el).labels[0]?.innerText.trim());
          assert.equal(label,expected,locale + " " + id);
        }
        record.inputValuesPreserved = true;
        record.resultLabelsChecked = Object.keys(resultLabels);
      }
      checked.push(record);
    }
    if (fixture === "--hmsc-group") {
      const attributes = groupModes.map(mode => rows[rowModes.findIndex(m => m.includes(mode))].at(-1));
      await addGroup(page,3);
      await assertGroupChrome(page,3,...attributes);
      await page.locator("#hmsc_group_remove_2").click();
      await page.locator("#hmsc-group-row-2").waitFor({state:"detached"});
      assert.equal(await page.locator("#hmsc-group-row-1").count(),1);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ section, file:path.basename(filename),
      sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, errors }, null, 2) + "\n");
    console.log("PASS:", rows.length * locales.length, "live localized text assertions on", section);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
