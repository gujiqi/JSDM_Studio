"use strict";
const fs = require("node:fs");
const path = require("node:path");
const locales = ["zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const src = __dirname;
const www = path.join(src, "../www");
const entries = new Map();
const preservedReviewTokens = /\b(?:CSV|TSV|ZIP|CPU|MCMC|NNGP|GPP|PyTorch|TensorFlow|CRS|Newick|Omega|Gamma|Eta\/Lambda|corMu\/sigMu|used_config\.yml|site_id|sample_id|species_id|typeNames?|iid|Full|Finnish_birds_2014|fit_failed|check_failed|model_defined|probit|poisson|sp_[123]|newdata(?:\.csv)?|newcoords\.csv|Y\/X|XData(?:\.csv)?|TrData(?:\.csv)?|XFormula|life_form|height_mm)\b/g;
const exampleFormulas = ["~ .","~ pH + moisture + canopy","~ life_form + height_mm + reproduction"];
const reviewedKeys = new Set();
const reviewNumbers = s => (s.match(/[0-9]+/g) || []).map(Number).sort((a, b) => a - b).join(",");
for (const name of fs.readdirSync(src).filter(n => n.endsWith(".psv")).sort()) {
  for (const [line, row] of fs.readFileSync(path.join(src,name),"utf8").trimEnd().split(/\r?\n/).entries()) {
    if (!row || row.startsWith("#")) continue;
    const [key, ...values] = row.split("|");
    if (entries.has(key) || values.length !== locales.length || values.some(v => !v || v !== v.trim())) throw Error(name + ":" + (line+1) + " invalid or duplicate row: " + key);
    const tokens = s => (s.match(/\{\w+\}/g) || []).sort().join(",");
    if (values.some(v => tokens(v) !== tokens(key))) throw Error("Placeholder mismatch: "+key);
    if (name.startsWith("reviewed-")) {
      const preserved = (key.match(preservedReviewTokens) || []).filter(token =>
        token !== "Gamma" || !key.includes("inverse-Gamma"));
      if (name === "reviewed-workflow-seeds-01.psv")
        preserved.push(...(key.match(/--rngseed|hmsc\.run_gibbs_sampler|mcmc\.control\$seed|set\.seed\(\)|\b(?:R|Python|GPU|sjSDM_cv|sjSDM|jSDM|JAGS)\b/g) || []));
      if (name === "reviewed-boral-sampler-01.psv")
        preserved.push(...(key.match(/prior\.control\$type|n\.thin|\b(?:boral|HPD|DIC|get\.mcmcsamples)\b|(?:tables|mcmc)\//g) || []));
      if (name === "reviewed-boral-selection-01.psv") {
        preserved.push(...(key.match(/\b(?:X|SSVS|which\.traits|JAGS|boral)\b/g) || []));
        const signedCodes = s => (s.match(/-1/g) || []).length;
        if (values.some(v => signedCodes(v) !== signedCodes(key)))
          throw Error("Signed SSVS code mismatch: " + key);
      }
      if (name === "reviewed-boral-trait-controls-01.psv")
        preserved.push(...(key.match(/\b(?:boral|SSVS|traits\.csv|Y\.csv|ranef\.ids\.csv)\b/g) || []));
      if (name === "reviewed-boral-diagnostics-01.psv")
        preserved.push(...(key.match(/\b(?:boral|HPD|Dunn-Smyth|lvsplot|tidyboral|R)\b/g) || []));
      if (name === "reviewed-boral-diagnostics-02.psv")
        preserved.push(...(key.match(/\b(?:HPD|ranef\.ids)\b/g) || []));
      if (name === "reviewed-boral-output-01.psv")
        preserved.push(...(key.match(/\b(?:boral|JAGS|HTML|PDF|R|models\/boral_model\.rds|jags\/jagsboralmodel\.txt|report\/boral_report\.html)\b/g) || []));
      if (name === "reviewed-boral-run-results-01.psv")
        preserved.push(...(key.match(/\b(?:boral|JAGS)\b/g) || []));
      if (name === "reviewed-boral-model-settings-01.psv" && /\bY\b/.test(key))
        preserved.push("Y");
      if (name === "reviewed-boral-row-effect-01.psv")
        preserved.push("fixed", "random", "X");
      if (name === "reviewed-project-capability-boundaries-01.psv")
        preserved.push(...(key.match(/\b(?:boral|Studio)\b/g) || []));
      if (name === "reviewed-gjam-response-type-warning-01.psv")
        preserved.push(...(key.match(/\b(?:PA|CON|CA|DA|FC|CC|OC|CAT)\b/g) || []));
      if (name === "reviewed-sjsdm-boundary-fit-01.psv")
        preserved.push(...(key.match(/\b(?:sjSDM|Hmsc|Omega)\b/g) || []));
      if (name === "reviewed-priority-three-workflows-01.psv")
        preserved.push(...(key.match(/\b(?:jSDM|sjSDM|Hmsc|boral|gjam|get_residual_cor|lasso|ridge)\b|n_latent > 1|alpha = [01]/g) || []));
      if (name === "reviewed-priority-workflow-prose-02.psv")
        preserved.push(...(key.match(/\b(?:sjSDM|env|getSe|p_values\.csv|JAGS)\b|intercept-only/g) || []));
      if (name === "reviewed-priority-workflow-prose-03.psv")
        preserved.push(...(key.match(/~ 0 \+ [x.]|~ \.|n_latent [>+] [02]|\b(?:binomial_probit|jSDM_binomial_probit_sp_constrained|lambda|site_formula|DNN|jSDM)\b|intercept-only/g) || []));
      if (name === "reviewed-jsdm-initialization-diagnostics-01.psv")
        preserved.push(...(key.match(/\bjSDM\b|n_latent > 1/g) || []));
      if (name === "reviewed-jsdm-prediction-output-01.psv")
        preserved.push(...(key.match(/\bpredict\.jSDM\b|\bjSDM\b|\b(?:quantile|PDF)\b/g) || []));
      if (name === "reviewed-gjam-observation-prediction-01.psv")
        preserved.push(...(key.match(/\b(?:PREDICTX|gjamTrimY|censor\.csv|X|Y|CC)\b|(?:-Inf|\bInf\b)/g) || []));
      if (name === "reviewed-gjam-covariate-sensitivity-01.psv")
        preserved.push(...(key.match(/\b(?:xdata|effort\.csv|Y|PCA|gjamIIEplot)\b/g) || []));
      if (name === "reviewed-gjam-composition-priors-01.psv" && key.startsWith("When gjamTrimY"))
        preserved.push("gjamTrimY", "CC", "other");
      if (name === "reviewed-gjam-fit-status-01.psv" && key.startsWith("GJAM"))
        preserved.push("GJAM");
      if (name === "reviewed-gjam-input-validation-01.psv")
        preserved.push(...(key.match(/\b(?:GJAM|Y|random|notStandard|burnin|ng|effort\.csv)\b|>= 0/g) || []));
      if (name === "reviewed-gjam-input-validation-02.psv")
        preserved.push(...(key.match(/\b(?:GJAM|Y|FC|specByTrait\.csv|traitTypes\.csv)\b/g) || []));
      if (name === "reviewed-gjam-sampling-01.psv")
        preserved.push(...(key.match(/\b(?:ng|burnin|holdoutIndex\.csv|xdata|Gibbs)\b|chains\$ygibbs/g) || []));
      if (name === "reviewed-gjam-covariance-traits-01.psv")
        preserved.push(...(key.match(/\b(?:GJAM|REDUCT|ematrix)\b/g) || []));
      if (name === "reviewed-gjam-grouping-progress-01.psv")
        preserved.push(...(key.match(/\b(?:GJAM|grp|random)\b/g) || []), ...(key.startsWith("GJAM cannot") ? ["_", "-"] : []));
      if (name === "reviewed-sjsdm-association-controls-01.psv" && key.includes("reg_on_Cov"))
        preserved.push("reg_on_Cov");
      if (name === "reviewed-sjsdm-penalty-tuning-01.psv")
        preserved.push(...(key.match(/\b(?:bioticStruct|sjSDM_cv)\b/g) || []));
      if (name === "reviewed-sjsdm-dnn-architecture-01.psv")
        preserved.push("DNN");
      if (name === "reviewed-sjsdm-scheduler-device-01.psv")
        preserved.push(...(key.match(/\b(?:cpu|gpu|GPU|CUDA|PyTorch)\b/g) || []));
      if (name === "reviewed-sjsdm-training-precision-01.psv")
        preserved.push(...(key.match(/\b(?:sjSDM|float32|float64)\b/g) || []));
      if (name === "reviewed-sjsdm-spatial-anova-01.psv")
        preserved.push(...(key.match(/\b(?:spatial\.csv|generateSpatialEV|ANOVA|anova\.sjSDM|Monte Carlo)\b/g) || []));
      if (name === "reviewed-sjsdm-metacommunity-01.psv" && key.includes("internalStructure"))
        preserved.push("internalStructure");
      if (name === "reviewed-sjsdm-prediction-01.psv")
        preserved.push(...(key.match(/\b(?:newdata\.csv|new_spatial\.csv)\b/g) || []));
      if (name === "reviewed-workflow-readiness-01.psv")
        preserved.push(...(key.match(/\b(?:R|sjSDM)\b/g) || []));
      if (name === "reviewed-spocc-model-choice-01.psv")
        preserved.push(...(key.match(/~ elev \+ forest|~ day \+ observer \+ wind|\b(?:R|lme4)\b/g) || []));
      if (name === "reviewed-spocc-spatial-sampler-01.psv")
        preserved.push(...(key.match(/\b(?:lfMsPGOcc|coords\.csv|Studio|verbose)\b/g) || []));
      if (name === "reviewed-spocc-covariance-svc-01.psv")
        preserved.push(...(key.match(/\b(?:svcPGOcc|cb|brute)\b/g) || []));
      if (name === "reviewed-spocc-assessment-01.psv")
        preserved.push(...(key.match(/models\/spOccupancy_model\.rds|samples\/|\b(?:ppcOcc|spOccupancy)\b/g) || []));
      if (name === "reviewed-spocc-run-output-01.psv")
        preserved.push(...(key.match(/\b(?:HTML|spOccupancy)\b/g) || []));
      if (name === "reviewed-hmschpc-overview-runtime-01.psv")
        preserved.push(...(key.match(/~ elevation|\b(?:Python|TensorFlow|Y\.csv|none|random_slope_iid|spatial_full|PYTHONPATH)\b/g) || []));
      if (name === "reviewed-hmschpc-advanced-01.psv")
        preserved.push(...(key.match(/logdir\/|\b(?:TensorFlow|Beta|Eta|HDF5|hmcthin)\b/g) || []));
      if (name === "reviewed-hmschpc-seed-replay-01.psv" && key.includes("--rngseed"))
        preserved.push("--rngseed");
      if (name === "reviewed-hmschpc-outputs-01.psv")
        preserved.push(...(key.match(/\b(?:Rhat|Beta|matplotlib)\b/g) || []));
      if (name === "reviewed-hmschpc-input-phylogeny-01.psv")
        preserved.push(...(key.match(/~ \.|\b(?:Patsy|XData|poisson|probit|normal|gaussian|newick|Newick|taxonomy)\b/g) || []));
      if (name === "reviewed-spocc-integrated-01.psv")
        preserved.push(...(key.match(/\b(?:intPGOcc|integrated_sources\.csv|source|prefix)\b/g) || []).filter(token =>
          !["source", "prefix"].includes(token) || key.includes("source and prefix")));
      if (name === "reviewed-boral-run-notes-01.psv")
        preserved.push(...(key.match(/\b(?:n\.iteration|n\.burnin|n\.thin|which\.traits|ssvs\.traitsindex|ssvs\.index|SSVS|tidyboral|diagnostics\/tidyboral_warning\.txt)\b/g) || []));
      if (name === "reviewed-benchmark-plot-captions-01.psv")
        preserved.push(...(key.match(/\b(?:Hmsc|Dunn-Smyth|Q-Q)\b/g) || []));
      if (name === "reviewed-benchmark-observed-report-01.psv")
        preserved.push(...(key.match(/\b(?:01_benchmark_inputs|03_engine_outputs|09_configs|spOccupancy|AUC)\b/g) || []));
      if (name === "reviewed-benchmark-observed-results-01.psv")
        preserved.push(...(key.match(/07_reports\/observed_benchmark_report\.html|\b(?:jSDM|spOccupancy|GJAM)\b/g) || []));
      if (name === "reviewed-benchmark-design-matrix-01.psv")
        preserved.push(...(key.match(/diagnostics\/[a-z_]+\.(?:json|csv|txt)|design_matrix_report\.html|\b(?:link_aligned_template|observation_process_aligned_template|SHA-256)\b/g) || []));
      if (name === "reviewed-hmsc-random-levels-01.psv")
        preserved.push(...(key.match(/\b(?:studyDesign\.csv|site1_plot2|longlat|TRUE|FALSE|nNeighbours|sKnot|knots\.csv|longitude\/latitude|lon\/lat|x\/y)\b/g) || []));
      if (name === "reviewed-hmsc-random-levels-02.psv")
        preserved.push(...(key.match(/\b(?:HmscRandomLevel|random_mode = spatial|distMat(?:\.csv)?|random_xData\.csv|xData|sMethod|nfMax|plot_07|none)\b/g) || []));
      if (name === "reviewed-hmsc-constructor-01.psv")
        preserved.push(...(key.match(/\b(?:HMSC|TRUE|FALSE|Loff|offset\.csv|sample,plot|derived_phylogeny_correlation\.csv|data\/XRRRData\.csv|XRRRData|XRRRFormula|XRRRScale|XRRR|ncRRR)\b/g) || []));
      if (name === "reviewed-hmsc-mcmc-01.psv")
        preserved.push(...(key.match(/\b(?:HMSC|nChains)\b/g) || []));
      if (name === "reviewed-hmsc-priors-01.psv") {
        preserved.push(...(key.match(/\b(?:TRUE|FALSE|GammaEta|xData|initPar = NULL)\b/g) || []));
        if (key.includes("(legacy current)")) preserved.push("current");
        if (key.includes("0.1,0.5,1,0.5")) preserved.push("0.1,0.5,1,0.5");
      }
      if (name === "reviewed-hmsc-results-01.psv")
        preserved.push(...(key.match(/\b(?:HMSC|TRUE|FALSE|distr|RMSE|R2|AUC|TjurR2|SR2|createPartition|computePredictedValues|WAIC|convertToCodaObject|effectiveSize|Gelman PSRF|Beta|computeVariancePartitioning|computeAssociations)\b/g) || []));
      if (name === "reviewed-hmsc-results-02.psv")
        preserved.push(...(key.match(/\b(?:TRUE|FALSE|Beta)\b/g) || []));
      if (name === "reviewed-hmsc-results-03.psv")
        preserved.push(...(key.match(/\b(?:TRUE|FALSE|Beta|rho|alpha|corrplot|PSRF|PDF)\b/g) || []));
      if (name === "reviewed-hmsc-results-04.psv")
        preserved.push(...(key.match(/\b(?:TRUE|FALSE|Beta|corrplot|plotBeta|AOE|FPC|hclust|pH,moisture|studyDesign|sample|computeSAIR)\b/g) || []));
      if (name === "reviewed-hmsc-export-01.psv") {
        preserved.push(...(key.match(/\b(?:TRUE|FALSE|Hmsc|R|S[1-7])\b/g) || []));
        if (key.includes("inputs/")) preserved.push("inputs/");
      }
      if (name === "reviewed-file-runtime-01.psv" && key.includes("KiB")) preserved.push("KiB");
      if (name === "reviewed-hmsc-runtime-01.psv") {
        preserved.push(...(key.match(/\b(?:sampleMcmc|XRRR(?:Data)?)\b/g) || []));
        for (const folder of ["data/", "inputs/"]) if (key.includes(folder)) preserved.push(folder);
      }
      if (name === "reviewed-hmsc-validation-01.psv")
        preserved.push(...(key.match(/\b(?:Y|NA|R)\b/g) || []));
      if (name === "reviewed-hmsc-validation-02.psv")
        preserved.push(...(key.match(/\b(?:sample|studyDesign\.csv|prediction_studyDesign\.csv|coordinates\.csv)\b/g) || []));
      if (name === "reviewed-hmsc-validation-03.psv")
        preserved.push(...(key.match(/\b(?:Y|R|TrFormula)\b/g) || []));
      if (name === "reviewed-hmsc-validation-04.psv") {
        if (key.includes("Hmsc::predict()")) preserved.push("Hmsc::predict()");
        if (key.includes("NA")) preserved.push("NA");
      }
      if (name === "reviewed-hmsc-validation-05.psv") {
        preserved.push(...(key.match(/\b(?:nNeighbours|sKnot_file|nfMin|nfMax|nParallel|nChains|nfolds|samples|transient|thin|Hmsc|studyDesign\.csv)\b/g) || []));
        if (key.includes("Hmsc::constructKnots()")) preserved.push("Hmsc::constructKnots()");
      }
      if (name === "reviewed-hmschpc-upload-01.psv")
        preserved.push(...(key.match(/\b(?:Y|patsy|normal|spatial_full|random_slope_iid|taxonomy|newick)\b/g) || []));
      if (name === "reviewed-jsdm-upload-01.psv")
        preserved.push(...(key.match(/\b(?:Y\.csv|site_formula|trait_formula|jSDM_binomial_probit_long_format|binomial_logit|predict\.jSDM|Id_sites|Id_species)\b/g) || []));
      if (name === "reviewed-gjam-upload-01.psv")
        preserved.push(...(key.match(/\b(?:Y\.csv|censor\.csv|specByTrait\.csv|priorTemplate\.csv|PA|CON|CA|DA|FC|CC|OC|CAT|gjamPredict|gjamSpec2Trait|gjamPriorTemplate|holdoutN|sign-constrained)\b/g) || []));
      if (name === "reviewed-gjam-upload-01.psv" && key.startsWith("Use column,"))
        preserved.push("column", "value", "lower", "upper");
      if (name === "reviewed-jsdm-gjam-upload-errors-01.psv") {
        preserved.push(...(key.match(/\b(?:long_format\.csv|Y\.csv|jSDM_binomial_probit_long_format|binomial_logit|typeNames\.csv|effort\.csv|holdoutIndex\.csv)\b/g) || []));
        if (key.includes("1:nrow(Y)")) preserved.push("1:nrow(Y)");
      }
      if (name === "reviewed-spocc-upload-01.psv") {
        preserved.push(...(key.match(/\b(?:y\.csv|coords\.csv|occ\.formula|det\.formula|sp1_rep1|wind_rep[12]|NA|spPGOcc|spMsPGOcc|lfMsPGOcc|svcPGOcc|intPGOcc|x\/y)\b/g) || []));
        if (key.includes("~ 1")) preserved.push("~ 1");
        if (key.startsWith("For intPGOcc,")) preserved.push("source", "prefix");
        if (key.startsWith("For multi-species models,")) preserved.push("species");
      }
      if (name === "reviewed-sjsdm-upload-01.psv") {
        preserved.push(...(key.match(/\b(?:Y\.csv|OTUs|ASVs|intercept-only|generateSpatialEV|predict\.sjSDM|new_spatial\.csv|setWeights|folds\.csv|sjSDM_cv)\b/g) || []));
        if (key.startsWith("Studio saves the species")) preserved.push("species", "group");
      }
      if (name === "reviewed-spocc-sjsdm-upload-checks-01.psv")
        preserved.push(...(key.match(/\b(?:spatial\.csv|env\.csv|0\/1\/NA|generateSpatialEV|intercept-only)\b/g) || []));
      if (name === "reviewed-benchmark-upload-01.psv")
        preserved.push(...(key.match(/\b(?:site_id|visit_id|Y\.csv|XData\.csv|newdata\.csv|spOccupancy|Studio|ZIP|truth|CSV|0\/1)\b/g) || []));
      if (name === "reviewed-benchmark-upload-checks-01.psv")
        preserved.push(...(key.match(/\b(?:site_id|visit_id|Y\.csv|newdata\.csv|visits\.csv|test_y\.csv)\b/g) || []));
      if (name === "reviewed-benchmark-simulation-rules-01.psv")
        preserved.push(...(key.match(/\b(?:RMSE|ZIP|Omega|Eta\/Lambda|corMu\/sigMu)\b/g) || []));
      if (name === "reviewed-benchmark-observed-rules-01.psv")
        preserved.push(...(key.match(/\b(?:Brier|AUC|spOccupancy)\b/g) || []));
      if (name === "reviewed-benchmark-metric-headers-01.psv")
        preserved.push(...(key.match(/\b(?:Brier|AUC)\b/g) || []));
      if (/^reviewed-benchmark-result-(?:notes|unavailable)-01\.psv$/u.test(name))
        preserved.push(...(key.match(/standard\/effects_long\.csv|\b(?:visits\.csv|newdata\.csv|Lambda)\b/gu) ?? []));
      if (name === "reviewed-benchmark-samplers-01.psv")
        preserved.push(...(key.match(/mcmc \/ thin|n\.batch \* batch\.length|\b(?:MCMC|Adamax|Studio)\b/gu) ?? []));
      if (name === "reviewed-benchmark-simulation-signals-01.psv")
        preserved.push(...(key.match(/\b(?:Y_normal\.csv|predictor_correlation\.csv|residual_association_covariance\.csv|truth\/)/gu) ?? []));
      if (name === "reviewed-benchmark-simulation-size-01.psv" && key.includes("spOccupancy"))
        preserved.push("spOccupancy");
      if (name === "reviewed-benchmark-generating-structure-01.psv")
        preserved.push(...(key.match(/\b(?:logit|Hmsc-HPC|Hmsc|Studio)\b/gu) ?? []));
      if (name === "reviewed-benchmark-input-diagnostics-01.psv")
        preserved.push(...(key.match(/\b(?:0\/1|newdata\.csv)\b/gu) ?? []));
      if (name === "reviewed-benchmark-methods-report-01.psv")
        preserved.push(...(key.match(/09_configs\/universal_benchmark_config\.yml|truth\/(?:data_generation_config\.yml|true_species_associations\.csv)|\b(?:logit_occupancy_detection|probit_latent|logit|truth_vs_predictions\.csv|generating_structure_alignment\.csv|truth_profile|effect_scale|association_strength|residual_sd|observation_noise_sd|newdata|Hmsc-HPC|Hmsc|jSDM|GJAM|sjSDM|boral|spOccupancy)\b/gu) ?? []));
      if (/^reviewed-boral-(?:upload|trial-checks|trial-setting)-01\.psv$/u.test(name))
        preserved.push(...(key.match(/\b(?:Y\.csv|num\.lv|row\.ids|lv\.type|formula\.X|predict\.boral|trial\.size(?:\.csv)?|Studio|boral)\b/g) || []));
      if (/^reviewed-hmsc-(?:upload|prediction-notice)-01\.psv$/u.test(name)) {
        preserved.push(...(key.match(/\b(?:Y\.csv|coordinates\.csv|longlat|0\/1)\b/g) || []));
        if (key.includes("~ 1")) preserved.push("~ 1");
      }
      if (key.includes("~ temperature + moisture - 1")) preserved.push("~ temperature + moisture - 1");
      for (const formula of exampleFormulas) if (key.includes(formula)) preserved.push(formula);
      if (/^fitted\b|\bfitted status\b/.test(key)) preserved.push("fitted");
      if (/\bnormal for continuous responses\./.test(key)) preserved.push("normal");
      values.forEach((value, i) => {
        const sharedUnit = key === "{bytes} bytes" && ["es", "pt-BR"].includes(locales[i]);
        if ((value === key && !sharedUnit) || (/[0-9]/.test(key) && reviewNumbers(value) !== reviewNumbers(key)) ||
            preserved.some(token => !value.includes(token)))
          throw Error(name + ":" + (line+1) + " changed scientific tokens or missing translation: " + locales[i]);
      });
      reviewedKeys.add(key);
    }
    entries.set(key, values);
  }
}
const zhFiles = ["zh-overrides.json","zh-model-settings.json","zh-interpretation.json","zh-runtime.json",
  "zh-folded-workflows.json","zh-folded-spatial.json","zh-folded-output.json","zh-folded-recovery.json","zh-folded-labels.json"];
const zh = Object.assign({}, ...zhFiles.map(name =>
  JSON.parse(fs.readFileSync(path.join(src,name),"utf8"))));
const recipes = JSON.parse(fs.readFileSync(path.join(src,"recipes.json"),"utf8"));
const tableHeaders = JSON.parse(fs.readFileSync(path.join(src,"table-headers.json"),"utf8"));
const identifiers = JSON.parse(fs.readFileSync(path.join(www,"studio-identifiers.json"),"utf8"));
const benchmarkResults = JSON.parse(fs.readFileSync(path.join(www,"studio-benchmark-results.json"),"utf8"));
for (const [field, prefixes] of Object.entries(benchmarkResults.prefixLabels ?? {}))
  for (const [prefix, {label, argument}] of Object.entries(prefixes)) {
    if (!prefix || !entries.has(label) || !/^[A-Za-z][A-Za-z0-9_]*$/u.test(argument) ||
        (label.match(/\{\w+\}/gu) ?? []).join("") !== "{" + argument + "}")
      throw Error(field + ":" + prefix + " has no valid benchmark label template");
  }
for (const field of benchmarkResults.categoricalFilters)
  if (!Object.hasOwn(benchmarkResults.values, field)) throw Error("No benchmark category map for " + field);
for (const [field, label] of [...Object.entries(benchmarkResults.headers),
  ...Object.entries(benchmarkResults.values).flatMap(([column, values]) =>
    Object.entries(values).map(([code, label]) => [column + ":" + code, label]))]) {
  if (!entries.has(label)) throw Error(field + ": no reviewed benchmark label for " + label);
}
const statisticalChoices = JSON.parse(fs.readFileSync(path.join(www,"studio-statistical-choices.json"),"utf8"));
for (const [control, choices] of Object.entries(statisticalChoices))
  for (const term of Object.values(choices))
    if (!entries.has(term)) throw Error(control + ": no reviewed translation for " + term);
const previewRoles = JSON.parse(fs.readFileSync(path.join(www,"studio-file-preview-roles.json"),"utf8"));
const previewIds = new Set();
for (const [engine, inputs] of Object.entries(previewRoles)) {
  if (!identifiers.packages.includes(engine)) throw Error("Unknown file preview engine: " + engine);
  for (const [id, value] of Object.entries(inputs)) {
    if (previewIds.has(id) || !Array.isArray(value) || value.length !== 2 ||
        typeof value[0] !== "string" || !entries.has(value[1]))
      throw Error("Invalid or untranslated file preview role: " + id);
    previewIds.add(id);
  }
}
const packageToken = new RegExp("\\b(?:" + [...identifiers.packages].sort((a,b)=>b.length-a.length).join("|") + ")\\b", "g");
const { references, concepts } = JSON.parse(fs.readFileSync(path.join(src,"term-concepts.json"),"utf8"));
for (const [id, item] of Object.entries(concepts)) {
  if (!entries.has(item.key) || !references[item.reference] || !item.context)
    throw Error("Incomplete terminology concept: " + id);
  item.labels = { en: item.key };
}
const outputs = [];
for (const [i, locale] of locales.entries()) {
  const file = path.join(www, "studio-locale-"+locale+".json");
  const raw = fs.readFileSync(file,"utf8");
  const pack = JSON.parse(raw.replace(/^\uFEFF/,""));
  for (const [key, values] of entries) pack[key] = values[i];
  // Engine Guide uses complete sentences with a heading prefix. The
  // capabilities table already has a column heading, so reuse the body.
  for (const [key, values] of entries) {
    const source = /^(?:Inputs|Outputs): (.+)$/.exec(key);
    if (!source) continue;
    const translated = /^[^:：]+[:：]\s*(.+)$/u.exec(values[i]);
    if (!translated) throw Error(locale + ": missing engine guide prefix in " + key);
    pack[source[1]] = translated[1];
  }
  for (const [source, parts] of Object.entries(recipes)) {
    pack[source] = parts.map(part => {
      if (part.startsWith("=")) return part.slice(1);
      if (!entries.has(part)) throw Error("No verified component: "+part);
      return entries.get(part)[i];
    }).join("");
  }
  if (locale === "zh-CN") Object.assign(pack, zh);
  // An exact, reviewed translation takes precedence over a composed label.
  for (const key of reviewedKeys) pack[key] = entries.get(key)[i];
  // The reviewed Project vocabulary supersedes older Chinese wording.
  for (const term of ["Zero-heavy abundance or median-zero response matrix", "Proportions strictly between 0 and 1", "Response structure", "Mixed response types", "Many zeros are not, by themselves, evidence of zero inflation."])
    pack[term] = entries.get(term)[i];
  // The module label and its accessible numeric label must agree.
  for (const [key, label] of Object.entries({
    "env alpha": "Environmental predictors",
    "spatial alpha": "Spatial settings",
    "biotic alpha": "Species associations"
  })) {
    if (!pack[label]) continue;
    pack[key] = pack[label] + " · alpha";
    pack[key + " value"] = pack[key] + " · " + pack.Value;
  }
  for (const [key, label] of Object.entries(tableHeaders))
    if (pack[label]) pack["table:" + key] = pack[label];
  if (pack.Running) pack["status:running"] = pack.Running;
  if (pack.Waiting) pack["status:ready"] = pack.Waiting;
  // The metadata table describes the same choices as the Project form.
  const metadata = {
    "response structure":"Response structure", "response family":"Response family",
    "has traits":"Species traits available", "has spatial":"Spatial coordinates available",
    "has phylogeny":"Tree or taxonomy available", "need prediction":"New-site prediction needed",
    "many zeros":"Many zero observations", "has integrated sources":"Multiple aligned survey sources available",
    "single response type":"One response type", "mixed response types":"Mixed response types",
    "detection-nondetection occupancy surveys":"Repeated detection/non-detection surveys",
    "composition data":"Composition", "unknown":"Not specified"
  };
  for (const [key, label] of Object.entries(metadata)) if (pack[label]) pack[key]=pack[label];
  for (const key of Object.keys(pack)) {
    const limit=/^(Min|Max) ([-\d.,]+)$/.exec(key);
    if (limit && pack[limit[1]]) pack[key]=pack[limit[1]]+" "+limit[2];
    if (/^updater\$\w+$/.test(key)) pack[key]=key;
    if (identifiers.packages.includes(key) || identifiers.aliases.includes(key) ||
        (identifiers.symbols.includes(key) && !pack[key].startsWith(key))) {
      delete pack[key];
      continue;
    }
    const required = key.match(packageToken) ?? [];
    // Inflected languages may attach a case suffix (for example JAGSin).
    for (const name of required) if (!pack[key].includes(name))
      throw Error(locale + ": protected identifier " + name + " is missing in " + key);
  }
  for (const [id, item] of Object.entries(concepts)) {
    if (!pack[item.key]) throw Error("Missing terminology for " + locale + ": " + id);
    item.labels[locale] = pack[item.key];
  }
  const output = JSON.stringify(Object.fromEntries(Object.entries(pack).sort(([a],[b]) => a < b ? -1 : a > b ? 1 : 0)), null, 2)+"\n";
  if(process.argv.includes("--check")) { if(raw!==output) throw Error("Rebuild "+file); }
  else outputs.push([file, output]);
}
const termbase = path.join(src,"termbase.json");
const terms = JSON.stringify({ coverage:"partial", references, concepts }, null, 2)+"\n";
if (process.argv.includes("--check")) {
  if (!fs.existsSync(termbase) || fs.readFileSync(termbase,"utf8") !== terms)
    throw Error("Rebuild " + termbase);
} else outputs.push([termbase, terms]);
for (const [file, output] of outputs) fs.writeFileSync(file, output);
console.log("Built/checked "+locales.length+" packs; "+entries.size+" shared messages, "+Object.keys(recipes).length+" composed messages, "+Object.keys(zh).length+" additional Chinese messages.");
