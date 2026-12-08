(function () {
  "use strict";

  const scriptUrl = new URL(document.currentScript.src);
  // Studio owns language switching; prevent browser translation from rewriting
  // model identifiers (or translating the already-localized UI a second time).
  document.documentElement.translate = false;
  document.documentElement.classList.add("notranslate");
  const identifiers = JSON.parse(document.getElementById("studio-identifiers")?.textContent ?? "{}");
  const statisticalChoices = JSON.parse(document.getElementById("studio-statistical-choices")?.textContent ?? "{}");
  const packageNames = new Set([...(identifiers.packages ?? []), ...(identifiers.aliases ?? [])]);
  const symbols = new Set(identifiers.symbols ?? []);
  const roots = ".navbar, .tab-content > .tab-pane, #studio-settings, #studio-toolbar, .modal, .shiny-notification, .shiny-progress, .dropdown-menu[role=listbox]";
  const protectedContent = ":not(html)[translate=no], [data-studio-no-i18n]";
  const protectedUI = "script, style, svg, " + protectedContent + ", pre, code, textarea, samp, kbd, .logbox, .shiny-output-error, .shiny-text-output, .selectize-control";
  const excluded = protectedUI + ", select";
  const textAttrs = ["title", "aria-label", "placeholder", "data-title"];
  const nativeKeys = [
    "File", "Project", "Open example files", "Open results folder", "Open separate browser session", "Exit",
    "Analysis", "Engine Guide", "Model workflows", "Universal Benchmark", "Compare Models",
    "View", "Home", "Reload workspace...", "Zoom in", "Zoom out", "Reset zoom", "Settings", "Help",
    "Manuals and examples", "Open startup log", "Check for updates...", "Release notes", "Send feedback...",
    "About JSDM Studio"
  ];
  const extraKeys = [
    "+2 detection data", "+6 objective", "direct objective", "alternative objective", "response match",
    "spatial input", "new-site prediction", "detection data", "traits", "phylogeny", "Choose", "pts",
    "Preferences could not be saved. Changes apply to this session only.",
    "The language file could not be loaded. The previous language is still active.",
    "Toggle navigation", "Open workflow", "Close", "Browse...", "No file selected"
  ];
  const defaults = { locale: "en", textSize: "standard", inlineHelp: "translated" };
  const cache = new Map([["en", Object.create(null)]]);
  const originals = new WeakMap();
  const originalAttrs = new WeakMap();
  const originalOptions = new WeakMap();
  const finishingUploads = new WeakSet();
  let options, ui, prefs = { ...defaults }, messages = cache.get("en");
  let pending = prefs;
  let revision = 0, request = 0, userChanged = false, queued = false;
  const tidy = (text) => String(text).replace(/\s+/gu, " ").trim();
  const lookup = (text) => Object.hasOwn(messages, text) ? messages[text] : text;
  const template = (key, fields) => lookup(key).replace(/\{(\w+)\}/g, (token, name) => fields[name] ?? token);

  function formattedLabel(text) {
    // Keep the invariant portion of compound labels and translate only the UI phrase.
    if (!text) return text;
    const upload = /^Upload (Hmsc-HPC|Hmsc|jSDM|GJAM|spOccupancy|sjSDM|boral) files in step 1, then preview them here before checking or fitting\.$/.exec(text);
    if (upload) return template("Upload {engine} files in step 1, then preview them here before checking or fitting.",{engine:upload[1]});
    const sort = /^(.+): activate to sort column (ascending|descending)$/.exec(text);
    if (sort) return lookup(sort[1]) + ": " + lookup("Activate to sort " + sort[2]);
    const check = /^(Hmsc-HPC|Hmsc|jSDM|GJAM|spOccupancy|sjSDM|boral) data have not been checked yet\.$/.exec(text);
    if (check) return template("{engine} data have not been checked yet.", {engine:check[1]});
    const preview = /^No (Hmsc-HPC|Hmsc|jSDM|GJAM|spOccupancy|sjSDM|boral) uploaded file selected\.$/.exec(text);
    if (preview) return template("No {engine} uploaded file selected.", {engine:preview[1]});
    if (/^\+\d+ /.test(text)) {
      return text.split("; ").map((part) => {
        const score = /^(\+\d+ )(.+)$/.exec(part);
        return score ? score[1] + lookup(score[2]) : part;
      }).join("; ");
    }
    const compact = /^(.*?)(\d+) pts(\)?)$/.exec(text);
    if (compact) return compact[1] + template("{n} pts", { n: compact[2] }) + compact[3];
    const paging = /^Showing ([\d,.\s]+) to ([\d,.\s]+) of ([\d,.\s]+) entries$/.exec(text);
    if (paging) return template("Showing {first} to {last} of {total} entries", { first: paging[1], last: paging[2], total: paging[3] });
    const filtered = /^\(filtered from ([\d,.\s]+) total entries\)$/.exec(text);
    if (filtered) return template("(filtered from {total} total entries)", { total: filtered[1] });
    const model = /^Choose ((?:int|svc|lfMs|spMs|ms|sp)?PGOcc)$/.exec(text);
    if (model) return template("Choose {model}", { model: model[1] });
    const limit = /^(Min|Max) ([-\d.,]+)$/.exec(text);
    if (limit) return lookup(limit[1]) + " " + limit[2];
    const heading = /^(\d+\. )(.+)$/.exec(text);
    if (heading) {
      const label = lookup(heading[2]);
      return heading[1] + (label === heading[2] ? formattedLabel(heading[2]) : label);
    }
    const engineLabel = /^(Hmsc-HPC|HMSC|Hmsc|jSDM|GJAM|spOccupancy|sjSDM|boral) (.+)$/.exec(text);
    if (engineLabel) {
      const suffix = engineLabel[2];
      const label = messages[suffix] ?? messages[suffix[0].toUpperCase() + suffix.slice(1)];
      if (label) return engineLabel[1] + " · " + label;
    }
    const command = /^(Check|Run|Download) (HMSC|Hmsc|Hmsc-HPC|jSDM|GJAM|spOccupancy|sjSDM|boral) (data|workflow|ZIP)$/.exec(text);
    if (command) {
      const phrase = command[1] + " " + command[3];
      if (messages[phrase]) return messages[phrase] + " · " + command[2];
    }
    const file = /^([A-Za-z_0-9.]+\.(?:csv|nwk|yml))\s*-\s*(.+)$/.exec(text);
    if (file && messages[file[2]]) return file[1] + " · " + messages[file[2]];
    return text;
  }

  function translation(text, originalEnglish = false) {
    if (originalEnglish || prefs.locale === "en") return text;
    const key = tidy(text);
    if (packageNames.has(key) || /^updater\$\w+$/.test(key)) return text;
    if (symbols.has(key) && !lookup(key).startsWith(key)) return text;
    if (/^(Min|Max) [-\d.,]+$/.test(key)) return formattedLabel(key);
    const result = lookup(key);
    const rendered = Object.hasOwn(messages, key) ? result : formattedLabel(key);
    if (rendered === key) return text;
    return text.match(/^\s*/u)[0] + rendered + text.match(/\s*$/u)[0];
  }

  function translatableRoots() {
    // The toolbar lives in the navbar when JavaScript is enabled.
    return Array.from(document.querySelectorAll(roots))
      .filter((node) => !node.parentElement?.closest(roots));
  }

  function staticSelect(select) {
    return !select.closest("table, " + protectedUI) &&
      !/(?:_file_preview_choice|^univ_builtin_case|(?:_col(?:umn)?s?|_ids?|_fields?)$)/i.test(select.id) &&
      !select.matches(".language-select, #studio-language, #studio-settings-language");
  }

  function staticChoice(select, key) {
    // These choices are the user's CSV headers, even when a header looks like a UI label.
    return !/^hmsc_group_col_\d+$/.test(select.id) || key === "";
  }

  function owned(el) {
    if (!el) return false;
    if (el.id === "hmsc_log") return !el.closest(protectedContent);
    if (el.matches("pre.shiny-text-output") && !el.closest(protectedContent) &&
      (statusOutput.test(el.id) || el.hasAttribute("data-studio-check-output"))) return true;
    // DT owns translated data, headers and widget controls. The one exception
    // is DT's column-search placeholder, which isn't a DataTables language key.
    if (el.closest(".datatables")) return el.matches(".dataTables_scrollHead input[placeholder], thead input[placeholder]") &&
      !el.closest(protectedContent);
    if (el.closest(excluded)) return false;
    return !el.closest("table");
  }

  const statusOutput = /^(?:(?:hmsc|hmschpc|jsdm|gjam|spocc|sjsdm|boral)_(?:run_summary|check_messages)|compare_notes)$/;
  function displayOutput(source, id) {
    if (prefs.locale === "en" && !/^hmsc_(?:check_messages|run_summary)$/.test(id)) return source;
    if (!id.endsWith("_run_summary")) return source.split("\n").map(line => displayCheck(line)).join("\n");
    return source.split("\n").map(line => {
      const m = /^(Status|Output folder|ZIP|Result mode|Benchmark data|Master folder|Master ZIP): (.*)$/.exec(line);
      if (!m) return displayCheck(line);
      const text = m[1] === "Status" ? messages["status:" + m[2]] ?? lookup(m[2]) :
        m[1] === "Result mode" ? messages["mode:" + m[2]] ?? lookup(m[2]) :
        m[2] === "None yet" ? lookup(m[2]) : m[2];
      return lookup(m[1]) + ": " + text;
    }).join("\n");
  }

  const engineInCheck = "(?<engine>HMSC|Hmsc|Hmsc-HPC|jSDM|GJAM|spOccupancy|sjSDM|boral)";
  const checkRules = [
    [/^Binomial trial\.size for '(?<response>.+)' must be a positive integer\.$/u,
      "Binomial trial.size for '{response}' must be a positive integer."],
    [/^Binomial responses for '(?<response>.+)' must be integer counts from 0 to trial\.size=(?<trials>\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)\.$/u,
      "Binomial responses for '{response}' must be integer counts from 0 to trial.size={trials}."],
    [/^(?<matrix>[\w .-]+) contains non-numeric response values that cannot be converted\.$/u,
      "{matrix} contains response values that cannot be converted to numbers."],
    [new RegExp("^"+engineInCheck+" response matrix contains non-finite values\\.$","u"),
      "The {engine} response matrix contains non-finite values."],
    [new RegExp("^"+engineInCheck+" binary/probit/binomial responses must be 0/1/NA\\.$","u"),
      "Binary responses for {engine} must be 0 or 1. Use NA for missing values."],
    [new RegExp("^"+engineInCheck+" count responses must be non-negative\\.$","u"),
      "Counts for {engine} cannot be negative."],
    [new RegExp("^"+engineInCheck+" count responses must be integer-valued\\.$","u"),
      "Counts for {engine} must be integers."],
    [new RegExp("^"+engineInCheck+" gaussian/normal responses contain NA; check whether the engine can handle missing responses\\.$","u"),
      "Normal responses for {engine} contain NA. Check whether the selected workflow supports missing responses."],
    [/^Y and XData row counts must match\. Y rows=(?<yrows>\d+), XData rows=(?<xrows>\d+)\.$/u,
      "Y and XData must have the same number of rows. Y: {yrows}; XData: {xrows}."],
    [/^Y and XData row numbers differ: Y=(?<yrows>\d+), XData=(?<xrows>\d+)\.$/u,
      "Y and XData must have the same number of rows. Y: {yrows}; XData: {xrows}."],
    [/^typeNames length must be 1 or equal to number of Y columns\. Current length=(?<types>\d+), Y columns=(?<columns>\d+)\.$/u,
      "Supply one typeNames code or one per Y column. Codes supplied: {types}; Y columns: {columns}."],
    [/^Invalid GJAM typeNames: (?<invalid>.+)\. Allowed: (?<allowed>PA, CON, CA, DA, FC, CC, OC, CAT)$/u,
      "Invalid GJAM typeNames codes: {invalid}. Allowed codes: {allowed}"],
    [/^random column '(?<column>.+)' is not present in XData\.$/u,
      "The grouping column selected in random is not in XData: {column}."],
    [/^GJAM cannot use random-effect grouping column '(?<column>.+)' because its name contains _ or -\. Use a compatible name such as grp in XData\.csv and update random\.$/u,
      "GJAM cannot use random-effect grouping column '{column}' because its name contains _ or -. Use a compatible name such as grp in XData.csv and update random."],
    [/^notStandard contains columns not found in XData: (?<columns>.+)$/u,
      "Columns named in notStandard are missing from XData: {columns}."],
    [/^GJAM formula variables missing from data: (?<columns>.+)$/u,
      "Predictors in the GJAM formula are missing from XData: {columns}."],
    [/^(?<parameter>FCgroups|CCgroups) must have one integer value per Y column\.$/u,
      "{parameter} must contain one integer group ID per Y column."],
    [/^(?<type>FC|CC) response columns need positive (?<parameter>FCgroups|CCgroups) values\.$/u,
      "Assign positive group IDs in {parameter} to the {type} response columns."],
    [/^(?<file>[\w.]+\.csv) has the right IDs in a different order\. Reorder it to match the response rows\.$/u,
      "{file} contains the same row IDs in a different order. Reorder its rows to match the response matrix."],
    [/^(?<file>[\w.]+\.csv) row IDs do not match the response row IDs\.$/u,
      "The row IDs in {file} do not match those in the response matrix."],
    [/^XFormula is not a valid R formula: (?<formula>.+)$/u,
      "XFormula is not a valid R formula: {formula}"],
    [/^XFormula variables missing from XData\.csv: (?<variables>.+)$/u,
      "Variables in XFormula are missing from XData.csv: {variables}"],
    [/^Numeric XData predictors for HMSC: (?<variables>.+)$/u,
      "Numeric predictors in Hmsc XData: {variables}"],
    [/^Categorical XData predictors for HMSC: (?<variables>.+)$/u,
      "Categorical predictors in Hmsc XData: {variables}"],
    [/^Character predictors detected in XData\.csv\. Numeric-looking columns will be converted to numeric; categorical columns will be converted to factors before HMSC fitting: (?<variables>.+)$/u,
      "Text columns in XData.csv become numeric if all nonmissing values can be parsed as numbers; otherwise they become factors: {variables}"],
    [/^Grouping levels: (?<columns>.+)$/u, "Grouping levels: {columns}"],
    [/^(?<file>[\w.]+\.csv) is missing grouping column '(?<column>.+)'\.$/u,
      "{file} is missing grouping column {column}."],
    [/^(?<file>[\w.]+\.csv) has missing group IDs in '(?<column>.+)'\.$/u,
      "{file} has missing group IDs in column {column}."],
    [/^Grouping column '(?<column>.+)' needs at least two distinct units\.$/u,
      "Grouping column {column} needs at least two distinct IDs."],
    [/^(?<file>[\w.]+\.csv) IDs do not match the response or prediction IDs\.$/u,
      "The IDs in {file} do not match the response or prediction IDs."],
    [/^(?<file>[\w.]+\.csv) must have one row per response or prediction row\.$/u,
      "{file} must have one row per response or prediction row."],
    [/^(?<file>[\w.]+\.csv) rows must match (?<reference>Y|newdata\.csv) rows\.$/u,
      "{file} must have the same number of rows as {reference}."],
    [/^Random effect mode 'sample' requires studyDesign\.csv\.$/u, "Grouping mode sample requires studyDesign.csv."],
    [/^All studyDesign\.csv columns will be converted to factors before HMSC fitting, as required by Hmsc\.$/u,
      "Before fitting Hmsc, columns in studyDesign.csv are converted to factors."],
    [/^Sample random level will use grouping column '(?<column>.+)'\.$/u, "The primary grouping column is {column}."],
    [/^Grouping column '(?<column>.+)' is not in studyDesign\.csv\. Available: (?<columns>.*)$/u,
      "The primary grouping column {column} is missing from studyDesign.csv. Available columns: {columns}."],
    [/^HMSC newdata prediction with Sample\/grouping random level requires prediction_studyDesign\.csv\.$/u,
      "Prediction with a grouping random effect requires prediction_studyDesign.csv."],
    [/^HMSC newdata\.csv will be used for out-of-sample prediction: (?<rows>\d+) prediction rows\.$/u,
      "Prediction uses {rows} rows from newdata.csv."],
    [/^HMSC newdata predictors matched to training XData columns: (?<columns>.+)$/u,
      "Prediction columns matched to training XData: {columns}"],
    [/^Spatial random level '(?<mode>spatial_\w+)' requires coordinates\.csv\.$/u,
      "Spatial mode {mode} requires coordinates.csv."],
    [/^HMSC newdata prediction with spatial random level '(?<mode>spatial_\w+)' requires newcoords\.csv\.$/u,
      "Prediction in spatial mode {mode} requires newcoords.csv."],
    [/^Coordinate columns auto-detected as first numeric columns: (?<x>.+?), (?<y>.+)\.$/u,
      "Using the first two numeric columns as coordinates: {x}, {y}."],
    [/^Coordinate columns auto-detected as (?<x>.+?), (?<y>.+)\.$/u,
      "Detected coordinate columns: {x}, {y}."],
    [/^Coordinate columns were not found\. Requested (?<x>.*?), (?<y>.*?); available columns: (?<columns>.*)\.$/u,
      "Coordinate columns not found. Requested: {x}, {y}. Available: {columns}."],
    [/^Spatial coordinate columns must be numeric and finite\.$/u, "Coordinate values must be numeric and finite."],
    [/^Spatial coordinate rows contain exact duplicates\. Remove duplicate coordinates or aggregate duplicated sites before fitting a spatial HMSC random level\.$/u,
      "Some rows have identical coordinates. For a spatial random level, provide one coordinate pair per spatial unit."],
    [/^Use TrData \/ traits is enabled, but TrData\.csv is missing\.$/u,
      "Species traits are enabled, but TrData.csv is missing."],
    [/^TrData rows must match Y columns\/species\. TrData rows=(?<rows>\d+), Y columns=(?<species>\d+)\.$/u,
      "TrData needs one row per species column in Y. TrData rows: {rows}; Y columns: {species}."],
    [/^Trait row IDs do not match the species columns of Y\.$/u,
      "Trait row IDs do not match the species columns of Y."],
    [/^TrData row names must match Y species column names exactly\. Missing in TrData: (?<missing>.*?); extra in TrData: (?<extra>.*)\.$/u,
      "Species IDs must match exactly. Missing from TrData: {missing}. Extra in TrData: {extra}."],
    [/^Reorder the trait rows to match the species columns of Y\.$/u,
      "Reorder the trait rows to match the species columns of Y."],
    [/^TrData row order must match Y species column order\. Reorder TrData rows before fitting so trait-mediated Gamma estimates map to the correct species\.$/u,
      "Align TrData rows with the species columns of Y so Gamma estimates refer to the correct species."],
    [/^TrData row names exactly match Y species column names\.$/u, "Species IDs in TrData match the columns of Y in order."],
    [/^Categorical TrData variables for HMSC: (?<columns>.+)$/u, "Categorical traits in TrData: {columns}"],
    [/^TrFormula is not a valid R formula: (?<formula>.+)$/u, "TrFormula is not a valid R formula: {formula}"],
    [/^TrFormula variables missing from TrData\.csv: (?<columns>.+)$/u, "Variables in TrFormula are missing from TrData.csv: {columns}"],
    [/^Phylogeny is enabled\. Make sure species names in the tree\/matrix match Y column names exactly\.$/u,
      "Phylogeny is enabled. Include every species named in Y in the tree or taxonomy table."],
    [/^Use phylogeny\/taxonomy is enabled, but no Newick tree or taxonomy rank table was found\.$/u,
      "No Newick tree or taxonomic rank table was found for the enabled phylogeny setting."],
    [/^Phylogeny tree is missing species: (?<species>.+)$/u, "The phylogenetic tree is missing species: {species}"],
    [/^Taxonomy file is missing species: (?<species>.+)$/u, "The taxonomy table is missing species: {species}"],
    [/^newdata\.csv has no rows\. Remove it or provide at least one prediction site\.$/u,
      "newdata.csv has no rows. Provide data for at least one prediction site or remove the file."],
    [/^newdata\.csv was uploaded but XData\.csv is missing; HMSC prediction needs the training XData schema\.$/u,
      "Upload XData.csv to check newdata.csv against the training predictors."],
    [/^HMSC XFormula is invalid, so newdata cannot be checked for prediction\.$/u, "Correct XFormula before checking newdata.csv."],
    [/^HMSC newdata\.csv is missing predictor column\(s\) required by XFormula: (?<columns>.+)$/u,
      "newdata.csv is missing columns required by XFormula: {columns}"],
    [/^HMSC newdata\.csv column '(?<column>.+?)' has unseen categorical level\(s\): (?<levels>.+)\. Use the same factor levels as XData\.csv\.$/u,
      "Column {column} in newdata.csv contains levels not seen in XData.csv: {levels}. Use the same factor levels as XData.csv."],
    [/^HMSC newdata\.csv contains NA after type conversion; Hmsc::predict\(\) does not allow NA in XData\.$/u,
      "newdata.csv contains NA after type conversion. Resolve the missing predictor values before running Hmsc::predict()."],
    [/^(?<file>prediction_studyDesign\.csv|newcoords\.csv) was uploaded but newdata\.csv is missing; it will be ignored\.$/u,
      "{file} will be ignored because newdata.csv is missing."],
    [/^GPP spatial mode will use sKnot_file if present; otherwise it will generate knots with Hmsc::constructKnots\(\)\.$/u,
      "GPP uses valid knot locations from sKnot_file when available; otherwise it attempts to generate them with Hmsc::constructKnots()."],
    [/^MCMC settings invalid: samples >= 1, transient >= 0, thin >= 1, nChains >= 1, nParallel >= 1 are required\.$/u,
      "Invalid MCMC settings: samples >= 1, transient >= 0, thin >= 1, nChains >= 1 and nParallel >= 1 are required."],
    [/^nParallel is larger than nChains\. It will not speed up beyond the number of chains\.$/u,
      "nParallel exceeds nChains. Parallel execution cannot use more processes than there are chains."],
    [/^Random-level latent factor prior must satisfy 0 <= nfMin <= nfMax\.$/u,
      "The latent-factor prior must satisfy 0 <= nfMin <= nfMax and nfMax >= 1."],
    [/^Cross-validation nfolds < 2\. Cross-validation outputs should be skipped or set nfolds >= 2\.$/u,
      "Cross-validation requires at least 2 folds. Set nfolds >= 2 or omit cross-validation outputs."]
  ];

  function displayCheck(line) {
    const coordinatePrefix = "newcoords.csv: ";
    return line.startsWith(coordinatePrefix) ?
      coordinatePrefix + displayCheckBody(line.slice(coordinatePrefix.length)) : displayCheckBody(line);
  }

  function displayCheckBody(line) {
    for (const [pattern,key] of checkRules) {
      const found = pattern.exec(line);
      if (found) return template(key,found.groups);
    }
    const file = /^([A-Za-z_]+\.csv) is required(?: and could not be read)?\.(?: (.+))?$/.exec(line);
    if (file) {
      const explanations = {
        "Rows must be sampling units/sites and columns must be species or response variables.": "Rows represent sites or samples; columns represent species or response variables.",
        "Rows should be sites/samples and columns should be species/responses.": "Rows represent sites or samples; columns represent species or response variables.",
        "Rows must match Y rows and columns are environmental predictors.": "Rows must match Y; columns represent environmental predictors."
      };
      const body = explanations[file[2]];
      if (!file[2] || body) {
        const key = line.includes("could not be read") ? "Required file could not be read: {file}." : "Required file: {file}.";
        return template(key,{file:file[1]}) + (body ? " " + lookup(body) : "");
      }
    }
    const conditions = {
      "nf must be >= 1.": "nf >= 1",
      "nfMin <= nf <= nfMax must hold.": "nfMin <= nf <= nfMax",
      "hmcleapfrog must be >= 1 and hmcthin must be >= 0.": "hmcleapfrog >= 1; hmcthin >= 0"
    };
    return Object.hasOwn(conditions,line) ? template("Required condition: {expression}.",{expression:conditions[line]}) : translation(line);
  }

  const hmscLogMessages = {
    "Starting real HMSC S1-S7 results workflow.": "Starting Hmsc analysis",
    "Stopped: Hmsc data check failed. Creating diagnostic ZIP.": "Hmsc validation failed. Preparing a diagnostic ZIP.",
    "Hmsc data check completed.": "Hmsc data check completed.",
    "HMSC S1: defining model": "S1: Defining models",
    "HMSC S2: fitting model": "S2: Fitting models",
    "HMSC S3: convergence diagnostics": "S3: Checking convergence",
    "HMSC S4: computing model fit": "S4: Calculating fit metrics",
    "HMSC S5: plotting model fit": "S5: Plotting fit metrics",
    "HMSC S6: parameter estimates": "S6: Summarizing parameters",
    "HMSC S7: predictions": "S7: Predicting responses"
  };
  function displayHmscLog(source) {
    return source.split("\n").map(line => {
      const timed = /^(\d{4}-\d\d-\d\d \d\d:\d\d:\d\d - )(.*)$/u.exec(line);
      if (!timed) return line;
      const [,time,message] = timed;
      if (Object.hasOwn(hmscLogMessages,message)) return time + lookup(hmscLogMessages[message]);
      const folder = /^Created output folder: (.+)$/u.exec(message);
      if (folder) return time + template("Created output folder: {path}",{path:folder[1]});
      const diagnostic = /^HMSC check failed; diagnostic ZIP created: (.+)$/u.exec(message);
      if (diagnostic) return time + template("Hmsc diagnostic ZIP created. Output folder: {path}",{path:diagnostic[1]});
      const result = /^(?:HMSC S1-S7 results workflow status|Hmsc workflow status): (\w+)(?: (.+))?$/u.exec(message);
      if (result) {
        const state = prefs.locale === "en" ? result[1] : messages["status:" + result[1]] ?? result[1];
        return time + template("Hmsc workflow status: {state}",{state}) +
          (result[2] ? "\n  " + lookup("Output folder") + ": " + result[2] : "");
      }
      const sampler = /^HMSC S2: sampleMcmc for model (.+)$/u.exec(message);
      if (sampler) return time + template("S2: Running sampleMcmc for model {model}",{model:sampler[1]});
      const error = /^HMSC S1-S7 (?:failed|error): (.+)$/u.exec(message);
      if (error) return time + template("Hmsc could not finish the analysis: {detail}",{detail:displayCheck(error[1])});
      return line;
    }).join("\n");
  }

  const uploadBar = ".shiny-file-input-progress .progress-bar";
  function displayUpload(bar, source) {
    const box = bar.closest(".shiny-file-input-progress");
    if (bar.classList.contains("progress-bar-danger")) {
      if (tidy(source) === "Maximum upload size exceeded") return lookup("Maximum upload size exceeded");
      return template("File upload failed: {detail}", {detail:source});
    }
    if (!box.classList.contains("active")) {
      finishingUploads.delete(box);
      return source === "Upload complete" ? lookup(source) : source;
    }
    // Until Shiny signals upload finalization, progress text can be a file name.
    return source === "Finishing upload" && finishingUploads.has(box) ? lookup(source) : source;
  }

  function scan(root, textNode, attribute, choice) {
    const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
      acceptNode(node) {
        return !tidy(node.data) || !owned(node.parentElement) ?
          NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT;
      }
    });
    for (let node = walker.nextNode(); node; node = walker.nextNode()) textNode(node);

    const selector = textAttrs.map((name) => `[${name}]`).join(",");
    for (const el of [root, ...root.querySelectorAll(selector)]) {
      if (!owned(el) || el.matches("input[type=file]")) continue;
      for (const name of textAttrs) if (el.hasAttribute(name)) attribute(el, name);
    }

    for (const select of root.matches("select") ? [root] : root.querySelectorAll("select")) {
      if (!staticSelect(select)) continue;
      const selectize = select.selectize;
      if (selectize) {
        // Selectize stores the empty Shiny option in settings, not in options.
        // Only the app-owned prompt is translated, never a study-data column.
        if (/^hmsc_group_col_\d+$/.test(select.id)) {
          const label = lookup("Choose a study-design column");
          if (selectize.settings.placeholder !== label) {
            selectize.settings.placeholder = label;
            selectize.updatePlaceholder();
          }
        }
        for (const [key, option] of Object.entries(selectize.options)) {
          if (staticChoice(select, key)) choice(option, selectize.settings.labelField, selectize, key, select.id);
        }
      } else if (!select.classList.contains("selectized") &&
          !document.querySelector(`script[data-for="${CSS.escape(select.id)}"]`)) {
        for (const option of select.options) if (option.hasAttribute("value") && staticChoice(select, option.value)) choice(option, "textContent", null, option.value, select.id);
      }
    }
  }

  function localize(targets = translatableRoots()) {
    for (const root of targets) scan(root, (node) => {
      let saved = originals.get(node);
      if (!saved || node.data !== saved.displayed) {
        saved = { source: node.data, displayed: node.data };
        originals.set(node, saved);
      }
      const englishHelp = prefs.inlineHelp === "english" && node.parentElement.closest(".param-help");
      const el = node.parentElement;
      const value = el.dataset.studioMessage ? template(el.dataset.studioMessage, JSON.parse(el.dataset.studioFields)) :
        el.id === "hmsc_log" ? displayHmscLog(saved.source) :
        el.matches(uploadBar) ? displayUpload(el,saved.source) :
        el.matches("pre.shiny-text-output") ? displayOutput(saved.source,el.id) : translation(saved.source,englishHelp);
      if (node.data !== value) node.data = value;
      saved.displayed = value;
    }, (el, name) => {
      let map = originalAttrs.get(el);
      if (!map) originalAttrs.set(el, map = new Map());
      const current = el.getAttribute(name);
      let saved = map.get(name);
      if (!saved || current !== saved.displayed) map.set(name, saved = { source: current, displayed: current });
      const label = name === "aria-label" && el.dataset.studioValueLabel;
      const value = label && prefs.locale !== "en" ?
        translation(label) + " · " + lookup("Value") : translation(saved.source);
      if (value !== current) el.setAttribute(name, value);
      saved.displayed = value;
    }, (option, field, selectize, key, selectId) => {
      if (typeof option[field] !== "string") return;
      const current = option[field];
      let saved = originalOptions.get(option);
      if (!saved || saved.displayed !== current) saved = { source: current, displayed: current };
      originalOptions.set(option, saved);
      const terms = statisticalChoices[selectId];
      const invariant = (identifiers.choiceCodes?.[selectId] ?? []).includes(key);
      const suffix = /\s/u.test(key) ? "" : " (" + key + ")";
      const label = terms && Object.hasOwn(terms, key) ?
        lookup(terms[key]) + suffix : invariant ? saved.source : translation(saved.source);
      saved.displayed = label;
      if (label === current) return;
      if (!selectize) {
        option[field] = label;
        return;
      }
      const next = { ...option, [field]: label };
      originalOptions.set(next, saved);
      selectize.updateOption(key, next);
      originalOptions.set(selectize.options[key], saved);
    });
  }

  const dirty = new Set();
  function queueLocalization(root) {
    dirty.add(root);
    if (queued) return;
    queued = true;
    requestAnimationFrame(() => {
      queued = false;
      const targets = [...dirty].filter(el => el.isConnected && ![...dirty].some(p => p !== el && p.contains(el)));
      dirty.clear();
      localize(targets);
    });
  }

  function mirror() {
    ui.language.value = prefs.locale;
    ui.dialogLanguage.value = prefs.locale;
    ui.size.value = prefs.textSize;
    ui.help.value = prefs.inlineHelp;
  }

  function status(message) {
    ui.status.textContent = message || "";
    if (message) localize([ui.status]);
  }

  function persist() {
    if (!window.Shiny?.shinyapp?.isConnected()) return;
    window.Shiny.setInputValue("studio_preference_change", { prefs, revision: ++revision }, { priority: "event" });
  }

  function publishLocale() {
    if (window.Shiny?.shinyapp?.isConnected())
      window.Shiny.setInputValue("studio_ui_locale", prefs.locale);
  }

  async function change(values, save) {
    const target = { ...pending, ...values };
    if (!options.has(target.locale)) return;
    pending = target;
    const currentRequest = ++request;
    try {
      if (!cache.has(target.locale)) {
        const url = new URL("studio-locale-" + target.locale + ".json", scriptUrl);
        url.search = scriptUrl.search;
        url.searchParams.set("catalog", "20261201");
        const response = await fetch(url, { cache: "no-cache" });
        if (!response.ok) throw new Error("Missing locale pack");
        const pack = await response.json();
        if (!pack || Array.isArray(pack) || typeof pack.Settings !== "string") throw new Error("Invalid locale pack");
        cache.set(target.locale, pack);
      }
    } catch {
      if (currentRequest !== request) return;
      pending = prefs;
      mirror();
      status("The language file could not be loaded. The previous language is still active.");
      return;
    }
    if (currentRequest !== request) return;
    messages = cache.get(target.locale);
    prefs = target;
    publishLocale();
    document.documentElement.lang = prefs.locale;
    document.documentElement.dir = prefs.locale === "ar" ? "rtl" : "ltr";
    document.documentElement.dataset.studioTextSize = prefs.textSize;
    document.documentElement.dataset.studioInlineHelp = prefs.inlineHelp;
    mirror();
    status("");
    localize();
    if (window.chrome?.webview?.postMessage) {
      window.chrome.webview.postMessage({
        type: "studio.locale", locale: prefs.locale,
        labels: Object.fromEntries(nativeKeys.map((key) => [key, lookup(key)]))
      });
    }
    if (save) persist();
  }

  function initialize() {
    const get = (id) => document.getElementById("studio-" + id);
    ui = {
      language: get("language"), dialogLanguage: get("settings-language"), settings: get("settings"),
      size: get("settings-size"), help: get("settings-help"), status: get("settings-status")
    };
    if (!ui.language || !ui.settings) return;
    options = new Set(Array.from(ui.language.options, (option) => option.value));

    const nav = document.querySelector(".navbar > .container-fluid");
    if (nav) {
      const marker = nav.querySelector(":scope > .navbar-collapse");
      nav.insertBefore(get("toolbar"), marker);
      nav.classList.add("studio-has-tools");
    }
    const use = (key, value) => {
      userChanged = true;
      change({ [key]: value }, true);
    };
    ui.language.addEventListener("change", () => use("locale", ui.language.value));
    ui.dialogLanguage.addEventListener("change", () => use("locale", ui.dialogLanguage.value));
    ui.size.addEventListener("change", () => use("textSize", ui.size.value));
    ui.help.addEventListener("change", () => use("inlineHelp", ui.help.value));
    get("open-settings").addEventListener("click", () => ui.settings.showModal());
    ui.settings.querySelectorAll("[data-studio-dismiss]").forEach((button) => {
      button.addEventListener("click", () => ui.settings.close());
    });
    get("reset-settings").addEventListener("click", () => {
      userChanged = true;
      change(defaults, true);
    });
    window.studioOpenSettings = () => {
      if (!ui.settings.open) ui.settings.showModal();
    };

    new MutationObserver((records) => {
      for (const { type, target, addedNodes, attributeName } of records) {
        const el = target.nodeType === Node.ELEMENT_NODE ? target : target.parentElement;
        if (!el) continue;
        if (el.closest(roots)) {
          if (type === "characterData" && target.data === originals.get(target)?.displayed) continue;
          if (type === "attributes" && el.getAttribute(attributeName) === originalAttrs.get(el)?.get(attributeName)?.displayed) continue;
          const select = el.closest("select");
          if (select && staticSelect(select)) queueLocalization(select);
          else if (owned(el) || el.closest(".datatables")) queueLocalization(el);
        } else if (type === "childList") {
          for (const node of addedNodes) {
            if (node.nodeType !== Node.ELEMENT_NODE) continue;
            if (node.matches(roots)) queueLocalization(node);
            else for (const child of node.querySelectorAll(roots)) queueLocalization(child);
          }
        }
      }
    }).observe(document.body, { childList: true, characterData: true, attributes: true, attributeFilter: textAttrs, subtree: true });

    const shiny = window.Shiny;
    const uploadContainer = el => el?.type === "file" ? document.getElementById(el.id + "_progress") : null;
    window.jQuery(document)
      .on("change.studio-upload", "input[type=file]", (event) => {
        const box = uploadContainer(event.target);
        if (box) finishingUploads.delete(box);
      })
      .on("shiny:inputchanged.studio-upload", (event) => {
        if (event.inputType !== "shiny.fileupload") return;
        const box = uploadContainer(event.el);
        if (box) finishingUploads.add(box);
      });
    shiny.addCustomMessageHandler("studio.preferences.load", (saved) => {
      if (userChanged) persist();
      else change(saved, false);
    });
    shiny.addCustomMessageHandler("studio.preferences.saved", (result) => {
      if (result.revision !== revision) return;
      status(result.ok ? "" : "Preferences could not be saved. Changes apply to this session only.");
    });
    const ask = () => {
      publishLocale();
      shiny.setInputValue("studio_preference_request", true, { priority: "event" });
    };
    window.jQuery(document).on("shiny:connected.studio-preferences", ask);
    if (shiny.shinyapp?.isConnected()) ask();
  }

  window.StudioLocalization = Object.freeze({
    inventory() {
      const strings = new Set([...nativeKeys, ...extraKeys]);
      const add = (text) => {
        const key = tidy(text);
        if (/[A-Za-z]{2}/.test(key)) strings.add(key);
      };
      for (const root of translatableRoots()) scan(root,
        (node) => add(node.parentElement.dataset.studioMessage ?? originals.get(node)?.source ?? node.data),
        (el, name) => add(originalAttrs.get(el)?.get(name)?.source ?? el.getAttribute(name)),
        (option, field) => add(originalOptions.get(option)?.source ?? option[field]));
      return Array.from(strings).sort();
    }
  });
  document.addEventListener("DOMContentLoaded", initialize);
})();
