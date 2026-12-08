"use strict";

const fs = require("node:fs");
const path = require("node:path");

const [inventoryPath, outputPath] = process.argv.slice(2);
if (!inventoryPath || !outputPath) {
  throw new Error("Usage: node tests/localization_dynamic_source_coverage.cjs INVENTORY_JSON REPORT_JSON");
}

const repo = path.join(__dirname, "..");
const sources = JSON.parse(fs.readFileSync(inventoryPath, "utf8"));
if (!Array.isArray(sources) || sources.some(value => typeof value !== "string")) {
  throw new Error("Inventory must be an array of English source strings");
}

const locales = ["zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const results = {};
for (const locale of locales) {
  const pack = JSON.parse(fs.readFileSync(path.join(repo, "www", `studio-locale-${locale}.json`), "utf8"));
  const missing = sources.filter(source => !Object.hasOwn(pack, source));
  const unchanged = sources.filter(source => Object.hasOwn(pack, source) && pack[source] === source);
  results[locale] = { missing, unchanged };
}

const report = {
  scope: "Static R server/project message literals only; conditional runtime strings and scientific quality need separate review.",
  sourceCount: sources.length,
  locales: results,
};
fs.writeFileSync(outputPath, JSON.stringify(report, null, 2) + "\n");
console.log(JSON.stringify(Object.fromEntries(locales.map(locale => [locale, {
  missing: results[locale].missing.length,
  unchanged: results[locale].unchanged.length,
}]))));
if (process.env.JSDM_STRICT_DYNAMIC_SOURCE === "1" &&
    locales.some(locale => results[locale].missing.length || results[locale].unchanged.length)) {
  process.exitCode = 1;
}
