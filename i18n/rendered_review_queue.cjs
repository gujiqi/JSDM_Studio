"use strict";

const fs = require("node:fs");
const [report, output] = process.argv.slice(2);
if (!report || !output) throw Error("Usage: node i18n/rendered_review_queue.cjs rendered-audit.json review-queue.json");
const { folded, choices, reviewedChecks, failures, errors } = JSON.parse(fs.readFileSync(report, "utf8"));
const notes = new Map();
for (const [locale, pages] of Object.entries(folded)) {
  if (locale === "en") continue;
  for (const [page, sections] of Object.entries(pages)) {
    for (const [section, strings] of Object.entries(sections)) {
      for (const source of strings) {
        if (!notes.has(source)) notes.set(source, { source, words: source.split(/\s+/u).length, locations: [] });
        notes.get(source).locations.push({ locale, page, section });
      }
    }
  }
}
const entries = Array.from(notes.values());
const sort = values => values.sort((a,b) => b.locations.length - a.locations.length || a.source.localeCompare(b.source));
const longTextCandidates = sort(entries.filter(x => x.words >= 7));
const shortTextCandidates = sort(entries.filter(x => x.words < 7));
fs.writeFileSync(output, JSON.stringify({
  description: "Unchanged English candidates for review; technical identifiers may legitimately remain unchanged. This queue does not certify translation accuracy.",
  reviewedChecks, failures, errors, longTextCandidates, shortTextCandidates,
  unchangedOptionLabels: Object.fromEntries(Object.entries(choices).filter(([locale]) => locale !== "en"))
}, null, 2) + "\n");
console.log(longTextCandidates.length + " distinct long candidates, " + shortTextCandidates.length + " distinct short candidates; see per-locale positions.");
