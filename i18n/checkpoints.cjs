"use strict";

const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");

const [workspace, flag] = process.argv.slice(2);
if (!workspace || (flag && flag !== "--release-gate"))
  throw Error("Usage: node i18n/checkpoints.cjs WORKSPACE_ROOT [--release-gate]");
const progress = require("./review-progress.json");
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
assert.deepEqual(Object.keys(progress.localeAcceptance), locales);
assert.equal(progress.schemaVersion, 1);

function check(root, name, sha256) {
  const base = path.resolve(root);
  const resolved = path.resolve(base, name);
  const relative = path.relative(base, resolved);
  assert(!path.isAbsolute(relative) && relative !== ".." && !relative.startsWith(".." + path.sep), name);
  const bytes = fs.readFileSync(resolved);
  if (sha256) assert.equal(crypto.createHash("sha256").update(bytes).digest("hex"), sha256, name + " changed");
  return bytes;
}

const { evidenceDirectory, renderedAudit, renderedAuditSha256, reviewQueue, reviewQueueSha256 } = progress.baseline;
check(workspace, path.join(evidenceDirectory, renderedAudit), renderedAuditSha256);
check(workspace, path.join(evidenceDirectory, reviewQueue), reviewQueueSha256);
for (const x of progress.inventories ?? []) check(workspace, x.evidence, x.evidenceSha256);
const seen = new Set();
for (const b of progress.verifiedBatches) {
  assert(!seen.has(b.id), "Duplicate checkpoint: " + b.id);
  seen.add(b.id);
  const evidence = check(workspace, b.evidence, b.evidenceSha256);
  if (b.catalog) {
    check(path.join(__dirname,".."), b.catalog, b.catalogSha256);
    const report = JSON.parse(evidence);
    if (b.registry) {
      check(path.join(__dirname,".."), b.registry, b.registrySha256);
      assert.equal(report.registrySha256, b.registrySha256);
    }
    assert.equal(report.sha256, b.catalogSha256);
    assert.deepEqual(report.errors, []);
    assert.deepEqual(report.checked.map(row => row.locale), locales);
    assert(report.sourceMessages.length > 0);
    assert(report.checked.every(row => row.displayed === report.sourceMessages.length));
  }
}
assert(!seen.has(progress.currentBatch?.id), "Cannot resume a verified batch");
console.log("Checkpoint integrity verified. Next:", progress.currentBatch?.id ?? "no pending batch");
if (flag === "--release-gate") {
  const semanticTasks = Object.entries(progress.tasks).filter(([key]) =>
    !["rebuildAllPlatforms", "verifyInstallations", "deliver"].includes(key));
  const ready = progress.release.ready
    && semanticTasks.every(([, status]) => status === "verified")
    && Object.values(progress.localeAcceptance).every(status => status === "verified");
  if (!ready) {
    console.error("Localization release gate not met: " + progress.release.reason);
    process.exitCode = 1;
  }
}
