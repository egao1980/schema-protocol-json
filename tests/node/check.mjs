// Node cross-check for schema-protocol-json.
//   node check.mjs           compare, exit 1 on a new or missing difference
//   node check.mjs --update  rewrite gold-hyperjump.json (keeps notes)
//
// 1. Suite: our results (fixtures/results/*.json, written by the Lisp tests)
//    vs @hyperjump/json-schema on every required + optional/ (non-format)
//    test. Differences must match gold-hyperjump.json. ajv agreement with
//    the suite is reported.
// 2. Emitted schemas (fixtures/emitted/*.json) must be valid against their
//    meta-schema in hyperjump and ajv.
// 3. OpenAPI documents (fixtures/openapi/*.json) must be valid OpenAPI 3.1
//    (hyperjump openapi-3-1 schema-base).
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { registerSchema, unregisterSchema, validate } from "@hyperjump/json-schema/draft-2020-12";
import "@hyperjump/json-schema/draft-2019-09";
import "@hyperjump/json-schema/draft-07";
import "@hyperjump/json-schema/draft-06";
import "@hyperjump/json-schema/draft-04";
import "@hyperjump/json-schema/openapi-3-1";
import Ajv from "ajv";
import Ajv2019 from "ajv/dist/2019.js";
import Ajv2020 from "ajv/dist/2020.js";
import AjvDraft04 from "ajv-draft-04";
import draft06Meta from "ajv/dist/refs/json-schema-draft-06.json" with { type: "json" };

const here = path.dirname(fileURLToPath(import.meta.url));
const suiteDir = path.join(here, "..", "suite", "validation", "tests");
const fixtures = path.join(here, "fixtures");
const goldPath = path.join(here, "gold-hyperjump.json");
const update = process.argv.includes("--update");

const drafts = [
  { name: "2020-12", version: 2020, dialect: "https://json-schema.org/draft/2020-12/schema" },
  { name: "2019-09", version: 2019, dialect: "https://json-schema.org/draft/2019-09/schema" },
  { name: "draft-07", version: 7, dialect: "http://json-schema.org/draft-07/schema" },
  { name: "draft-06", version: 6, dialect: "http://json-schema.org/draft-06/schema" },
  { name: "draft-04", version: 4, dialect: "http://json-schema.org/draft-04/schema" },
];

const makeAjv = (draft) => {
  const opts = { strict: false, validateFormats: false, allErrors: false };
  switch (draft.version) {
    case 2020: return new Ajv2020.default(opts);
    case 2019: return new Ajv2019.default(opts);
    case 7: return new Ajv.default(opts);
    case 6: { const a = new Ajv.default(opts); a.addMetaSchema(draft06Meta); return a; }
    case 4: return new AjvDraft04.default(opts);
  }
};

// Suite README pseudocode: constraints are a disjunction of ranges, smallest first.
const compatible = (compat, version) => {
  if (!compat) return true;
  let ok = true;
  for (const raw of compat.split(",")) {
    const c = raw.trim();
    const op = c.startsWith("<=") ? "<=" : c.startsWith("=") ? "=" : "";
    const v = Number(c.slice(op.length));
    ok = op === "" ? version >= v : op === "<=" ? version <= v : version === v;
    if (version <= v) return ok;
  }
  return ok;
};

const suiteFiles = () => [
  ...fs.readdirSync(suiteDir).filter((f) => f.endsWith(".json")),
  ...fs.readdirSync(path.join(suiteDir, "optional"))
    .filter((f) => f.endsWith(".json") && !f.startsWith("format"))
    .map((f) => `optional/${f}`),
].sort();

const read = (p) => JSON.parse(fs.readFileSync(p, "utf8"));

let caseCounter = 0;
const hyperjumpCase = async (draft, tc) => {
  const uri = `https://cross-check.invalid/${draft.name}/${caseCounter++}`;
  const externals = Object.entries(tc.externalSchemas ?? {});
  const registered = [];
  try {
    for (const [extUri, schema] of externals) {
      registerSchema(schema, extUri, draft.dialect);
      registered.push(extUri);
    }
    registerSchema(tc.schema, uri, draft.dialect);
    registered.push(uri);
    const validator = await validate(uri);
    return tc.tests.map((t) => {
      try { return validator(t.data).valid; } catch { return "error"; }
    });
  } catch {
    return tc.tests.map(() => "error");
  } finally {
    for (const u of registered) unregisterSchema(u);
  }
};

const ajvCase = (draft, tc) => {
  try {
    const ajv = makeAjv(draft);
    for (const [extUri, schema] of Object.entries(tc.externalSchemas ?? {})) ajv.addSchema(schema, extUri);
    const fn = ajv.compile(tc.schema);
    return tc.tests.map((t) => { try { return fn(t.data); } catch { return "error"; } });
  } catch {
    return tc.tests.map(() => "error");
  }
};

const key = (d) => `${d.draft} | ${d.file} | ${d.case} | ${d.test}`;
let failed = false;

// 1. Suite --------------------------------------------------------------------
const diffs = [];
const table = [];
for (const draft of drafts) {
  const ours = read(path.join(fixtures, "results", `${draft.name}.json`));
  const row = { draft: draft.name, tests: 0, oursOk: 0, hyperjumpOk: 0, ajvOk: 0, agree: 0 };
  for (const file of suiteFiles()) {
    const cases = read(path.join(suiteDir, file)).tests;
    const mine = ours[file];
    for (const [i, tc] of cases.entries()) {
      const tags = tc.tags ?? [];
      if (!compatible(tc.compatibility, draft.version) || tags.includes("format-assertion")) continue;
      if (!mine || !mine[i]) throw Error(`no Lisp result for ${draft.name} ${file} #${i}: regenerate fixtures`);
      const hj = await hyperjumpCase(draft, tc);
      const aj = ajvCase(draft, tc);
      tc.tests.forEach((t, j) => {
        row.tests++;
        if (mine[i][j] === t.valid) row.oursOk++;
        if (hj[j] === t.valid) row.hyperjumpOk++;
        if (aj[j] === t.valid) row.ajvOk++;
        if (mine[i][j] === hj[j]) row.agree++;
        else diffs.push({ draft: draft.name, file, case: tc.description, test: t.description,
                          expected: t.valid, ours: mine[i][j], hyperjump: hj[j] });
      });
    }
  }
  table.push(row);
}

console.log("| Draft | Tests | schema-protocol-json | @hyperjump/json-schema | ajv | ours = hyperjump |");
console.log("|---|---|---|---|---|---|");
for (const r of table) {
  console.log(`| ${r.draft} | ${r.tests} | ${r.oursOk} | ${r.hyperjumpOk} | ${r.ajvOk} | ${r.agree} |`);
}

const gold = fs.existsSync(goldPath) ? read(goldPath) : [];
const goldByKey = new Map(gold.map((g) => [key(g), g]));
const diffKeys = new Set(diffs.map(key));
if (update) {
  const out = diffs.map((d) => ({ ...d, note: goldByKey.get(key(d))?.note ?? "TODO" }));
  fs.writeFileSync(goldPath, JSON.stringify(out, null, 2) + "\n");
  console.log(`wrote ${out.length} differences to gold-hyperjump.json`);
} else {
  for (const d of diffs) {
    const g = goldByKey.get(key(d));
    if (!g || g.ours !== d.ours || g.hyperjump !== d.hyperjump) {
      failed = true;
      console.log(`NEW difference: ${key(d)}: ours ${d.ours}, hyperjump ${d.hyperjump}, expected ${d.expected}`);
    }
  }
  for (const g of gold) {
    if (!diffKeys.has(key(g))) {
      failed = true;
      console.log(`GONE from gold (now agree): ${key(g)}`);
    }
  }
  console.log(`differences: ${diffs.length} (gold ${gold.length})`);
}

// 2. Emitted schemas vs meta-schemas -----------------------------------------
const emittedDir = path.join(fixtures, "emitted");
let emitted = 0;
for (const f of fs.readdirSync(emittedDir).filter((f) => f.endsWith(".json")).sort()) {
  const schema = read(path.join(emittedDir, f));
  const draft = drafts.find((d) => f.endsWith(`.${d.name}.json`));
  const hj = (await validate(draft.dialect, schema)).valid;
  const ajv = makeAjv(draft);
  const aj = ajv.validateSchema(schema);
  let compiles = true;
  try { ajv.compile(schema); } catch { compiles = false; }
  if (!hj || !aj || !compiles) {
    failed = true;
    console.log(`emitted ${f}: hyperjump meta ${hj}, ajv meta ${aj}, ajv compiles ${compiles}`);
  }
  emitted++;
}
console.log(`emitted schemas valid against their meta-schema: ${emitted} checked`);

// 3. OpenAPI documents --------------------------------------------------------
const oasDir = path.join(fixtures, "openapi");
if (fs.existsSync(oasDir)) {
  for (const f of fs.readdirSync(oasDir).filter((f) => f.endsWith(".json")).sort()) {
    const doc = read(path.join(oasDir, f));
    const out = await validate("https://spec.openapis.org/oas/3.1/schema-base", doc, "BASIC");
    console.log(`openapi ${f}: ${out.valid ? "valid" : "INVALID"} OpenAPI 3.1 (schema-base)`);
    if (!out.valid) {
      failed = true;
      for (const e of (out.errors ?? []).slice(0, 10)) console.log(`  ${e.instanceLocation} ${e.absoluteKeywordLocation}`);
    }
  }
}

process.exit(failed ? 1 : 0);
