// Compile once, validate many: ajv and @hyperjump/json-schema on the emitted
// node-user schema (2020-12). Numbers only; README has the Lisp side.
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import Ajv2020 from "ajv/dist/2020.js";
import { registerSchema, validate } from "@hyperjump/json-schema/draft-2020-12";

const here = path.dirname(fileURLToPath(import.meta.url));
const schema = JSON.parse(fs.readFileSync(path.join(here, "fixtures/emitted/node-user.2020-12.json"), "utf8"));
const instances = JSON.parse(fs.readFileSync(path.join(here, "fixtures/bench/instances.json"), "utf8"));
const n = Number(process.argv[2] ?? 200000);

const time = (label, fn) => {
  for (let i = 0; i < 1000; i++) fn(instances[i % 2]);
  const t0 = process.hrtime.bigint();
  let valid = 0;
  for (let i = 0; i < n; i++) if (fn(instances[i % 2])) valid++;
  const ms = Number(process.hrtime.bigint() - t0) / 1e6;
  console.log(`${label}: ${n} validations in ${ms.toFixed(0)} ms, ${(ms * 1000 / n).toFixed(2)} us each (${valid} valid)`);
};

const ajv = new Ajv2020.default({ strict: false, validateFormats: false });
const ajvFn = ajv.compile(schema);
time("ajv 8 (2020)", (x) => ajvFn(x));

registerSchema(schema, "https://bench.invalid/node-user");
const hj = await validate("https://bench.invalid/node-user");
time("@hyperjump/json-schema", (x) => hj(x).valid);
