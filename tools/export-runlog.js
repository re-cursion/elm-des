#!/usr/bin/env node
// Usage: node tools/export-runlog.js <scenario> <seed> <duration> [out.runlog.json]
// Scenarios: single-worker two-parallel three-pipeline belter-shipyard supermarket software-team emergency-dept
const { execFileSync } = require("child_process");
const fs = require("fs"), os = require("os"), path = require("path");

const [scenario, seed, duration, out] = process.argv.slice(2);
if (!scenario || !seed || !duration) {
  console.error("usage: export-runlog.js <scenario> <seed> <duration> [out]");
  process.exit(2);
}
const root = path.join(__dirname, "..");
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "runlog-"));
const js = path.join(tmp, "cli.js");
execFileSync("npx", ["elm", "make", "src/RunLogCli.elm", "--output=" + js], { cwd: root, stdio: "inherit" });

const code = fs.readFileSync(js, "utf8");
const m = { exports: {} };
new Function("module", "exports", code + "\n;module.exports=this.Elm;").call(m.exports, m, m.exports);
const app = (m.exports.Elm || globalThis.Elm || m.exports).RunLogCli.init({
  flags: { scenario, seed: +seed, duration: +duration },
});
app.ports.output.subscribe((s) => {
  if (out) fs.writeFileSync(out, s); else process.stdout.write(s);
});
app.ports.failure.subscribe((e) => { console.error(e); process.exitCode = 1; });
