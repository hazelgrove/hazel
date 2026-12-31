// Run from the repository root with Node 22 or later. Count source in
// the editable slide and the browser code needed to run this example.
import { existsSync, readFileSync, readdirSync } from "node:fs";

const root = "src/web";
const web = root + "/www";
const adapters = root + "/three";
const read = file => readFileSync(file, "utf8");

// Match quoted literals first so a hex color cannot start a Hazel comment.
// Replacing a comment retains its line breaks and any code beside it.
function lines(source, comments) {
  const code = source.replace(comments, token =>
    /^["'`]/.test(token) ? token : token.replace(/[^\n]/g, ""));
  return code.split("\n").filter(line => line.trim()).length;
}
const hazel = source => lines(source, /"(?:\\.|[^"\\])*"|#[^#]*#/gs);
const javascript = source => lines(source,
  /"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|\/\/[^\n]*|\/\*.*?\*\//gs);

const slide = hazel(read(web + "/tree.hz"));
const files = [web + "/part9b.js", ...readdirSync(adapters, {recursive:true})
  .filter(f => /\.[cm]?js$/.test(f) && !f.includes(".test."))
  .sort().map(f => adapters + "/" + f)].filter(existsSync);
const counts = Object.fromEntries(files.map(file => [file, javascript(read(file))]));
const launcher = read(web + "/part9b.html");
counts["launcher (inline)"] = [...launcher.matchAll(/<script\b[^>]*>([\s\S]*?)<\/script>/gi)]
  .reduce((n,[,body]) => n + javascript(body),0);
const js = Object.values(counts).reduce((a,b) => a + b, 0);
console.table(counts);
console.log(`${slide} Hazel, ${js} demo JavaScript, ${(100 * slide / (slide + js)).toFixed(2)}% editable Hazel`);

// Keep the native library boundary visible. These modules implement the shared
// Three driver and are compiled into Hazel, outside the editable sample.
const projectors = "src/haz3lcore/projectors";
if (existsSync(projectors)) {
  const bindings = readdirSync(projectors).filter(name => /^Three.*\.re$/.test(name));
  let native = 0;
  for (const file of bindings) native += lines(read(projectors + "/" + file),
    /"(?:\\.|[^"\\])*"|\/\/[^\n]*|\/\*.*?\*\//gs);
  const exports = (read(web + "/dune").match(/export \{[^}]+\} from /g) ?? []).length;
  console.log(`Library boundary: ${native} Reason lines in Three*.re, ${exports} static JS re-exports.`);
}
