// Fresh, isolated module compilation (does not execute the Hazel tests).
const fs = require("node:fs");
const vm = require("node:vm");
const {wrap} = require("node:module");
const file = process.argv[2];
const wasm = file.endsWith(".wasm");
const input = wasm ? fs.readFileSync(file) : wrap(fs.readFileSync(file,"utf8"));
const start = process.cpuUsage(), began = performance.now();
const result = wasm ? new WebAssembly.Module(input, {builtins:["js-string","text-decoder","text-encoder"], importedStringConstants:"str"}) : new vm.Script(input,{filename:file});
const wall = performance.now()-began, {user,system}=process.cpuUsage(start);
console.log(JSON.stringify({file,bytes:input.length, cpu:(user+system)/1e6,wall:wall/1e3}));
