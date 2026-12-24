// Every test file, two at a time: node tests/all.mjs [name ...]
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const names = process.argv.slice(2);
const files = fs.readdirSync(here).filter(f => /^test_.*\.mjs$/.test(f) && (!names.length || names.some(n => f.includes(n)))).sort();
const failed = [];
let passed = 0;
const one = f => new Promise(done => {
  const p = spawn(process.execPath, [path.join(here, f)], { stdio: ['ignore', 'pipe', 'pipe'] });
  let out = '';
  p.stdout.on('data', d => { out += d; }); p.stderr.on('data', d => { out += d; });
  p.on('close', code => {
    process.stdout.write(out);
    passed += Number(/(\d+) passed, \d+ failed/.exec(out)?.[1] || 0);
    if (code !== 0 || !/ passed, 0 failed/.test(out)) failed.push(f);
    done();
  });
});
const waiting = [...files];
await Promise.all([1, 2].map(async () => { while (waiting.length) await one(waiting.shift()); }));
console.log(failed.length ? `FAILED: ${failed.join(', ')}` : `All ${files.length} test files passed: ${passed} checks`);
process.exitCode = failed.length ? 1 : 0;
