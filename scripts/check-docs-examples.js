#!/usr/bin/env node
/*
 * Documentation example check (docs-hygiene).
 *
 * A reader copies a script from the documentation and expects it to compile.
 * This check takes every fenced code block in docs/ whose first line of code
 * starts with CONTEXT (a complete script), and lets the Ampersand compiler
 * check it.
 *
 * - A block is written to a file of its own, named after `title="..."` in the
 *   opening fence if there is one, so blocks on one page can INCLUDE each other
 *   by that name. Interfaces after ENDCONTEXT belong to the script, so the block
 *   is checked as a whole.
 * - A block that is wrong on purpose, or that is a fragment of a larger script,
 *   carries `no-check` in its opening fence: ```text no-check
 *
 * Usage:
 *   node scripts/check-docs-examples.js [--image IMAGE | --ampersand PATH] [--report]
 *
 *   --image IMAGE     run the compiler from a Docker image (default
 *                     ampersandtarski/ampersand:latest, the release a reader gets)
 *   --ampersand PATH  run a compiler on this machine instead, e.g. one you built
 *   --report          list every block with its verdict, and always exit 0
 *
 * Exit code 1 if a checked block does not compile.
 */
'use strict';
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync, spawnSync } = require('child_process');

const DOCS = path.join(__dirname, '..', 'docs');
const args = process.argv.slice(2);
const opt = (name) => { const i = args.indexOf(name); return i >= 0 ? args[i + 1] : undefined; };
const image = opt('--image') || 'ampersandtarski/ampersand:latest';
const local = opt('--ampersand');
const report = args.includes('--report');

function walk(dir) {
  return fs.readdirSync(dir, { withFileTypes: true }).flatMap((e) => {
    const p = path.join(dir, e.name);
    if (e.isDirectory()) return e.name.startsWith('_') ? [] : walk(p);
    return /\.mdx?$/.test(e.name) ? [p] : [];
  });
}

// Every fenced block of a page, with the line of its opening fence and its meta.
function blocks(file) {
  const lines = fs.readFileSync(file, 'utf8').split('\n');
  const found = [];
  let open = null;
  lines.forEach((line, i) => {
    const m = line.match(/^(\s*)(```+|~~~+)(.*)$/);
    if (!open && m) { open = { fence: m[2], indent: m[1].length, meta: m[3].trim(), line: i + 1, body: [] }; return; }
    if (open && m && m[2].startsWith(open.fence[0]) && m[2].length >= open.fence.length && m[3].trim() === '') {
      found.push(open); open = null; return;
    }
    if (open) open.body.push(line.slice(Math.min(open.indent, line.length - line.trimStart().length)));
  });
  return found;
}

function isScript(b) {
  const first = b.body.find((l) => l.trim() !== '' && !l.trim().startsWith('--'));
  return first !== undefined && /^\s*CONTEXT\b/.test(first);
}

const work = fs.mkdtempSync(path.join(os.tmpdir(), 'docs-examples-'));
const cases = [];
for (const file of walk(DOCS)) {
  const rel = path.relative(path.join(DOCS, '..'), file);
  const dir = path.join(work, String(cases.length));
  const scripts = blocks(file).filter(isScript);
  if (scripts.length === 0) continue;
  fs.mkdirSync(dir, { recursive: true });
  scripts.forEach((b, n) => {
    const title = (b.meta.match(/title="([^"]+)"/) || [])[1];
    const name = title || `block-${b.line}.adl`;
    fs.writeFileSync(path.join(dir, name), b.body.join('\n') + '\n');
    if (!/\bno-check\b/.test(b.meta)) cases.push({ rel, line: b.line, dir, name });
  });
}

function check(c) {
  let r;
  if (local) {
    r = spawnSync(local, ['check', c.name], { cwd: c.dir, encoding: 'utf8' });
  } else {
    r = spawnSync('docker', ['run', '--rm', '--platform', 'linux/amd64', '-v', `${c.dir}:/work`, '-w', '/work',
      image, 'check', c.name], { encoding: 'utf8' });
  }
  return { ok: r.status === 0, out: (r.stdout || '') + (r.stderr || '') };
}

if (!local) {
  try { execFileSync('docker', ['pull', '--platform', 'linux/amd64', '-q', image], { stdio: 'ignore' }); }
  catch (e) { console.error(`Cannot pull ${image}; is Docker running?`); process.exit(2); }
}
let failed = 0;
for (const c of cases) {
  const r = check(c);
  if (!r.ok) failed++;
  if (!r.ok || report) {
    console.log(`${r.ok ? 'ok  ' : 'FAIL'} ${c.rel}:${c.line}`);
    if (!r.ok) console.log(r.out.split('\n').filter((l) => l.trim()).slice(0, 6).map((l) => '       ' + l).join('\n'));
  }
}
fs.rmSync(work, { recursive: true, force: true });
const by = local ? local : image;
if (failed) {
  console.log(`\n✖ ${failed} of ${cases.length} example scripts do not compile with ${by}.`);
  console.log('Repair the script, or mark a fragment or a deliberate mistake with ```text no-check.');
  process.exit(report ? 0 : 1);
}
console.log(`✔ All ${cases.length} example scripts compile with ${by}.`);
