// Checks on the build configuration. These tests use no network.
// Run them with `npm test` after `npm ci`.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const web = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const readJson = (...p) => JSON.parse(fs.readFileSync(path.join(web, ...p), 'utf8'));
const pkg = readJson('package.json');
const tsconfig = readJson('tsconfig.json');
const paths = tsconfig.compilerOptions.paths;

test('each @tangentstorm/b4 path points to a source file that exists', () => {
  const names = Object.keys(paths);
  assert.ok(names.includes('@tangentstorm/b4'));
  for (const name of names) {
    for (const target of paths[name]) {
      assert.ok(fs.existsSync(path.join(web, target)), `${name} -> ${target}`);
    }
  }
});

test('vite.config.ts has an alias for each tsconfig path', () => {
  const cfg = fs.readFileSync(path.join(web, 'vite.config.ts'), 'utf8');
  for (const [name, targets] of Object.entries(paths)) {
    const find = `/^${name.replaceAll('/', '\\/')}$/`;
    assert.ok(cfg.includes(find), `no alias for ${name}`);
    assert.ok(cfg.includes(`'${path.basename(targets[0])}'`), `no target for ${name}`);
  }
});

test('each file: dependency points to a directory that exists', () => {
  const deps = { ...pkg.dependencies, ...pkg.devDependencies };
  for (const [name, spec] of Object.entries(deps)) {
    if (!spec.startsWith('file:')) continue;
    assert.ok(fs.existsSync(path.join(web, spec.slice(5))), `${name} -> ${spec}`);
  }
});

test('tsc can import .mts files and does not write into dist', () => {
  assert.equal(tsconfig.compilerOptions.allowImportingTsExtensions, true);
  assert.equal(tsconfig.compilerOptions.noEmit, true);
});

// tcode runs node 20.11.1. The installed vite must accept that version.
test('the installed vite supports node 20.11.1', () => {
  const vite = readJson('node_modules', 'vite', 'package.json');
  const major = Number(vite.version.split('.')[0]);
  assert.ok(major <= 6, `vite ${vite.version} needs node 20.19 or later`);
  assert.match(vite.engines.node, /\^20\.0\.0/);
  assert.ok(!fs.existsSync(path.join(web, 'node_modules', 'rolldown')));
});

// `node --test test/` fails on node 22 and later: node takes the
// directory as a module. Each test command must name the test files.
test('each node --test command names test files, not a directory', () => {
  const read = (...p) => fs.readFileSync(path.join(web, ...p), 'utf8');
  const commands = {
    'web/package.json': pkg.scripts.test,
    'imp/js/package.json': JSON.parse(read('..', 'imp', 'js', 'package.json')).scripts.test,
    'imp/test-js': read('..', 'imp', 'test-js'),
  };
  for (const [file, text] of Object.entries(commands)) {
    const uses = text.match(/node --test[^\n)"&;]*/g);
    assert.ok(uses, `${file} has no node --test command`);
    for (const use of uses) {
      assert.match(use, /^node --test test\/\*\.test\.mjs\s*$/, `${file}: ${use}`);
    }
  }
});
