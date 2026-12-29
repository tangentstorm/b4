// Checks that the extension is ready to package. Uses no network.
// Run: npm test
const test = require('node:test')
const assert = require('node:assert')
const fs = require('node:fs')
const path = require('node:path')

const root = path.join(__dirname, '..')
const repo = path.join(root, '..', '..')
const read = (...p) => fs.readFileSync(path.join(...p), 'utf8')
const pkg = JSON.parse(read(root, 'package.json'))
const id = `${pkg.publisher}.${pkg.name}`

test('the manifest has the fields that the Marketplace shows', () => {
  assert.match(pkg.publisher, /^[a-z0-9][a-z0-9-]*$/i)
  assert.match(pkg.version, /^\d+\.\d+\.\d+$/)
  assert.strictEqual(pkg.license, 'MIT')
  assert.strictEqual(pkg.repository.url, 'https://github.com/tangentstorm/b4.git')
  assert.ok(fs.existsSync(path.join(repo, pkg.repository.directory, 'package.json')))
  assert.match(read(root, 'LICENSE'), /^MIT License/)
})

test('the icon is a square PNG of at least 128 pixels', () => {
  const png = fs.readFileSync(path.join(root, pkg.icon))
  assert.strictEqual(png.toString('latin1', 1, 4), 'PNG')
  const [width, height] = [png.readUInt32BE(16), png.readUInt32BE(20)]
  assert.strictEqual(width, height)
  assert.ok(width >= 128)
})

test('each contributed file exists and is valid JSON', () => {
  const { languages, grammars, themes } = pkg.contributes
  const files = [...languages.map(x => x.configuration), ...grammars.map(x => x.path), ...themes.map(x => x.path)]
  assert.strictEqual(files.length, 3)
  for (const file of files) JSON.parse(read(root, file))
  assert.ok(languages.some(x => x.id === 'b4a' && x.extensions.includes('.b4a')))
  assert.strictEqual(JSON.parse(read(root, grammars[0].path)).scopeName, grammars[0].scopeName)
})

test('the README and the publish note use the real extension ID', () => {
  assert.ok(read(root, 'README.md').includes(`--install-extension ${id}\n`))
  assert.ok(read(root, 'PUBLISHING.md').includes(`(\`${pkg.publisher}\`)`))
})

test('development files stay out of the package', () => {
  const ignored = read(root, '.vscodeignore').split('\n')
  for (const name of ['test/**', 'test.b4a', 'color-settings.json', 'PUBLISHING.md', '*.vsix']) {
    assert.ok(ignored.includes(name), name)
  }
})

test('only a manual run on main can publish, one run at a time', () => {
  const flow = read(repo, '.github', 'workflows', 'publish-vscode.yml')
  assert.match(flow, /\non:\n  workflow_dispatch:\n\n/)
  assert.match(flow, /if: github\.ref == 'refs\/heads\/main'/)
  assert.match(flow, /concurrency:\n  group: publish-vscode\n  cancel-in-progress: false/)
  assert.strictEqual(flow.split('secrets.VSCE_PAT').length, 2)
})

// Node 22 and later read a positional argument as a file or a glob pattern.
// A directory fails there, so each path must be a file or a pattern.
test('npm test gives no directory to node --test', () => {
  const [node, flag, ...args] = pkg.scripts.test.split(/\s+/)
  assert.deepStrictEqual([node, flag], ['node', '--test'])
  for (const arg of args) {
    const file = path.join(root, arg)
    assert.ok(!fs.existsSync(file) || fs.statSync(file).isFile(), arg)
  }
})
