const assert = require('node:assert/strict')
const test = require('node:test')
const Parser = require('../../fe-web/vendor/tree-sitter.js')

test('const uses clause in the vendored grammar', async () => {
  await Parser.init()
  const parser = new Parser()
  parser.setLanguage(await Parser.Language.load(
    require.resolve('../../fe-web/vendor/tree-sitter-fe.wasm')
  ))
  const tree = parser.parse('const WORD: usize uses (Reflect) = size_of(u256)')
  const root = tree.rootNode
  assert.equal(root.hasError, false, root.toString())
  assert.match(root.toString(), /\(uses_clause /)
  tree.delete()
  parser.delete()
})
