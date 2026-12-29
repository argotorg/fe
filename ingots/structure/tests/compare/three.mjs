import {readFileSync} from 'node:fs'
const {instance} = await WebAssembly.instantiate(readFileSync(process.argv[2]), {
  env: { __fe_revert() { throw Error('unexpected revert') } },
})
for (let a = 0; a < 256; ++a) {
  for (let b = 0; b < 256; ++b) {
    const {map_pair, zip_pair, scan_pair} = instance.exports
    if (map_pair(a,b) !== 3*a + b + 40) throw Error(`map at ${a},${b}`)
    if (zip_pair(a,b) !== 703*a + 114*b + 9) throw Error(`zip at ${a},${b}`)
    if (scan_pair(a,b) !== 12*a + 10*b + 45) throw Error(`scan at ${a},${b}`)
  }
}
console.log('map, zip, scan passed for all 65536 ordered pairs')
