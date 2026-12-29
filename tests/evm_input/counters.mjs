import assert from "node:assert/strict"
import { readFile } from "node:fs/promises"
import { join } from "node:path"
import { call, deploy, localChain, send, word } from "./local.mjs"

const [directory, candidate = "GeneratedCounter"] = process.argv.slice(2)
assert.ok(directory && ["GeneratedCounter", "NamedCounter"].includes(candidate),
    "usage: node counters.mjs DIR [GeneratedCounter|NamedCounter]")
if (candidate === "NamedCounter") {
    const abi = async name => JSON.parse(await readFile(join(directory, name + ".abi.json"), "utf8"))
    const actual = await abi(candidate)
    assert.deepEqual(actual, await abi("OrdinaryCounter"))
    const functions = actual.filter(item => item.type === "function")
    assert.deepEqual(functions.map(item => [
        item.name, item.inputs.map(arg => arg.type), item.outputs.map(arg => arg.type), item.stateMutability,
    ]), [
        ["add", ["uint32"], ["uint32"], "nonpayable"],
        ["get", [], ["uint32"], "view"],
    ])
}
const get = "6d4ce63c"
const add = "cbe3a072"
const cases = []
for (let length = 0; length < 4; length++) cases.push([add.slice(0, 2 * length)])
for (let length = 0; length < 32; length++) cases.push([add + "11".repeat(length)])
for (const n of [
    0n, 1n, 5n, 0x7fffffffn, 0xfffffff5n, 0xfffffff6n, 0xffffffffn,
    0x100000000n, 0x100000005n, 1n << 255n, (1n << 256n) - 1n,
]) cases.push([add + word(n)])
for (const suffix of ["ff", "00000000", "11".repeat(32)]) {
    cases.push([get + suffix], [add + word(5) + suffix])
}
cases.push([get, "0x1"], [add + word(5), "0x1"], ["feedbeef", "0x1"], [get])

async function measure(name, contract) {
    console.log([name, "deploy", 1, contract.gas, contract.bytes].join("\t"))
    for (const [action, hex, expected] of [
        ["get0", get, 10], ["add5", add + word(5), 15], ["add7", add + word(7), 22],
        ["unknown", "00000000", "revert"], ["truncated", add, "revert"], ["get1", get, 22],
    ]) {
        const ok = expected !== "revert"
        const result = await call(contract.to, hex)
        assert.equal(result, ok ? "return 0x" + word(expected) : "revert 0x", action)
        const receipt = await send({ to: contract.to, data: "0x" + hex })
        assert.equal(receipt.status, ok ? "0x1" : "0x0")
        console.log([name, action, Number(ok), Number(receipt.gasUsed), expected].join("\t"))
    }
}

await localChain(async () => {
    const ordinary = await deploy(directory, "OrdinaryCounter")
    const generated = await deploy(directory, candidate)
    for (const [hex, amount] of cases) {
        const reference = await call(ordinary.to, hex, amount)
        assert.equal(await call(generated.to, hex, amount), reference, `${hex} with value ${amount}`)
    }
    console.error(`${cases.length} independent calls matched`)
    console.log("contract\toperation\tstatus\tgas\tvalue_or_bytes")
    await measure("OrdinaryCounter", ordinary)
    await measure(candidate, generated)
})
