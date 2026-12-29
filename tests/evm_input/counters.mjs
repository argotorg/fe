import assert from "node:assert/strict"
import { readFile } from "node:fs/promises"
import { join } from "node:path"
import { balance, call, deploy, localChain, send, word } from "./local.mjs"

const [directory, ...candidates] = process.argv.slice(2)
const withMix = candidates.at(-1) === "--mix"
if (withMix) candidates.pop()
if (!candidates.length) candidates.push("GeneratedCounter")
assert.ok(directory && candidates.every(name => ["GeneratedCounter", "NamedCounter"].includes(name)),
    "usage: node counters.mjs DIR [NamedCounter] [GeneratedCounter] [--mix]")
const abi = async name => JSON.parse(await readFile(join(directory, name + ".abi.json"), "utf8"))
if (candidates.includes("NamedCounter")) {
    const actual = await abi("NamedCounter")
    assert.deepEqual(actual, await abi("OrdinaryCounter"))
    const functions = actual.filter(item => item.type === "function")
    const expected = [
        ["add", ["uint32"], ["uint32"], "nonpayable"],
        ["get", [], ["uint32"], "view"],
    ]
    if (withMix) {
        expected.push(["mix", ["uint32", "uint32", "uint32"], ["uint32"], "nonpayable"])
        assert.deepEqual(functions[2].inputs.map(arg => arg.name), ["a", "b", "c"])
    }
    assert.deepEqual(functions.map(item => [
        item.name, item.inputs.map(arg => arg.type), item.outputs.map(arg => arg.type), item.stateMutability,
    ]), expected)
}
if (candidates.includes("GeneratedCounter")) {
    const fallback = await abi("GeneratedCounter")
    assert.deepEqual(fallback.map(item => [item.type, item.stateMutability]), [
        ["constructor", "nonpayable"], ["fallback", "nonpayable"],
    ])
}
const get = "6d4ce63c"
const add = "cbe3a072"
const mix = (a, b, c) => "df5f8908" + word(a) + word(b) + word(c)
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
if (withMix) {
    const full = mix(2, 7, 1)
    for (let length = 0; length < 96; length++) cases.push([full.slice(0, 8 + 2 * length)])
    for (const high of [1n << 32n, 1n << 255n]) {
        cases.push([mix(high, 7, 1)], [mix(2, high, 1)], [mix(2, 7, high)])
    }
    for (const [a, b, c] of [[2, 7, 1], [2, 1, 7], [7, 2, 1], [7, 1, 2], [1, 2, 7], [1, 7, 2]]) {
        cases.push([mix(a, b, c), "0x0", 10 + 100 * a + 10 * b + c])
    }
    cases.push([full + "ff", "0x0", 281], [full, "0x1"])
}

async function measure(name, contract) {
    console.log([name, "deploy", 1, contract.gas, contract.bytes].join("\t"))
    let state = 10
    for (const [action, hex, expected, value = "0x0"] of [
        ["get0", get, 10], ["add5", add + word(5), 15], ["add7", add + word(7), 22],
        ["unknown", "00000000", "revert"], ["truncated", add, "revert"],
        ["paidAdd", add + word(1), "revert", "0x1"], ["paidGet", get, "revert", "0x1"],
        ["get1", get, 22],
        ...(withMix ? [
            ["mix271", mix(2, 7, 1), 293],
            ["shortMix", mix(2, 7, 1).slice(0, -2), "revert"],
            ["paidMix", mix(2, 7, 1), "revert", "0x1"],
            ["get2", get, 293],
        ] : []),
    ]) {
        const ok = expected !== "revert"
        const result = await call(contract.to, hex, value)
        assert.equal(result, ok ? "return 0x" + word(expected) : "revert 0x", action)
        const receipt = await send({ to: contract.to, data: "0x" + hex, value })
        assert.equal(receipt.status, ok ? "0x1" : "0x0")
        if (ok) state = expected
        assert.equal(await call(contract.to, get), "return 0x" + word(state), action)
        assert.equal(await balance(contract.to), 0n, action)
        console.log([name, action, Number(ok), Number(receipt.gasUsed), expected].join("\t"))
    }
}

await localChain(async () => {
    const ordinary = await deploy(directory, "OrdinaryCounter")
    const generated = new Map()
    for (const name of candidates) generated.set(name, await deploy(directory, name))
    for (const [hex, amount, expected] of cases) {
        const reference = await call(ordinary.to, hex, amount)
        if (expected !== undefined) assert.equal(reference, "return 0x" + word(expected), hex)
        for (const [name, contract] of generated) {
            assert.equal(await call(contract.to, hex, amount), reference, `${name} ${hex} with value ${amount}`)
        }
    }
    console.error(`${cases.length} independent calls matched for each of ${generated.size} receivers`)
    console.log("contract\toperation\tstatus\tgas\tvalue_or_bytes")
    await measure("OrdinaryCounter", ordinary)
    for (const [name, contract] of generated) await measure(name, contract)
})
