import assert from "node:assert/strict"
import { readFile } from "node:fs/promises"
import { join } from "node:path"
import { balance, call, deploy, localChain, send, word } from "./local.mjs"

const [out] = process.argv.slice(2)
assert.ok(out, "usage: node roots.mjs DIR")

// This table is independent of both the producer and the exported ABI.
const answer = "85bb7d69"
const zero = "12345600"
const forget = "23222c81"
const flip = "1d263f67"
const revert = "revert 0x"
const returns = value => "return 0x" + word(value)
const cases = new Map()
function example(data, expected) {
    if (cases.has(data)) assert.equal(cases.get(data), expected)
    cases.set(data, expected)
}

for (const key of [answer, zero, forget, flip]) {
    for (let n = 0; n < 4; n++) example(key.slice(0, 2 * n), revert)
}
for (let bit = 0n; bit < 32n; bit++) {
    const key = (0x85bb7d69n ^ (1n << bit)).toString(16).padStart(8, "0")
    example(key, revert)
}
for (const data of ["00000000", "ffffffff", "deadbeef" + answer]) example(data, revert)
for (const suffix of ["", "00", "ffff", "22".repeat(32), "00".repeat(64)]) {
    example(answer + suffix, returns(42))
    example(zero + suffix, returns(9))
}
for (const key of [forget, flip]) {
    for (let n = 0; n < 32; n++) example(key + "00".repeat(n), revert)
    for (const n of [2n, 256n, 1n << 255n, (1n << 256n) - 1n]) example(key + word(n), revert)
    for (const bit of [0, 1]) {
        const expected = returns(key === forget ? 17 : 1 - bit)
        example(key + word(bit), expected)
        example(key + word(bit) + "ff", expected)
    }
}

async function check(stage, name) {
    const dir = join(out, stage)
    const code = async suffix => (await readFile(join(dir, name + suffix), "utf8")).trim()
    const init = await code(".bin")
    const runtime = await code(".runtime.bin")
    // Omitting the destination asks the EVM to run the creation image.
    assert.equal(await call(undefined, init), "return 0x" + runtime, name + " creation")
    assert.equal(await call(undefined, init, "0x1"), revert, name + " paid creation")
    const failure = await send({ data: "0x" + init, value: "0x1" })
    assert.equal(failure.status, "0x0")
    assert.deepEqual(failure.logs, [])
    const { to } = await deploy(dir, name)
    for (const [data, expected] of cases) {
        assert.equal(await call(to, data), expected, name + " 0x" + data)
        assert.equal(await call(to, data, "0x1"), revert, name + " paid 0x" + data)
    }
    const transactions = [
        [answer, "0x0", "0x1"], [answer, "0x1", "0x0"],
        [zero.slice(0, 6), "0x0", "0x0"], [zero, "0x0", "0x1"],
        [forget + word(2), "0x0", "0x0"], [forget + word(1), "0x0", "0x1"],
    ]
    for (const [data, value, status] of transactions) {
        const receipt = await send({ to, data: "0x" + data, value })
        assert.equal(receipt.status, status, name + " receipt")
        assert.deepEqual(receipt.logs, [])
        assert.equal(await balance(to), 0n)
    }
    console.log(name, "installation and paid rejection passed,", 2 * cases.size,
        "calls and", transactions.length, "transactions matched")
}

await localChain(async () => {
    await check("planned", "PlannedAnswer")
    await check("manual", "ManualAnswer")
    await check("generated", "GeneratedAnswer")
})
