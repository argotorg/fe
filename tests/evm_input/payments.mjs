import assert from "node:assert/strict"
import { balance, call, deploy, localChain, send, word } from "./local.mjs"

const directory = process.argv[2]
assert.ok(directory, "usage: node payments.mjs DIR")
const get = "6d4ce63c"
const put = "94f47146"
const returns = x => "return 0x" + word(x)
const revert = "revert 0x"
const value = n => "0x" + n.toString(16)

function payload(data, { gap = "", pad = "00" } = {}) {
    const length = data.length / 2
    const trailer = pad.repeat((32 - length % 32) % 32)
    return put + word(32 + gap.length / 2) + gap + word(length) + data + trailer
}

const cases = []
const sizes = [0, 1, 3, 31, 32, 33, 63, 64, 65, 255, 256, 257, 767, 768, 769, 1536]
for (const size of [...Array.from({ length: 66 }, (_, i) => i), 255, 256, 257, 767, 768, 769, 1536]) {
    const data = Buffer.from(Array.from({ length: size }, (_, i) => 1 + i))
    const total = 10 + data.reduce((sum, x) => sum + x, 0) + 7
    for (const [kind, options] of [
        ["padded", {}], ["unpadded", { pad: "" }], ["dirty", { pad: "ff" }],
        ["gap", { gap: "abcd" }],
    ]) {
        cases.push([kind + "-" + size, payload(data.toString("hex"), options), 7, returns(total)])
    }
}
for (const size of sizes) {
    for (const [kind, pattern] of [["max", "ff"], ["alternating", "00ff"], ["mixed", "fe00173d80"]]) {
        const hex = pattern.repeat(Math.ceil(size * 2 / pattern.length)).slice(0, size * 2)
        const sum = Buffer.from(hex, "hex").reduce((s, x) => s + x, 0)
        cases.push([kind + "-" + size, payload(hex, { gap: "11", pad: "ff" }), 1, returns(11 + sum)])
        if (size > 0) {
            const short = payload(hex, { pad: "" }).slice(0, -2)
            cases.push(["short-" + kind + "-" + size, short, 1, revert])
        }
    }
}
const complete = payload("01", { pad: "" })
for (let length = 0; length < complete.length / 2; length++) {
    cases.push(["short-" + length, complete.slice(0, length * 2), 3, revert])
}
cases.push(
    ["read", get, 0, returns(10)],
    ["paid-read", get, 1, revert],
    ["unknown", "01020304", 0, revert],
    ["paid-unknown", "01020304", 1, revert],
    ["huge-offset", put + word(-1) + word(0), 1, revert],
    ["huge-length", put + word(32) + word(-1), 1, revert],
    ["wide-length", put + word(32) + word(0x100000001) + "01", 1, revert],
    ["trailing", payload("0203") + "123456", 0, returns(15)],
)

async function transaction(name, to, action, hex, wei, expected, total, funds) {
    assert.equal(await call(to, hex, value(wei)), expected, name + " " + action)
    const tx = await send({ to, data: "0x" + hex, value: value(wei) })
    assert.equal(tx.status, expected === revert ? "0x0" : "0x1", name + " " + action)
    assert.equal(await call(to, get), returns(total), name + " " + action + " state")
    assert.equal(await balance(to), BigInt(funds), name + " " + action + " balance")
    console.log([name, action, Number(tx.status), Number(tx.gasUsed), total, funds].join("\t"))
}

await localChain(async () => {
    const ordinary = await deploy(directory, "OrdinaryMeter")
    const generated = await deploy(directory, "GeneratedMeter")
    console.log("contract\tdeployment gas\truntime bytes")
    console.log(["ordinary", ordinary.gas, ordinary.bytes].join("\t"))
    console.log(["generated", generated.gas, generated.bytes].join("\t"))
    let failed = 0
    let differences = 0
    for (const [label, hex, wei, expected] of cases) {
        const a = await call(ordinary.to, hex, value(wei))
        const b = await call(generated.to, hex, value(wei))
        if (a !== b) differences++
        if (a !== expected || b !== expected) {
            console.error(label, a, b, "expected", expected)
            failed++
        }
    }
    console.log(cases.length, "calls,", differences, "differences,", failed, "unexpected")
    console.log("contract\taction\tstatus\tgas\ttotal\twei")
    for (const [name, { to }] of [["ordinary", ordinary], ["generated", generated]]) {
        await transaction(name, to, "empty", payload(""), 4, returns(14), 14, 4)
        await transaction(name, to, "bytes", payload("010203"), 5, returns(25), 25, 9)
        await transaction(name, to, "pay-get", get, 1, revert, 25, 9)
        await transaction(name, to, "malformed", put + word(32), 9, revert, 25, 9)
        await transaction(name, to, "unknown", "deadbeef", 2, revert, 25, 9)
        await transaction(name, to, "free", payload("ff"), 0, returns(280), 280, 9)
        await transaction(name, to, "long", payload("01".repeat(768)), 2, returns(1050), 1050, 11)
        let total = 1050
        let funds = 11
        for (const size of sizes) {
            const body = "01".repeat(size)
            total += size + 1
            funds++
            await transaction(name, to, "size-" + size, payload(body), 1, returns(total), total, funds)
        }
    }
    assert.equal(failed, 0)
})
