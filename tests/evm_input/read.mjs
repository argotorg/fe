import assert from "node:assert/strict"
import { call, deploy, localChain, send, word } from "./local.mjs"

async function checkWord(directory) {
    const contract = await deploy(directory, "DecodeWord", true)
    if (!contract) return
    const pattern = "80" + "1234fedc".repeat(8)
    const cases = Array.from({ length: 34 }, (_, n) => pattern.slice(0, 2 * n))
    cases.push(word(1), word(-1), word(0))
    for (const data of cases) {
        const got = await call(contract.to, data)
        if (data.length > 64) assert.match(got, /^revert /)
        else assert.equal(got, "return 0x" + (data.length === 64 ? data : word(0)))
    }
    console.log(`DecodeWord: ${contract.bytes} bytes, ${cases.length} calls passed`)
}

async function checkRecord(directory) {
    const canonical = await deploy(directory, "Canonical")
    const permissive = await deploy(directory, "Permissive")
    const bytes = s => s.padEnd(64, "0")
    const original = Buffer.from([
        ...[1, 2, 3, 4, 5, 6, -1, -2, -3, -4, -5, -6, 1, 0xabc].map(word),
        bytes("55"), bytes("11223344"), word(0x99),
        ...[640, 704, 99, 1].map(word), bytes("fe"), word(2), bytes("6f6b"),
    ].join(""), "hex")
    assert.equal(original.length, 768)
    const ok = "return 0x" + word(1)
    const invalid = "revert 0x"
    // The contract asserts equality with the original value after successful decoding.
    const changed = "revert 0x4e487b71" + word(1)
    const cases = [["valid", original, ok, ok]]
    for (const n of [0, 31, 639, 640, 671, 672, 673, 704, 735, 736, 737, 738, 767]) {
        cases.push(["length " + n, original.subarray(0, n), invalid, n >= 738 ? ok : invalid])
    }
    for (const [at, value, strict, relaxed] of [
        [31, 2, changed, changed], [639, 98, changed, changed],
        [673, 1, invalid, ok], [767, 1, invalid, ok],
        [671, 9, invalid, invalid], [735, 9, invalid, invalid], [606, 3, invalid, invalid],
        [672, 0xff, changed, changed], [737, 0x6c, changed, changed],
    ]) {
        const copy = Buffer.from(original)
        copy[at] = value
        cases.push(["byte " + at, copy, strict, relaxed])
    }
    // The first six fields are unsigned and the next six are signed.
    // The boundary words must decode before the equality check can fail.
    function integer(index, value, expected) {
        const copy = Buffer.from(original)
        Buffer.from(word(value), "hex").copy(copy, index * 32)
        cases.push([`field ${index} = ${value}`, copy, expected, expected])
    }
    for (const [i, width] of [8, 16, 32, 64, 128, 256].entries()) {
        const sign = 1n << BigInt(width - 1)
        integer(i, 2n * sign - 1n, changed)
        integer(i + 6, -sign, changed)
        integer(i + 6, sign - 1n, changed)
        if (width < 256) {
            integer(i, 2n * sign, invalid)
            integer(i + 6, -sign - 1n, invalid)
            integer(i + 6, sign, invalid)
        }
    }
    for (const [name, data, strict, relaxed] of cases) {
        assert.equal(await call(canonical.to, data.toString("hex")), strict, "canonical " + name)
        assert.equal(await call(permissive.to, data.toString("hex")), relaxed, "permissive " + name)
    }
    for (const [name, contract] of [["Canonical", canonical], ["Permissive", permissive]]) {
        const receipt = await send({ to: contract.to, data: "0x" + original.toString("hex") })
        assert.equal(receipt.status, "0x1", name + " transaction")
        console.log(`${name}: ${contract.bytes} bytes, ${cases.length} calls passed, ${Number(receipt.gasUsed)} gas`)
    }
}

const [mode, directory] = process.argv.slice(2)
assert.ok(directory && (mode === "word" || mode === "wide"), "usage: node read.mjs word|wide DIR")
await localChain(() => mode === "word" ? checkWord(directory) : checkRecord(directory))
