import assert from "node:assert/strict"
import { balance, call, deploy, send, storageZero, word } from "../local.mjs"

const get = "6d4ce63c"
const add = delta => "cbe3a072" + word(delta)
const mix = (a, b, c) => "df5f8908" + word(a) + word(b) + word(c)
const reply = n => "return 0x" + word(n)
const empty = "revert 0x"
const overflow = "revert 0x4e487b71" + word(0x11n)
const max = 0xffffffffn

export async function exerciseCounter(dir, name) {
    const { to } = await deploy(dir, name)
    let state = 10n

    async function checkState(label) {
        assert.equal(await storageZero(to), state, label + " storage slot 0")
        assert.equal(await call(to, get), reply(state), label + " Get after transaction")
        assert.equal(await balance(to), 0n, label + " contract balance")
    }

    async function step(operation, data, expected, value = "0x0") {
        const label = `${name} ${operation} (data 0x${data}, value ${value})`
        const ok = typeof expected === "bigint"
        const result = await call(to, data, value)
        assert.equal(result, ok ? reply(expected) : expected, label + " eth_call")
        const receipt = await send({ to, data: "0x" + data, value })
        assert.equal(receipt.status, ok ? "0x1" : "0x0", label + " transaction status")
        if (ok) state = expected
        await checkState(label)
        console.log([name, operation, receipt.status, result, state, 0n].join("\t"))
    }

    await checkState(name + " deployment")
    assert.equal(await call(to, add(0x80000000n)), reply(0x80000000n + state))
    await step("Get", get, state)
    await step("Get with trailing bytes", get + "ff", state)
    await step("Get with value", get, empty, "0x1")
    await step("Get with trailing bytes and value", get + "ff", empty, "0x1")

    for (const [operation, data, value] of [
        ["unknown selector", "feedbeef"],
        ["empty calldata", ""],
        ["short selector", get.slice(0, -2)],
        ["short Add", add(1n).slice(0, -2)],
        ["short Mix", mix(2n, 7n, 1n).slice(0, -2)],
        ["Add with high bits", add(max + 1n)],
        ["Mix with high bits in a", mix(max + 1n, 7n, 1n)],
        ["Mix with high bits in b", mix(2n, max + 1n, 1n)],
        ["Mix with high bits in c", mix(2n, 7n, max + 1n)],
        ["Add with value", add(1n), "0x1"],
        ["Mix with value", mix(2n, 7n, 1n), "0x1"],
    ]) {
        await step(operation, data, empty, value)
    }

    await step("Add zero at constructor state", add(0n), state)
    await step("Mix(2, 7, 1)", mix(2n, 7n, 1n), 281n)

    const aLimit = max / 100n
    const bLimit = max / 10n
    await step("overflow in 100*a", mix(aLimit + 1n, 0n, 0n), overflow)
    await step("overflow in state + 100*a", mix(aLimit, 0n, 0n), overflow)
    await step("overflow in 10*b", mix(0n, bLimit + 1n, 0n), overflow)
    await step("overflow in state + 100*a + 10*b", mix(2n, bLimit, 0n), overflow)
    await step("overflow in final addition of c", mix(2n, 7n, max - (state + 2n * 100n + 7n * 10n) + 1n), overflow)
    await step("overflow in Add", add(max - state + 1n), overflow)

    await step("Add to uint32 maximum", add(max - state), max)
    await step("Add zero at uint32 maximum", add(0n), max)
    await step("Add one above uint32 maximum", add(1n), overflow)
}

// A successful eth_call reveals the reply but does not persist the write.
// Check the receipt and the slot of a real transaction separately.
export async function exerciseChange(dir, name, variant) {
    const { to } = await deploy(dir, name)
    if (variant === "early" || variant === "write-first") {
        const data = add(variant === "early" ? 0x80000000n : max)
        assert.equal(await storageZero(to), 10n)
        assert.equal(await call(to, data), overflow)
        assert.equal((await send({ to, data: "0x" + data })).status, "0x0")
        assert.equal(await storageZero(to), 10n)
        assert.equal(await call(to, add(5n)), reply(15n))
        assert.equal((await send({ to, data: "0x" + add(5n) })).status, "0x1")
        assert.equal(await storageZero(to), 15n)
        assert.equal(await call(to, get), reply(15n))
        assert.equal(await balance(to), 0n)
        console.log(variant + " " + name + " reverted, kept 10 and then stored 15")
        return
    }
    const wrapped = variant === "wrap"
    const data = wrapped ? add(max - 9n) : mix(2n, 7n, 1n)
    const swapped = variant === "swap" && name !== "OrdinaryCounter"
    const total = wrapped ? 0n : swapped ? 731n : 281n
    const returned = variant === "reply" ? 7n : total
    const stored = variant === "store" ? 2n : total
    assert.equal(await storageZero(to), 10n)
    assert.equal(await call(to, data), reply(returned))
    assert.equal((await send({ to, data: "0x" + data })).status, "0x1")
    assert.equal(await storageZero(to), stored)
    assert.equal(await call(to, get), reply(stored))
    assert.equal(await balance(to), 0n)
    console.log(variant + " " + name + " returned " + returned + " and stored " + stored)
}

export async function exercisePanic({ dir, label, selector, code }) {
    const { to } = await deploy(dir, "GeneratedCounter")
    const data = add(max)
    const answer = await call(to, data)
    assert.equal(answer, "revert 0x" + selector + word(code))
    assert.equal((await send({ to, data: "0x" + data })).status, "0x0")
    assert.equal(await storageZero(to), 10n)
    console.log(label + " " + answer + " preserved 10")
}
