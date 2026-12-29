import assert from "node:assert/strict"
import { privateOrder } from "../private-order.mjs"

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

// All comparisons use the same public methods and the same checker.
export function variations(source) {
    const sum = "state.value + a * 100 + b * 10 + c"
    const body = "state.value = " + sum + "\n    state.value"
    const store = edit(source, body, "let next = " + sum + "\n    state.value = a\n    next")
    const reply = edit(source, body, "state.value = " + sum + "\n    b")
    const swap = edit(source, "pub a: u32, pub b: u32", "pub b: u32, pub a: u32")
    const wrap = "use core::ops::WrappingAdd\n" + edit(source, "state.value += delta",
        "state.value = state.value.wrapping_add(delta)")
    const restored = privateOrder(source, true)
    // The first multiplication can fail even though the required sum fits.
    // A temporary write must disappear on a revert.
    const addition = "state.value += delta"
    const early = edit(source, addition, "let _ = delta * 2\n    " + addition)
    const writeFirst = edit(source, addition,
        "let before = state.value\n    state.value = 99\n    state.value = before + delta")
    return { store, reply, swap, wrap, restored, early, "write-first": writeFirst }
}

// Change the instruction and the corresponding runtime suffix together.
// A mismatched suffix would fail before the arithmetic was examined.
export function checkCoefficients(verify, creation, runtime) {
    let changes = 0
    for (const factor of [100, 10]) {
        const product = Buffer.from([0x60, factor, 0x02])
        const pos = runtime.indexOf(product)
        assert.ok(pos >= 0 && runtime.lastIndexOf(product) === pos, "expected one constant product")
        const init = Buffer.from(creation)
        const code = Buffer.from(runtime)
        for (let n = 0; n <= 255; n++) {
            if (n === factor) continue
            code[pos + 1] = n
            init[init.length - code.length + pos + 1] = n
            const result = verify(init, code)
            assert.ok(result > 1 && result % 100 === 19, "product " + factor + " changed to " + n)
            changes++
        }
    }
    return changes
}

// Keep all instruction boundaries and the deployment suffix intact.
// Only the first four bytes of the first MSTORE reach the caller.
export function panicVariants(creation, runtime) {
    const branch = "634e487b7160e01b5f52601160045260245ffd"
    function change(label, before, after, verdict, selector, code) {
        const replacement = edit(branch, before, after)
        assert.equal(replacement.length, branch.length)
        const body = Buffer.from(edit(runtime.toString("hex"), branch, replacement), "hex")
        const init = Buffer.from(creation)
        body.copy(init, init.length - body.length)
        return { label, init, body, verdict, selector, code }
    }
    const panic = "4e487b71"
    return [
        // (2 * selector + 1) << 223 adds one bit in the overwritten fifth byte.
        change("overwritten", "4e487b7160e0", "9c90f6e360df", 0, panic, 0x11n),
        change("bad-prefix", "4e487b71", "4e487b70", 414, "4e487b70", 0x11n),
        change("bad-panic", "6011", "6012", 414, panic, 0x12n),
        // Offset five leaves the last byte of the code outside the 36-byte revert.
        change("offset-five", "600452", "600552", 514, panic, 0n),
    ]
}
