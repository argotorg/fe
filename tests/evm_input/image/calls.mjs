import assert from "node:assert/strict"
import { call, deploy, word } from "../local.mjs"

const revert = "revert 0x"
const reply = n => "return 0x" + word(n)

export async function exerciseExtra({ key, dir, row }) {
    const { to } = await deploy(dir, "GeneratedAnswer")
    assert.equal(await call(to, key), reply(9))
    assert.equal(await call(to, key + word(1)), reply(9))
    assert.equal(await call(to, key, "0x1"), revert)
    assert.equal(await call(to, key.slice(0, 6)), revert)
    for (const delta of [-1, 1]) {
        const n = Number.parseInt(key, 16) + delta
        if (n < 0 || n > 0xffffffff) continue
        const next = n.toString(16).padStart(8, "0")
        assert.equal(await call(to, next), next === "12345600" ? reply(9) : revert)
    }
    console.log("Fe located 0x" + key + " in case " + row + " and the EVM returned 9")
}

// One concrete representative per case in spec.fe. The first two cases
// run the creation code. The rest send a call to the installed contract.
function examples(creation, runtime) {
    const input = creation.toString("hex")
    const cases = [
        { input, value: "0x0", expected: "return 0x" + runtime.toString("hex") },
        { input, value: "0x1", expected: revert },
    ]
    for (const value of ["0x0", "0x1"]) {
        cases.push({ input: "123456", value, expected: revert })
        for (const key of ["00000000", "12345600", "12345601", "1d263f67", "1d263f68",
            "23222c81", "23222c82", "85bb7d69", "ffffffff"]) {
            for (const data of ["", word(0), word(1), word(-1)]) {
                let expected = revert
                if (value === "0x0") {
                    if (key === "12345600") expected = reply(9)
                    if (key === "85bb7d69") expected = reply(42)
                    if (data === word(0) || data === word(1)) {
                        if (key === "1d263f67") expected = reply(data === word(0) ? 1 : 0)
                        if (key === "23222c81") expected = reply(17)
                    }
                }
                cases.push({ input: key + data, value, expected })
            }
        }
    }
    return cases
}

export async function exercise({ name, dir, contract, creation, runtime, verdict, split, guard }) {
    const cases = examples(creation, runtime)
    assert.equal(cases.length, 76)
    if (verdict === 0 || split) {
        const { to } = await deploy(dir, contract)
        for (const [i, { input, value, expected }] of cases.entries()) {
            assert.equal(await call(i < 2 ? undefined : to, input, value), expected, name + " case " + i)
        }
        console.log(name + " matched all " + cases.length + " EVM observations")
        for (const selector of [guard, split].filter(Boolean)) {
            assert.ok(!cases.some(c => c.input.startsWith(selector)))
            const key = Number.parseInt(selector, 16)
            const unexpected = selector === split && (name === "unlisted" || name === "hidden")
            for (const delta of [-1, 0, 1]) {
                const input = (key + delta).toString(16).padStart(8, "0")
                const expected = unexpected && delta === 0 ? reply(9) : revert
                assert.equal(await call(to, input), expected, name + " 0x" + input)
            }
            console.log(name + " at 0x" + selector + (unexpected ? " returned 9" : " reverted") +
                " and both neighboring selectors reverted")
        }
        return
    }

    // A refusal to analyze an instruction is not evidence of a disagreement.
    const i = verdict - 100
    assert.ok(i >= 0 && i < cases.length, name + " has no witness")
    const { input, value, expected } = cases[i]
    const to = i < 2 ? undefined : (await deploy(dir, contract)).to
    const observed = await call(to, input, value)
    assert.notEqual(observed, expected, name + " case " + i)
    console.log(name + " disagreed on the EVM in case " + i)
}
