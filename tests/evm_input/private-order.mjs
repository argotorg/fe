import assert from "node:assert/strict"
import { call, deploy, word } from "./local.mjs"

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

export function privateOrder(source, correction) {
    const actorStart = "pub struct CounterActor {}"
    const actorEnd = "impl SolEntry<CounterActor> for CounterRequests with (SolEntryItems)"
    const actor = source.slice(source.indexOf(actorStart), source.indexOf(actorEnd))
    assert.ok(actor.startsWith(actorStart), "expected CounterActor before its SolEntry impl")

    let named = edit(actor, actorStart, "struct NamedActor {}")
    for (const request of ["Add", "Mix", "Get"]) {
        named = edit(named, `impl Handles<${request}> for CounterActor`,
            `impl Handles<${request}> for NamedActor`)
    }
    if (correction) {
        // The generated constructor fills a, b, c from b, c, a.
        named = edit(named, "mix(m.a, m.b, m.c)", "mix(m.c, m.a, m.b)")
    }

    source = edit(source, actorEnd, named + actorEnd)
    source = edit(source, "var target = Direct { actor: CounterActor {} }",
        "var target = Direct { actor: NamedActor {} }")
    return edit(source, "let name = field_name(field(leaf, i))",
        "let name = field_name(field(leaf, (i + 1) % field_count(leaf)))")
}

export async function checkOrders(out, correction) {
    const ordinary = (await deploy(out, "OrdinaryCounter")).to
    const named = (await deploy(out, "NamedCounter")).to
    const raw = (await deploy(out, "GeneratedCounter")).to
    const orders = [[2, 7, 1], [2, 1, 7], [7, 2, 1], [7, 1, 2], [1, 2, 7], [1, 7, 2]]
    for (const [a, b, c] of orders) {
        const input = "df5f8908" + word(a) + word(b) + word(c)
        const expected = 10 + 100 * a + 10 * b + c
        const rotated = 10 + 100 * b + 10 * c + a
        const actual = await Promise.all([call(ordinary, input), call(named, input), call(raw, input)])
        const values = [expected, correction ? expected : rotated, expected]
        assert.deepEqual(actual, values.map(n => "return 0x" + word(n)), `Mix(${a},${b},${c})`)
    }
    console.log("All six input orders matched expected values " + (correction ? "with" : "without") +
        " the inverse handler")
}

// Replace exactly three single-digit value IDs in one function. The
// instructions, function boundaries and offsets stay in the same places.
function operands(program, start, instruction) {
    const end = program.indexOf("\n}", start)
    assert.ok(end > start)
    const body = program.toString("latin1", start, end)
    const match = instruction.exec(body)
    assert.ok(match, instruction.toString())
    const args = match[1].split(" ")
    const at = start + match.index + match[0].indexOf(match[1])
    return (copy, indices) => {
        const values = indices.map(i => args[i]).join(" ")
        assert.equal(values.length, match[1].length)
        copy.write(values, at, "latin1")
    }
}

// Enumerate every projection on each side of the request. Distinct
// decimal digits let the scalar helper distinguish all 27 possible triples.
export function testProjections(check, program, hints, offset) {
    const site = column => hints.readUInt32BE(offset(1, column))
    const pack = operands(program, site(4), /agg\.make @layout_\d+ (v0 v1 v2);/)
    const handle = /call %\w+ (v4 v6 v8) v1;/
    const apply = operands(program, site(6), handle)
    const raw = operands(program, site(16), handle)
    const maps = Array.from({ length: 27 }, (_, i) => [i % 3, Math.floor(i / 3) % 3, Math.floor(i / 9)])
    const sample = [2, 7, 1]
    const mix = ([a, b, c]) => 10 + 100 * a + 10 * b + c
    const copy = Buffer.from(program)
    const counts = { 0: 0, 7: 0, 9: 0, 16: 0 }
    for (const p of maps) {
        pack(copy, p)
        const request = p.map(i => sample[i])
        const same = mix(request) === 281
        for (const q of maps) {
            apply(copy, q)
            const reply = mix(q.map(i => request[i]))
            const expected = reply === 281 ? (same ? 0 : 16) : (same ? 9 : 7)
            const result = check(copy, hints)
            assert.equal(result, expected, `request [${p}], handler [${q}]`)
            counts[result]++
        }
    }
    assert.deepEqual(counts, { 0: 1, 7: 697, 9: 26, 16: 5 })
    console.log("729 pairs of projections gave 1 unchanged, 5 restored and 723 incorrect orders")

    // A restored order must never conceal a different failure, even
    // outside this method or in the other entry.
    pack(copy, [1, 2, 0])
    apply(copy, [2, 0, 1])
    for (const [at, verdict] of [[0, 2], [4 * 4, 11], [9 * 4, 15],
        [offset(1, 7), 10], [offset(2, 6), 9]]) {
        const stale = Buffer.from(hints)
        stale.writeUInt32BE(0xffffffff, at)
        assert.equal(check(copy, stale), verdict, "wrong failure at offset " + at)
    }
    raw(copy, [1, 0, 2])
    assert.equal(check(copy, hints), 14)
    console.log("Six independent failures took precedence over a restored order")
}
