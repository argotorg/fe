import assert from "node:assert/strict"

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

export function rejectEarly(source, keys) {
    const marker = "                var service = Service {}"
    const guards = keys.map(key => `                if input.be_uint_at<4>(0) == 0x${key} {
                    evm.revert(data: MemSpan::empty())
                }`).join("\n")
    return edit(source, marker, `                let input = Input {}
                if input.byte_len() < 4 {
                    evm.revert(data: MemSpan::empty())
                }
${guards}
${marker}`)
}

export function variants(source) {
    const reorder = edit(source, `pub enum Methods {
    Answer(Answer),
    Zero(Zero),
    Forget(Forget),
    Flip(Flip),
}`, `pub enum Methods {
    Flip(Flip),
    Forget(Forget),
    Zero(Zero),
    Answer(Answer),
}`)
    const creation = edit(source, `            fn install() uses (evm: mut Evm) {
                if evm.value().as_wei() != 0 {
                    evm.revert(data: MemSpan::empty())
                }
`, `            fn install() uses (evm: mut Evm) {
`)
    const runtime = edit(source, `            fn dispatch() uses (evm: mut Evm) {
                if evm.value().as_wei() != 0 {
                    evm.revert(data: MemSpan::empty())
                }
`, `            fn dispatch() uses (evm: mut Evm) {
`)
    const corrupt = edit(source, "evm.return_data(data: image.span())", "evm.return_data(data: MemSpan::empty())")
    const empty = edit(source, "evm.return_data(data: out.span())", "return")
    let swap = edit(source, `    fn handle(mut self, _ request: own Answer) -> u256 {
        42
`, `    fn handle(mut self, _ request: own Answer) -> u256 {
        9
`)
    swap = edit(swap, `    fn handle(mut self, _ request: own Zero) -> u256 {
        9
`, `    fn handle(mut self, _ request: own Zero) -> u256 {
        42
`)
    const permissive = edit(source, "pub struct Forget { pub ignored: bool }", "pub struct Forget { pub ignored: u256 }")

    // All additional selectors belong to one gap in the public interface.
    const split = "600df00d"
    const second = "610df00e"
    const early = rejectEarly(source, [split])
    const twice = rejectEarly(source, [split, second])
    const zero = source.slice(source.indexOf("pub struct Zero {}"), source.indexOf("pub struct Forget"))
    const extra = edit(zero, "0x12345600", "0x" + split).replaceAll("Zero", "Unlisted")
    const unlisted = edit(edit(source, "    Zero(Zero),", "    Zero(Zero),\n    Unlisted(Unlisted),"),
        "pub struct Forget", extra + "pub struct Forget")

    const hidden = rejectEarly(edit(unlisted, "0x" + split, "0x" + second), [split])
    return [
        { name: "reorder", source: reorder, valid: true },
        { name: "creation", source: creation, valid: false },
        { name: "runtime", source: runtime, valid: false },
        { name: "corrupt", source: corrupt, valid: false },
        { name: "empty", source: empty, valid: false },
        { name: "swap", source: swap, valid: false },
        { name: "permissive", source: permissive, valid: false },
        { name: "early", source: early, valid: true, split },
        { name: "unlisted", source: unlisted, valid: false, split },
        { name: "twice", source: twice, valid: true, split: second, guard: split },
        { name: "hidden", source: hidden, valid: false, split: second, guard: split },
    ]
}
