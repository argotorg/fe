import assert from "node:assert/strict"
import { copyFile, mkdir, readdir, readFile, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"

const ingots = fileURLToPath(new URL("../../ingots/", import.meta.url))

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

export async function stageRawControl(tmp) {
    for (const name of ["abi", "actor_sol"]) {
        const source = join(ingots, name)
        const staged = join(tmp, name)
        await mkdir(staged)
        await mkdir(join(staged, "src"))
        await copyFile(join(source, "fe.toml"), join(staged, "fe.toml"))
        for (const file of await readdir(join(source, "src"), { withFileTypes: true })) {
            if (file.isFile() && file.name.endsWith(".fe")) {
                await copyFile(join(source, "src", file.name), join(staged, "src", file.name))
            }
        }
    }

    const actorSol = join(tmp, "actor_sol", "fe.toml")
    await writeFile(actorSol, edit(await readFile(actorSol, "utf8"),
        'actor = { path = "../actor" }', 'actor = { path = "../../../ingots/actor" }'))
    for (const name of ["protocol", "agreement"]) {
        const manifest = join(tmp, name, "fe.toml")
        let source = await readFile(manifest, "utf8")
        for (const dep of ["abi", "actor_sol"]) {
            source = edit(source, `${dep} = { path = "../../../ingots/${dep}" }`,
                `${dep} = { path = "../${dep}" }`)
        }
        await writeFile(manifest, source)
    }

    // Only the generated entry uses this decoder for Mix. Keep the running
    // offset and constructor order, but project the words from the other end.
    const derive = join(tmp, "abi", "src", "derive.fe")
    let source = await readFile(derive, "utf8")
    source = edit(source, "    field_attr_count, field_ty,", "    field_attr_count, field_name, field_ty, type_eq,")
    source = edit(source, [
        "                    let f_expr: Code<Expr> = quote {",
        "                        match sol_decode_perm_field<${ft}, _>(${cur_v}, ${scope_v}, ${offset_v}) {",
    ].join("\n"), [
        "                    let read_offset = if n == 3 && type_eq(ft, u32)",
        '                        && ident_eq(field_name(field(subject, 0)), ident_of("a"))',
        '                        && ident_eq(field_name(field(subject, 1)), ident_of("b"))',
        '                        && ident_eq(field_name(field(subject, 2)), ident_of("c"))',
        "                    {",
        "                        quote { <Self as SolLayout>::HEAD_SIZE - field_head_size<${ft}>() - ${offset_v} }",
        "                    } else {",
        "                        offset_v",
        "                    }",
        "                    let f_expr: Code<Expr> = quote {",
        "                        match sol_decode_perm_field<${ft}, _>(${cur_v}, ${scope_v}, ${read_offset}) {",
    ].join("\n"))
    await writeFile(derive, source)
}
