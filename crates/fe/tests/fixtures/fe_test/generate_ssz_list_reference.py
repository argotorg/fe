"""Generate SSZ list and exact-length vector cases with Python hashlib.

Run from this directory with `python3 generate_ssz_list_reference.py` and Fe on PATH.
"""

import hashlib
import subprocess
from pathlib import Path


ZERO = bytes(32)


def sha(data):
    return hashlib.sha256(data).digest()


def merkleize(chunks):
    nodes = list(chunks)
    assert len(nodes) and len(nodes) & (len(nodes) - 1) == 0
    while len(nodes) > 1:
        nodes = [sha(nodes[i] + nodes[i + 1]) for i in range(0, len(nodes), 2)]
    return nodes[0]


def leaf(i):
    return bytes((17 * i + 13 * j + 5) % 256 for j in range(32))


def vector_root(data):
    chunks = [data[i : i + 32].ljust(32, b"\0") for i in range(0, len(data), 32)]
    chunks += [ZERO] * ((1 << (len(chunks) - 1).bit_length()) - len(chunks))
    return merkleize(chunks)


cases = []
for n in (0, 1, 7, 8, 9, 16):
    chunks = [leaf(i) if i < n else ZERO for i in range(16)]
    root = merkleize(chunks)
    expected = sha(root + n.to_bytes(32, "little"))
    cases.append((n, chunks, expected))

key48 = bytes((73 * i + 19) % 256 for i in range(48))
key96 = bytes((73 * i + 19) % 256 for i in range(96))

out = Path("ssz_list_reference.fe")
with out.open("w") as f:
    f.write("// Python hashlib reference roots from generate_ssz_list_reference.py.\n")
    f.write("use core::num::IntDowncast\n")
    f.write("use core::ptr::MemBuffer\n")
    f.write("use std::evm::ssz::{self, Merkleize}\n\n")
    for n, chunks, expected in cases:
        f.write(f"#[test]\nfn list_of_bytes32_limit_16_len_{n}() {{\n")
        f.write("    let root = (\n")
        for chunk in chunks:
            f.write(f"        0x{int.from_bytes(chunk, 'big'):x},\n")
        f.write("    ).merkleize()\n")
        f.write(
            f"    assert!(ssz::mix_in_length(root: root, len: {n}) == 0x{int.from_bytes(expected, 'big'):x})\n"
        )
        f.write("}\n\n")
    f.write("#[test]\nfn exact_extent_byte_vectors_match_hashlib() {\n")
    for length, key in ((48, key48), (96, key96)):
        f.write(f"    var bytes{length} = MemBuffer::new({length})\n")
        f.write(f"    for i in 0 .. {length} {{\n")
        f.write(f"        bytes{length}[i] = ((73 * i + 19) % 256).downcast_unchecked()\n")
        f.write("    }\n")
        f.write(
            f"    assert!(ssz::hash_tree_root<ssz::ByteVector<{length}>>(bytes{length}.span(), start: 0, len: {length}) == 0x{int.from_bytes(vector_root(key), 'big'):x})\n"
        )
    f.write("}\n")
    f.write(
        """
#[test(should_revert, panic = 0x1)]
fn byte_vector_48_rejects_wrong_declared_length() {
    let bytes = MemBuffer::new(48)
    let _ = ssz::hash_tree_root<ssz::ByteVector<48>>(bytes.span(), start: 0, len: 47)
}

#[test(should_revert, panic = 0x32)]
fn byte_vector_96_rejects_short_input_span() {
    let bytes = MemBuffer::new(95)
    let _ = ssz::hash_tree_root<ssz::ByteVector<96>>(bytes.span(), start: 0, len: 96)
}
"""
    )

subprocess.run(["fe", "fmt", str(out)], check=True)
print(f"generated {len(cases)} list roots and 2 vector roots in {out}")
