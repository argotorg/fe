"""Independent Python ABI word oracle for abi_nested_record_boundaries.fe.

Run this file to print selector-prefixed calldata words and boundary length.
"""


def word(n):
    return n.to_bytes(32, "big")


def enc_bytes(data):
    return word(len(data)) + data + bytes((-len(data)) % 32)


def enc_record(identifier, data):
    return word(identifier) + word(64) + enc_bytes(data)


def enc_array(records):
    tails = [enc_record(identifier, data) for identifier, data in records]
    next_offset = 32 * len(records)
    offsets = b""
    for tail in tails:
        offsets += word(next_offset)
        next_offset += len(tail)
    return word(len(records)) + offsets + b"".join(tails)


records = [(7, b""), (8, b"\xaa" * 31), (9, b"\xcc" * 32 + b"\xdd")]
calldata = bytes.fromhex("11223344") + word(32) + enc_array(records)
assert len(calldata) == 548
assert calldata[516] == 0xdd
assert all(b == 0 for b in calldata[517:])
for i in range(4, len(calldata), 32):
    print(f"{(i - 4) // 32:2}: {int.from_bytes(calldata[i:i + 32], 'big'):064x}")
print("first complete unpadded byte length:", 517)
