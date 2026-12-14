"""Independent ERC-4337 v0.7/v0.8 user-operation hash vectors.

This deliberately uses a small pure Python Keccak-256 implementation and ABI
word concatenation instead of Fe's hashing or ABI helpers. Run the script to
reproduce the constants in erc4337_dynamic_hashes.fe.
"""

from pathlib import Path
import re

MASK = (1 << 64) - 1
RHO = (
    (0, 36, 3, 41, 18),
    (1, 44, 10, 45, 2),
    (62, 6, 43, 15, 61),
    (28, 55, 25, 21, 56),
    (27, 20, 39, 8, 14),
)
RC = (
    0x0000000000000001, 0x0000000000008082, 0x800000000000808A,
    0x8000000080008000, 0x000000000000808B, 0x0000000080000001,
    0x8000000080008081, 0x8000000000008009, 0x000000000000008A,
    0x0000000000000088, 0x0000000080008009, 0x000000008000000A,
    0x000000008000808B, 0x800000000000008B, 0x8000000000008089,
    0x8000000000008003, 0x8000000000008002, 0x8000000000000080,
    0x000000000000800A, 0x800000008000000A, 0x8000000080008081,
    0x8000000000008080, 0x0000000080000001, 0x8000000080008008,
)


def rot(value: int, amount: int) -> int:
    return ((value << amount) | (value >> (64 - amount))) & MASK if amount else value


def permute(a: list[int]) -> None:
    for rc in RC:
        c = [0] * 5
        for x in range(5):
            c[x] = a[x] ^ a[x + 5] ^ a[x + 10] ^ a[x + 15] ^ a[x + 20]
        for x in range(5):
            d = c[(x - 1) % 5] ^ rot(c[(x + 1) % 5], 1)
            for y in range(5):
                a[x + 5 * y] ^= d
        b = [0] * 25
        for x in range(5):
            for y in range(5):
                b[y + 5 * ((2 * x + 3 * y) % 5)] = rot(a[x + 5 * y], RHO[x][y])
        for x in range(5):
            for y in range(5):
                a[x + 5 * y] = (b[x + 5 * y] ^ ((~b[(x + 1) % 5 + 5 * y]) & b[(x + 2) % 5 + 5 * y])) & MASK
        a[0] ^= rc


def keccak256(data: bytes) -> bytes:
    rate = 136
    padded = bytearray(data)
    pad = bytearray(rate - len(data) % rate)
    pad[0] = 1  # Keccak domain separator, not SHA3's 0x06.
    pad[-1] |= 0x80  # Includes the one-byte 0x81 padding boundary case.
    padded.extend(pad)
    state = [0] * 25
    for start in range(0, len(padded), rate):
        block = padded[start:start + rate]
        for i in range(rate // 8):
            state[i] ^= int.from_bytes(block[8 * i:8 * i + 8], "little")
        permute(state)
    return b"".join(x.to_bytes(8, "little") for x in state)[:32]


def word(value: int) -> bytes:
    return value.to_bytes(32, "big")


def hash_words(*values: int) -> bytes:
    return keccak256(b"".join(map(word, values)))


SENDER = 0x102030405060708090A0B0C0D0E0F10111213141
NONCE = 0x123456789ABCDEF
ACCOUNT_GAS = (0x1122334455667788 << 128) | 0x99AABBCCDDEEFF00
PREVERIFICATION_GAS = 0x515253
GAS_FEES = (0x3456789ABCDE << 128) | 0xFEDCBA987654
CHAIN_ID = 31337
EP07 = 0x0000000071727DE22E5E9D8BAF0EDAC6F37DA032
EP08 = 0x4337084D9E255FF0702461CF8895CE9E3B5FF108
TYPE = b"PackedUserOperation(address sender,uint256 nonce,bytes initCode,bytes callData,bytes32 accountGasLimits,uint256 preVerificationGas,bytes32 gasFees,bytes paymasterAndData)"
DOMAIN_TYPE = b"EIP712Domain(string name,string version,uint256 chainId,address verifyingContract)"


def pattern(length: int, seed: int, flip_last: bool = False) -> bytes:
    result = bytearray((seed + 17 * i) % 256 for i in range(length))
    if flip_last:
        result[-1] ^= 1
    return bytes(result)


CASES = (
    ("empty", 0, 0, 0, 0),
    ("edge31", 31, 32, 33, 0),
    ("edge32", 32, 33, 31, 0),
    ("edge33", 33, 31, 32, 0),
    ("paymaster_tail", 0, 0, 54, 0),
    ("init_last_byte_flipped", 31, 32, 33, 1),
    ("call_last_byte_flipped", 31, 32, 33, 2),
    ("paymaster_last_byte_flipped", 31, 32, 33, 3),
)


def hashes(
    init_code: bytes, call_data: bytes, paymaster: bytes, *,
    sender: int = SENDER, nonce: int = NONCE, account_gas: int = ACCOUNT_GAS,
    preverification_gas: int = PREVERIFICATION_GAS, gas_fees: int = GAS_FEES,
    chain_id: int = CHAIN_ID,
) -> tuple[str, str]:
    fields = (
        sender, nonce, int.from_bytes(keccak256(init_code), "big"),
        int.from_bytes(keccak256(call_data), "big"), account_gas,
        preverification_gas, gas_fees, int.from_bytes(keccak256(paymaster), "big"),
    )
    packed = hash_words(*fields)
    v07 = hash_words(int.from_bytes(packed, "big"), EP07, chain_id)
    struct_hash = hash_words(int.from_bytes(keccak256(TYPE), "big"), *fields)
    separator = hash_words(
        int.from_bytes(keccak256(DOMAIN_TYPE), "big"),
        int.from_bytes(keccak256(b"ERC4337"), "big"),
        int.from_bytes(keccak256(b"1"), "big"), chain_id, EP08,
    )
    v08 = keccak256(b"\x19\x01" + separator + struct_hash)
    return v07.hex(), v08.hex()


def main() -> None:
    assert keccak256(b"").hex() == "c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
    assert keccak256(TYPE).hex() == "29a0bca4af4be3421398da00295e58e6d7de38cb492214754cb6a47507dd6f8e"
    # Cross-check the oracle against the existing EntryPoint v0.7/v0.8 vector.
    reference_call = (0xb61d27f600000000000000000000000000000000000000000000000000000000).to_bytes(32, "big") + (0x00000001aa000000000000000000000000000000000000000000000000000000).to_bytes(32, "big")[:5]
    reference_paymaster = (0xabcdefabcdefabcdefabcdefabcdefabcdefabcd << 96).to_bytes(32, "big") + (0x0000c35000000000000000000000000000007530cafe00000000000000000000).to_bytes(32, "big")[:22]
    assert hashes(
        bytes.fromhex("deadbeef"), reference_call, reference_paymaster,
        sender=0x1234567890123456789012345678901234567890, nonce=42,
        account_gas=(100000 << 128) | 200000, preverification_gas=50000,
        gas_fees=(1000000000 << 128) | 2000000000, chain_id=1,
    ) == (
        "f0c71f980ff4ca5b6afdea48e6ddf6df7d9919de173b36f134f68c7f9bb6fa7b",
        "c297f1bae6709538d960334c3d0ac373e1e619e21a0eede9fd00565c00bed61c",
    )
    expected_words = []
    for name, init_len, call_len, pay_len, flipped_field in CASES:
        init_code = pattern(init_len, 0x11, flipped_field == 1)
        call_data = pattern(call_len, 0x52, flipped_field == 2)
        paymaster = pattern(pay_len, 0x93, flipped_field == 3)
        v07, v08 = hashes(init_code, call_data, paymaster)
        expected_words.extend((f"0x{v07}", f"0x{v08}"))
        print(f"{name} ({init_len},{call_len},{pay_len}; flip {flipped_field}) v07=0x{v07} v08=0x{v08}")
    fixture = Path(__file__).with_name("erc4337_dynamic_hashes.fe").read_text()
    test_body = fixture.split("fn dynamic_byte_hashes_match_independent_vectors()", 1)[1]
    actual_words = re.findall(r"0x[0-9a-f]{64}", test_body)
    assert actual_words == expected_words, "Fe fixture hash vectors differ from the Python oracle"


if __name__ == "__main__":
    main()
