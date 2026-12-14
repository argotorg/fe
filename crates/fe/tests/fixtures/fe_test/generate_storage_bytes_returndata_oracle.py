"""Print independent byte-array oracle words for the rebased returndata fixture."""


def words(base: int, length: int) -> list[str]:
    payload = bytes((i * 73 + 19) % 256 for i in range(base, base + length))
    return [f"0x{payload[i:i + 32].ljust(32, bytes(1)).hex()}" for i in range(0, 96, 32)]


for base, length in ((5, 70), (7, 31)):
    print(f"base={base} length={length}")
    for index, word in enumerate(words(base, length)):
        print(f"  [{index}] {word}")
