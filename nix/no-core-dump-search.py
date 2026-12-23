# Search a core dump for a made-up secret, inside the virtual machine of
# the no-core-dump test. The secrets are read from the files named, never
# given on a command line, and only the number of places each form is found
# is printed, as JSON: nothing of a secret or of a dump reaches the log.
#
#   marker   DUMP MARKER_FILE
#   plain    DUMP SIGNING_KEY_ENVELOPE PASSPHRASE_FILE
#   extended DUMP ADDR_XSK_FILE PASSPHRASE_FILE

import json
import mmap
import sys

CHARSET = "qpzry9x8gf2tvdw0s3jn54khce6mua7l"


def bech32_data(raw: bytes) -> str:
    """The data characters of the bytes: the same under every prefix, the
    checksum that follows them left out."""
    bits, held, out = 0, 0, []
    for byte in raw:
        held = (held << 8) | byte
        bits += 8
        while bits >= 5:
            bits -= 5
            out.append(CHARSET[(held >> bits) & 31])
    if bits:
        out.append(CHARSET[(held << (5 - bits)) & 31])
    return "".join(out)


def bech32_bytes(data: str) -> bytes:
    bits, held, out = 0, 0, bytearray()
    for char in data:
        held = (held << 5) | CHARSET.index(char)
        bits += 5
        if bits >= 8:
            bits -= 8
            out.append((held >> bits) & 255)
    return bytes(out)


def key_forms(secret: bytes) -> "dict[str, list[bytes]]":
    text = secret.hex()
    return {
        "raw-bytes": [secret],
        "hex-text": [text.encode(), text.upper().encode()],
        "cbor-hex-text": [
            ("5820" + text).encode(),
            ("5820" + text.upper()).encode(),
        ],
        "bech32-text": [bech32_data(secret).encode()],
    }


def forms(kind: str, source: str) -> "dict[str, list[bytes]]":
    if kind == "marker":
        with open(source, "rb") as marker:
            return {"marker": [marker.read().strip()]}
    with open(source) as keyfile:
        content = keyfile.read().strip()
    if kind == "plain":
        cbor = json.loads(content)["cborHex"]
        assert cbor.startswith("5820") and len(cbor) == 68
        return key_forms(bytes.fromhex(cbor[4:]))
    assert kind == "extended"
    data = content[content.rindex("1") + 1 : -6]
    secret = bech32_bytes(data)
    assert len(secret) == 96 and bech32_data(secret) == data
    found = key_forms(secret[:32])
    found["bech32-text"].append(data.encode())
    found["raw-nonce-prefix"] = [secret[32:64]]
    return found


def occurrences(memory: mmap.mmap, needle: bytes) -> int:
    assert needle
    count, at = 0, memory.find(needle)
    while at != -1:
        count += 1
        at = memory.find(needle, at + 1)
    return count


def main() -> None:
    kind, dump, source = sys.argv[1:4]
    wanted = forms(kind, source)
    if kind != "marker":
        with open(sys.argv[4], "rb") as passphrase:
            wanted["passphrase"] = [passphrase.readline().rstrip(b"\r\n")]
    with open(dump, "rb") as handle:
        with mmap.mmap(handle.fileno(), 0, access=mmap.ACCESS_READ) as memory:
            print(
                json.dumps(
                    {
                        form: sum(occurrences(memory, n) for n in needles)
                        for form, needles in wanted.items()
                    }
                )
            )


main()
