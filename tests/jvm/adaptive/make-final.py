"""Set ACC_FINAL on Writes.token without changing either putstatic."""
from pathlib import Path
from struct import pack_into, unpack_from
import sys


path = Path(sys.argv[1])
data = bytearray(path.read_bytes())


def u2(pos):
    return unpack_from(">H", data, pos)[0]


assert data[:4] == b"\xca\xfe\xba\xbe"
sizes = {3: 4, 4: 4, 5: 8, 6: 8, 7: 2, 8: 2, 9: 4, 10: 4, 11: 4,
         12: 4, 15: 3, 16: 2, 17: 4, 18: 4, 19: 2, 20: 2}
utf = {}
index, offset = 1, 10
while index < u2(8):
    tag = data[offset]
    offset += 1
    if tag == 1:
        size = u2(offset) + 2
        utf[index] = data[offset + 2:offset + size]
    else:
        size = sizes[tag]
    offset += size
    index += 2 if tag in (5, 6) else 1

offset += 8 + 2 * u2(offset + 6)  # flags, this, super, interfaces
assert u2(offset) == 2
offset += 2
assert utf[u2(offset + 2)] == b"token" and utf[u2(offset + 4)] == b"I"
assert u2(offset) == 0x0009  # public static
pack_into(">H", data, offset, u2(offset) | 0x0010)
path.write_bytes(data)
