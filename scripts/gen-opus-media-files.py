#!/usr/bin/env python3
"""Put the Opus packets of a tests/data/media/opus-*.bin file (Chrome's
AudioEncoder made them; the layout is in tests/media/opus-silk.lisp) in an
Ogg file (RFC 7845) and in a WebM file, for the tests of the demuxers and of
the audio decoder.

Usage: scripts/gen-opus-media-files.py IN.bin OUT.opus OUT.webm
"""
import struct
import sys


def read_bin(path):
    data = open(path, 'rb').read()
    head_len = struct.unpack_from('<H', data, 0)[0]
    head = data[2:2 + head_len]
    pos = 2 + head_len
    count = struct.unpack_from('<H', data, pos)[0]
    pos += 2
    packets = []
    for _ in range(count):
        n = struct.unpack_from('<H', data, pos)[0]
        packets.append(data[pos + 2:pos + 2 + n])
        pos += 2 + n
    return head, packets


def packet_samples(p):
    """The samples (at 48 kHz) of the Opus packet P (RFC 6716, 3.1)."""
    toc = p[0]
    config = toc >> 3
    if config < 12:
        frame = (480, 960, 1920, 2880)[config % 4]
    elif config < 16:
        frame = (480, 960)[config % 2]
    else:
        frame = (120, 240, 480, 960)[config % 4]
    code = toc & 3
    frames = 1 if code == 0 else 2 if code in (1, 2) else p[1] & 63
    return frame * frames


# ---- Ogg

def crc32_ogg(data):
    crc = 0
    for b in data:
        crc ^= b << 24
        for _ in range(8):
            crc = ((crc << 1) ^ 0x04C11DB7 if crc & 0x80000000 else crc << 1) & 0xFFFFFFFF
    return crc


def ogg_page(serial, seq, granule, packets, flags):
    lacing = []
    for p in packets:
        n = len(p)
        while n >= 255:
            lacing.append(255)
            n -= 255
        lacing.append(n)
    header = struct.pack('<4sBBqIII', b'OggS', 0, flags, granule, serial, seq, 0)
    page = bytearray(header + bytes([len(lacing)]) + bytes(lacing) + b''.join(packets))
    struct.pack_into('<I', page, 22, crc32_ogg(page))
    return bytes(page)


def ogg(head, packets, per_page=10):
    serial = 0x4f707573
    tags = b'OpusTags' + struct.pack('<I', 6) + b'clairn' + struct.pack('<I', 0)
    pages = [ogg_page(serial, 0, 0, [head], 2), ogg_page(serial, 1, 0, [tags], 0)]
    granule = 0
    for i in range(0, len(packets), per_page):
        chunk = packets[i:i + per_page]
        granule += sum(packet_samples(p) for p in chunk)
        last = i + per_page >= len(packets)
        pages.append(ogg_page(serial, len(pages), granule, chunk, 4 if last else 0))
    return b''.join(pages)


# ---- WebM

def vint_size(n):
    for length in range(1, 9):
        if n < (1 << (7 * length)) - 1:
            return bytes([(1 << (8 - length)) | (n >> (8 * (length - 1)))]) + \
                n.to_bytes(length, 'big')[1:]
    raise ValueError(n)


def element(ident, body):
    ident_bytes = ident.to_bytes((ident.bit_length() + 7) // 8, 'big')
    return ident_bytes + vint_size(len(body)) + body


def uint(ident, n):
    return element(ident, n.to_bytes(max(1, (n.bit_length() + 7) // 8), 'big'))


def webm(head, packets):
    pre_skip = struct.unpack_from('<H', head, 10)[0]
    ebml = element(0x1A45DFA3, element(0x4282, b'webm') + uint(0x4287, 4) + uint(0x4285, 2))
    total = sum(packet_samples(p) for p in packets) - pre_skip
    info = element(0x1549A966, uint(0x2AD7B1, 1000000) +
                   element(0x4489, struct.pack('>d', total / 48.0)))
    track = element(0xAE, uint(0xD7, 1) + uint(0x73C5, 1) + uint(0x83, 2) +
                    element(0x86, b'A_OPUS') + element(0x63A2, head) +
                    uint(0x56AA, pre_skip * 1000000 // 48) +
                    element(0xE1, uint(0x9F, head[9]) +
                            element(0xB5, struct.pack('>d', 48000.0))))
    tracks = element(0x1654AE6B, track)
    clusters = []
    samples = 0
    blocks = []
    cluster_time = 0
    for p in packets:
        time = max(0, samples - pre_skip) // 48     # milliseconds
        if blocks and time - cluster_time > 1000:
            clusters.append(element(0x1F43B675, uint(0xE7, cluster_time) + b''.join(blocks)))
            blocks = []
        if not blocks:
            cluster_time = time
        blocks.append(element(0xA3, bytes([0x81]) + struct.pack('>h', time - cluster_time) +
                              bytes([0x80]) + p))
        samples += packet_samples(p)
    clusters.append(element(0x1F43B675, uint(0xE7, cluster_time) + b''.join(blocks)))
    return ebml + element(0x18538067, info + tracks + b''.join(clusters))


def main():
    head, packets = read_bin(sys.argv[1])
    with open(sys.argv[2], 'wb') as f:
        f.write(ogg(head, packets))
    with open(sys.argv[3], 'wb') as f:
        f.write(webm(head, packets))


if __name__ == '__main__':
    main()
