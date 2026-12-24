"""Turn PPM pictures into a PNG, or several into an animated one.
usage: png.py out.png zoom in.ppm...            still
       png.py out.png zoom --fps N in.ppm...    loop"""
import struct, sys, zlib
def read(path):
    d = open(path, 'rb').read(); _, size, _, px = d.split(b'\n', 3); w, h = map(int, size.split()); return w, h, px
def rows(w, h, px, zoom):
    out = bytearray()
    for y in range(h):
        row = px[y*w*3:(y+1)*w*3]
        if zoom > 1: row = b''.join(row[i:i+3]*zoom for i in range(0, len(row), 3))
        out += (b'\0' + row) * zoom
    return zlib.compress(bytes(out), 9)
def chunk(t, b): return struct.pack('>I', len(b)) + t + b + struct.pack('>I', zlib.crc32(t + b))
out, zoom, rest = sys.argv[1], int(sys.argv[2]), sys.argv[3:]
fps = 0
if rest[0] == '--fps': fps, rest = int(rest[1]), rest[2:]
w, h, _ = read(rest[0]); W, H = w*zoom, h*zoom
data = b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', W, H, 8, 2, 0, 0, 0))
if fps: data += chunk(b'acTL', struct.pack('>II', len(rest), 0))
seq = 0
for i, p in enumerate(rest):
    z = rows(*read(p), zoom)
    if fps: data += chunk(b'fcTL', struct.pack('>IIIIIHHBB', seq, W, H, 0, 0, 1, fps, 0, 0)); seq += 1
    if i == 0: data += chunk(b'IDAT', z)
    else: data += chunk(b'fdAT', struct.pack('>I', seq) + z); seq += 1
open(out, 'wb').write(data + chunk(b'IEND', b''))
