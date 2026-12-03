"""Writes pyhex.txt: one line per k in -1074..1023, "k <Python float.hex() of 2^k>" (subnormals in
Python's 0x0.<13 hex digits>p-1022 form). Input for hex_parse.R. Usage: python3 hex_parse_gen.py <out_dir>"""
import math, os, sys
out = os.path.join(sys.argv[1] if len(sys.argv) > 1 else ".", "pyhex.txt")
with open(out, "w") as f:
    for k in range(-1074, 1024):
        f.write(f"{k} {math.ldexp(1.0, k).hex()}\n")
print("wrote", out)
