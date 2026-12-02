#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Exercise the native reader on ordinary and damaged controlled objects."""
import argparse
import pathlib
import shlex
import shutil
import struct
import subprocess

parser = argparse.ArgumentParser()
parser.add_argument("--cc", required=True)
parser.add_argument("--work", required=True, type=pathlib.Path)
args = parser.parse_args()
work = args.work.resolve()
work.mkdir(parents=True, exist_ok=True)
cc = shlex.split(args.cc)


def run(command, ok=True):
    result = subprocess.run([str(i) for i in command], stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, timeout=90)
    if (result.returncode == 0) != ok:
        raise RuntimeError((command, result.returncode, result.stderr.decode()))
    return result


def tool(name):
    found = run(cc + ["-print-prog-name=" + name]).stdout.decode().strip()
    return shutil.which(found) or found


source = work / "main.c"
source.write_text("int main(void) { return 0; }\n")
plain = work / "plain.o"
flags = ["-O2", "-flto", "-fkad=off"]
run(cc + flags + ["-c", source, "-o", plain])
exe = work / "plain"
run(cc + flags + [plain, "-o", exe])
run([exe])
dump = run([tool("objdump"), "-h", plain]).stdout.decode().splitlines()
names = [line.split()[1] for line in dump if len(line.split()) >= 2
         and line.split()[1].startswith(".gnu.lto_.lto.")]
if len(names) != 1:
    raise RuntimeError("expected exactly one native LTO header")
header = work / "header"
run([tool("objcopy"), "--dump-section", names[0] + "=" + str(header), plain])
raw = bytearray(header.read_bytes())
if len(raw) < 6 or raw[5]:
    raise RuntimeError("unexpected native LTO header")
minor = struct.unpack_from("<h", raw, 2)[0]
struct.pack_into("<h", raw, 2, -minor - 1)
raw[5] = 0x4b
header.write_bytes(raw)
broken = work / "controlled-without-record.o"
run([tool("objcopy"), "--update-section", names[0] + "=" + str(header), plain, broken])
archive = work / "libbroken.a"
run([tool("ar"), "rcs", archive, broken])
for label, inputs in (("object", [broken]), ("archive", [archive])):
    output = work / label
    failure = run(cc + flags + inputs + ["-o", output], ok=False)
    if b"controlled" not in failure.stderr or output.exists():
        raise RuntimeError((label, failure.stderr.decode()))
print("PASS ordinary native LTO and rejection of damaged direct/archive inputs")
