#!/bin/sh
# The closure of every pure library, the libraries that also build for JavaScript, holds only what is
# listed here: nothing of Hardcaml, Base, hwfrp, ovcd, jsont, Unix or C stubs, and no ROM bytes.
set -eu
cd "$(dirname "$0")/../.."
describe=$(mktemp)
trap 'rm "$describe"' EXIT
opam exec -- dune describe workspace --lang 0.1 >"$describe"
python3 -I - "$describe" <<'PYTHON'
import re
import sys

# a virtual library does not require its implementations, so they are listed too
PURE = """rk86_spec i8080_core i8080_decode i8080_decode.rivet i8080_decode.melange rk86_stream
    rk86_clock rk86_clock.native rk86_clock.float53"""
PURE = ["hardcaml-radio86." + n for n in PURE.split()]
PURE += ["rk86_session", "rk86_console_core", "rk86_web_core", "rk86_wasm_engine"]

RIVET = """asm_core asm_syntax codec compute driver_direct fmt foundation i8080 i8080_asm
    i8080_encode i8080_ops i8080_text image target_encode target_error target_features target_intf
    text_pipeline""".split()
ALLOWED = set(PURE) | {"err_trace", "err_trace.err", "err_trace-melange", "err_trace-melange.err", "fmt"}
ALLOWED |= {p + n for p in ("rivet.", "rivet-melange.") for n in RIVET}


def parse(text):
    stack = [[]]
    for token in re.findall(r'\(|\)|"(?:\\.|[^"\\])*"|[^\s()"]+', text):
        if token == "(":
            stack.append([])
        elif token == ")":
            done = stack.pop()
            stack[-1].append(done)
        else:
            stack[-1].append(token)
    return stack[0][0]


libraries = {}
for entry in parse(open(sys.argv[1]).read()):
    if entry[0] == "library":
        fields = {f[0]: f[1] for f in entry[1]}
        libraries[fields["uid"]] = (fields["name"], fields["requires"])
uids = {name: uid for uid, (name, _) in libraries.items()}

failed = False
for root in PURE:
    if root not in uids:
        sys.exit("allowlist-check: no library " + root)
    seen, todo = set(), [(uids[root], [])]
    while todo:
        uid, path = todo.pop()
        if uid in seen:
            continue
        seen.add(uid)
        name, requires = libraries[uid]
        if name not in ALLOWED:
            print("allowlist-check: " + " -> ".join(path + [name]), file=sys.stderr)
            failed = True
            continue
        todo += [(r, path + [name]) for r in requires]
if failed:
    sys.exit(1)
print("allowlist-check: %d pure libraries" % len(PURE))
PYTHON
