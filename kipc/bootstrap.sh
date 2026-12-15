#!/usr/bin/env bash
# Build the first native ELF, then reproduce it twice with an empty PATH.
set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C
out="$PWD/target/kipc"
src="$PWD/kipc/derleyici.kip"
mkdir -p "$out"

if [[ -n "${KIPC_NATIVE_SEED:-}" ]]; then
    # A previous native Kip compiler needs only Kip sources and dictionary data.
    env -i PATH= KIP_ROOT="$PWD" "$KIPC_NATIVE_SEED" -o "$out/stage1" "$src"
else
    # The original Kip I/O primitives can only write UTF-8. During the
    # one-time handoff, transport the ELF bytes as hex through stdout.
    ulimit -s 524288
    if [[ -z "${KIPC_SEED:-}" ]]; then
        cargo build --release --locked --bin kip
        KIPC_SEED="$PWD/target/release/kip"
    fi
    cat kipc/[0-9]*.kip kipc/tohum.kip >"$out/tohum.kip"
    cat kipc/yerel/*.kip >"$out/yerel.kip"
    "$KIPC_SEED" compile -o "$out/stage0" "$out/tohum.kip"
    printf '%s\n' "$PWD/lib/giriş.kip" "$src" "$out/yerel.kip" exec |
        "$out/stage0" >"$out/stage1.hex"
    if grep -m 5 '^!' "$out/stage1.hex" >&2; then exit 1; fi
    xxd -r -p <"$out/stage1.hex" >"$out/stage1.tmp"
    chmod 755 "$out/stage1.tmp"
    mv "$out/stage1.tmp" "$out/stage1"
fi

env -i PATH= "$out/stage1" -o "$out/stage2" "$src"
cmp "$out/stage1" "$out/stage2"
env -i PATH= "$out/stage2" -o "$out/stage3" "$src"
cmp "$out/stage2" "$out/stage3"
sha256sum "$out"/stage{1,2,3}
