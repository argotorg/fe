#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 2 ]]; then
    echo "Usage: bash replay.sh FE_EXPORTER_CHECKOUT FE_EQUIVM_PROOFS_CHECKOUT" >&2
    exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../../.." && pwd)
exporter=$(cd "$1" && pwd)
proofs=$(cd "$2" && pwd)
exporter_rev=fae8daa033ad8be4e40bf8d913af477908869b23

mkdir -p "$root/target"
out=$(mktemp -d "$root/target/ssz-proof-XXXXXXXX")
stage=$(mktemp -d "$root/target/ssz-export-src-XXXXXXXX")
trap 'rm -rf "$stage"' EXIT

# Embed the libraries under test in a fresh copy of the pinned exporter.
git -C "$exporter" archive "$exporter_rev" -- . ':(exclude)ingots' | tar -x -C "$stage"
cp -R "$root/ingots" "$stage/ingots"
cp -R "$here/consumer" "$out/"
cp "$here/ConsumerProof.lean" "$here/verify.sh" "$out/"
(cd "$out" && find consumer -type f \( -name '*.fe' -o -name fe.toml \) -print0 |
    LC_ALL=C sort -z | xargs -0 sha256sum) > "$out/inputs.sha256"
(cd "$stage" && find ingots -type f \( -name '*.fe' -o -name fe.toml \) -print0 |
    LC_ALL=C sort -z | xargs -0 sha256sum) >> "$out/inputs.sha256"

export CARGO_TARGET_DIR=${CARGO_TARGET_DIR:-"$root/target/ssz-exporter"}
export LEAN_EXPORT_CORPUS="$out/consumer" LEAN_EXPORT_CORPUS_OUT="$out"
export LEAN_EXPORT_CORPUS_IMPORTS="Fe.EVM.Storage Fe.EVM.Calls"
(cd "$stage" && CARGO_PROFILE_DEV_DEBUG=0 CARGO_INCREMENTAL=0 cargo test --locked \
    -p fe-lean-export --test corpus export_corpus -- --ignored --exact --nocapture) |
    tee "$out/export.log"
grep -Fxq 'contracts: 1, exported: 1, files skipped: [], not compiled: []' "$out/export.log"

# Keep the entire exported contract and library. The trailing differential-test
# driver and its bytecode fixtures are executable examples outside this theorem.
grep -q '^def Corpus.targets :' "$out/consumer.lean"
sed '/^def Corpus.targets :/,$d' "$out/consumer.lean" > "$out/SszExport.lean"

cd "$out"
printf '%s\n' "Fe exporter: https://github.com/sbillig/fe at $exporter_rev" \
    "Lean: 4.35.0" "Replay: bash verify.sh /path/to/fe-equivm-proofs" > README.txt
bash verify.sh "$proofs"
tar -czf ssz-consumer-proof.tar.gz README.txt verify.sh ConsumerProof.lean SszExport.lean consumer inputs.sha256
echo "Checked proof bundle: $out/ssz-consumer-proof.tar.gz"
